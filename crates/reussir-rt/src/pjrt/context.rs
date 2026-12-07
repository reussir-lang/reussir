use std::{
    ffi::OsStr,
    mem,
    sync::{Arc, OnceLock, RwLock},
};

use super::{
    Error, Result,
    api::{Api, call},
    client::{Client, Device},
    executable::{CompilationCache, CompilationClient},
    sys::*,
};

/// Process-lifetime PjRt client owned by the runtime, never passed to language code.
pub(super) struct Context {
    pub(super) api: Api,
    pub(super) client: Client,
    devices: Vec<Device>,
    pub(super) executables: CompilationCache,
}

// SAFETY: PjRtClient is thread-safe. The API table and device handles stay
// valid while Context lives. CompilationCache synchronizes access to its
// entries.
unsafe impl Send for Context {}
unsafe impl Sync for Context {}

static CONTEXT: OnceLock<Result<RwLock<Option<Arc<Context>>>>> = OnceLock::new();

extern "C" fn close_context() {
    if let Some(context) = CONTEXT
        .get()
        .and_then(|slot| slot.as_ref().ok())
        .and_then(|slot| slot.write().unwrap_or_else(|e| e.into_inner()).take())
    {
        // C/C++ hosts may have already run this thread's TLS destructors.
        // Drop Context on a new thread for fresh TLS and to join plugin workers.
        if let Ok(worker) = std::thread::Builder::new()
            .name("reussir-pjrt-shutdown".into())
            .spawn(move || {
                context.executables.shutdown();
                drop(context);
            })
        {
            let _ = worker.join();
        }
    }
}

// CPU plugins build lazy JIT listeners on first compile or load and register
// their C++ destructors then. Exit hooks run in reverse order, so register
// close_context again after each step completes.
pub(super) fn register_shutdown() -> Result<()> {
    if unsafe { libc::atexit(close_context) } == 0 {
        Ok(())
    } else {
        Err(Error::local("could not register PJRT shutdown"))
    }
}

pub(super) fn get() -> Result<Arc<Context>> {
    get_if_live()?.ok_or_else(|| Error::local("PjRt runtime is shutting down"))
}

/// Return the live context, or `Ok(None)` after exit teardown starts.
pub(super) fn get_if_live() -> Result<Option<Arc<Context>>> {
    let slot = CONTEXT
        .get_or_init(|| {
            let path = std::env::var_os("REUSSIR_PJRT_PLUGIN").ok_or_else(|| {
                Error::local("set REUSSIR_PJRT_PLUGIN to the runtime's PjRt plugin")
            })?;
            // Plugin selection is runtime configuration, just like selecting a
            // native shared library through the platform loader's search path.
            let context = unsafe { Context::load(path) }?;
            // Destroy cached executables and the client before plugin destructors run.
            register_shutdown()?;
            Ok(RwLock::new(Some(Arc::new(context))))
        })
        .as_ref()
        .map_err(Clone::clone)?;
    Ok(slot.read().unwrap_or_else(|e| e.into_inner()).clone())
}

impl Context {
    /// Load and initialize a plugin, then create a client with default options.
    /// Plugins stay resident for the process lifetime, as in XLA's loader;
    /// plugin globals and worker threads can outlive individual clients.
    ///
    /// # Safety
    /// `path` must identify a trusted, ABI-conforming native PjRt plugin. Plugin
    /// initialization must not race with a separate loader outside this module.
    unsafe fn load(path: impl AsRef<OsStr>) -> Result<Self> {
        let path = path.as_ref();
        let library = unsafe { libloading::Library::new(path) }
            .map_err(|error| Error::Library(Arc::new(error)))?;
        let get =
            unsafe { library.get::<unsafe extern "C" fn() -> *const PJRT_Api>(b"GetPjrtApi\0") }
                .map_err(|error| Error::Library(Arc::new(error)))?;
        let raw = unsafe { get() };
        mem::forget(library);
        let api = unsafe { Api::new(raw) }?;

        call!(api, PJRT_Plugin_Initialize {})?;
        let client = Client::create(api)?;
        let owner = Arc::new(CompilationClient::new(api, client, true));
        let namespace = owner.namespace(std::path::Path::new(path))?;
        let executables = CompilationCache::new(owner, namespace)?;
        let mut context = Self {
            api,
            client,
            devices: Vec::new(),
            executables,
        };
        context.devices = client.addressable_devices(api)?;
        tracing::debug!(
            ?client,
            devices = context.devices.len(),
            "created PjRt context"
        );
        Ok(context)
    }

    pub(super) fn device(&self, index: usize) -> Result<Device> {
        self.devices
            .get(index)
            .copied()
            .ok_or_else(|| Error::local("PjRt device index out of range"))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    #[ignore = "requires REUSSIR_PJRT_PLUGIN pointing to a trusted CPU plugin"]
    fn shared_context_initializes_once() {
        let workers: Vec<_> = (0..4)
            .map(|_| std::thread::spawn(|| get().unwrap()))
            .collect();
        let context = get().unwrap();
        for worker in workers {
            assert!(Arc::ptr_eq(&context, &worker.join().unwrap()));
        }
    }
}
