//! The process pool: `-j` admission for the build's child processes, all
//! monitored by the single main event loop.
//!
//! The `-j` limit is a jobserver with `jobs` tokens. A task holds one token
//! from start to completion, so at most `jobs` tasks run at once. A compiler
//! process inherits the jobserver. It takes one more token for each codegen
//! worker that it adds, and gives the token back when that worker ends.
//!
//! Concurrency comes from the callers that await several [`Pool::run`]s at a
//! time (`join_all`, the ready-queue pipeline). The tokens only limit how many
//! run. Futures stay on the thread that created the runtime. A helper thread
//! waits for the tokens and wakes the tasks in admission order.

use std::future::Future;
use std::num::NonZeroUsize;
use std::sync::mpsc;

use futures_channel::oneshot;
use jobserver::{Acquired, Client, HelperThread};

use crate::Error;

type Token = std::io::Result<Acquired>;

/// The `-j` tokens of the build. Child processes inherit the same jobserver.
pub struct Pool {
    client: Client,
    helper: HelperThread,
    /// The tasks that wait for a token, in admission order.
    waiting: mpsc::Sender<oneshot::Sender<Token>>,
    jobs: NonZeroUsize,
}

impl Pool {
    /// Create the pool with an admission bound of `jobs` (default: the
    /// machine's available parallelism).
    pub fn new(jobs: Option<NonZeroUsize>) -> std::io::Result<Self> {
        let jobs = jobs
            .or_else(|| std::thread::available_parallelism().ok())
            .unwrap_or(NonZeroUsize::MIN);
        let client = Client::new(jobs.get())?;
        let (waiting, tasks) = mpsc::channel::<oneshot::Sender<Token>>();
        let helper = client.clone().into_helper_thread(move |token| {
            // A task that is gone gives its token back.
            let _ = tasks.recv().map(|task| task.send(token));
        })?;
        Ok(Pool {
            client,
            helper,
            waiting,
            jobs,
        })
    }

    /// The admission bound (`-j`).
    pub fn jobs(&self) -> NonZeroUsize {
        self.jobs
    }

    /// The jobserver that a child process inherits.
    pub(crate) fn client(&self) -> Client {
        self.client.clone()
    }

    /// Run one task under a `-j` token: acquired before the task starts,
    /// held until its future completes. The future runs on the caller's own
    /// runtime.
    pub async fn run<F, Fut, R>(&self, task: F) -> Result<R, Error>
    where
        F: FnOnce() -> Fut,
        Fut: Future<Output = Result<R, Error>>,
    {
        let (task_token, token) = oneshot::channel();
        self.waiting
            .send(task_token)
            .map_err(|_| Error::JobserverStopped)?;
        self.helper.request_token();
        let _token = token
            .await
            .map_err(|_| Error::JobserverStopped)?
            .map_err(Error::JobToken)?;
        task().await
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::Arc;
    use std::sync::Mutex;
    use std::sync::atomic::{AtomicUsize, Ordering};

    fn block_on<T>(fut: impl Future<Output = T>) -> T {
        compio::runtime::Runtime::new()
            .expect("compio runtime")
            .block_on(fut)
    }

    #[test]
    fn failed_admission_does_not_start_the_task() {
        block_on(async {
            let client = Client::new(1).unwrap();
            let (waiting, tasks) = mpsc::channel::<oneshot::Sender<Token>>();
            let helper = client
                .clone()
                .into_helper_thread(move |_| {
                    let task = tasks.recv().unwrap();
                    let _ = task.send(Err(std::io::ErrorKind::BrokenPipe.into()));
                })
                .unwrap();
            let pool = Pool {
                client,
                helper,
                waiting,
                jobs: NonZeroUsize::MIN,
            };
            let result = pool
                .run::<_, _, ()>(|| async { panic!("task started without a token") })
                .await;
            assert!(
                matches!(result, Err(Error::JobToken(e)) if e.kind() == std::io::ErrorKind::BrokenPipe)
            );
        });
    }

    /// Every task completes and returns its value.
    #[test]
    fn tasks_come_back() {
        block_on(async {
            let pool = Pool::new(Some(NonZeroUsize::new(3).unwrap())).unwrap();
            let results = futures_util::future::try_join_all(
                (0u64..16).map(|i| pool.run(move || async move { Ok(i * 2) })),
            )
            .await
            .unwrap();
            assert_eq!(results, (0..16).map(|i| i * 2).collect::<Vec<_>>());
        });
    }

    /// `-j 1` strictly serializes in admission order — no task starts before
    /// the previous one ended, even across a real await point.
    #[test]
    fn a_single_permit_serializes() {
        block_on(async {
            let pool = Pool::new(Some(NonZeroUsize::MIN)).unwrap();
            let log: Arc<Mutex<Vec<String>>> = Arc::default();
            futures_util::future::try_join_all((0..4).map(|i| {
                let log = log.clone();
                pool.run(move || async move {
                    log.lock().unwrap().push(format!("start {i}"));
                    compio::runtime::time::sleep(std::time::Duration::from_millis(2)).await;
                    log.lock().unwrap().push(format!("end {i}"));
                    Ok(())
                })
            }))
            .await
            .unwrap();
            let log = log.lock().unwrap().clone();
            let expect: Vec<String> = (0..4)
                .flat_map(|i| [format!("start {i}"), format!("end {i}")])
                .collect();
            assert_eq!(log, expect, "tasks interleaved under -j 1");
        });
    }

    /// The `-j` bound holds under eager admission: with 2 permits and 8
    /// tasks, at most 2 are ever in flight.
    #[test]
    fn the_permit_bound_holds() {
        block_on(async {
            let pool = Pool::new(Some(NonZeroUsize::new(2).unwrap())).unwrap();
            let in_flight = Arc::new(AtomicUsize::new(0));
            let high_water = Arc::new(AtomicUsize::new(0));
            futures_util::future::try_join_all((0..8).map(|_| {
                let in_flight = in_flight.clone();
                let high_water = high_water.clone();
                pool.run(move || async move {
                    let now = in_flight.fetch_add(1, Ordering::SeqCst) + 1;
                    high_water.fetch_max(now, Ordering::SeqCst);
                    compio::runtime::time::sleep(std::time::Duration::from_millis(2)).await;
                    in_flight.fetch_sub(1, Ordering::SeqCst);
                    Ok(())
                })
            }))
            .await
            .unwrap();
            assert!(high_water.load(Ordering::SeqCst) <= 2);
        });
    }

    /// One event loop interleaves up to the admission bound: with 8 permits
    /// and 8 tasks, every task starts before the first one ends.
    #[test]
    fn one_thread_interleaves_to_the_bound() {
        block_on(async {
            let pool = Pool::new(Some(NonZeroUsize::new(8).unwrap())).unwrap();
            let in_flight = Arc::new(AtomicUsize::new(0));
            let high_water = Arc::new(AtomicUsize::new(0));
            futures_util::future::try_join_all((0..8).map(|_| {
                let in_flight = in_flight.clone();
                let high_water = high_water.clone();
                pool.run(move || async move {
                    let now = in_flight.fetch_add(1, Ordering::SeqCst) + 1;
                    high_water.fetch_max(now, Ordering::SeqCst);
                    // Long enough that every task starts before the first
                    // one ends.
                    compio::runtime::time::sleep(std::time::Duration::from_millis(100)).await;
                    in_flight.fetch_sub(1, Ordering::SeqCst);
                    Ok(())
                })
            }))
            .await
            .unwrap();
            let peak = high_water.load(Ordering::SeqCst);
            assert_eq!(peak, 8, "the single loop failed to interleave: peak {peak}");
        });
    }

    /// Child processes spawn and complete on the main event loop.
    #[cfg(unix)]
    #[test]
    fn processes_run_on_the_main_loop() {
        block_on(async {
            let pool = Pool::new(Some(NonZeroUsize::new(4).unwrap())).unwrap();
            let outputs = futures_util::future::try_join_all((0..4).map(|i| {
                pool.run(move || async move {
                    let out = compio::process::Command::new("sh")
                        .args(["-c", &format!("echo pooled-{i}")])
                        .stdout(std::process::Stdio::piped())
                        .expect("pipe stdout")
                        .output()
                        .await
                        .expect("spawn");
                    Ok(String::from_utf8_lossy(&out.stdout).trim().to_owned())
                })
            }))
            .await
            .unwrap();
            assert_eq!(outputs, ["pooled-0", "pooled-1", "pooled-2", "pooled-3"]);
        });
    }
}
