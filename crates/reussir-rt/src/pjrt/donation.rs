//! Launch-time donation. The compiler's ownership analysis decides which
//! inputs may be donated (permission), guarded by uniqueness checks, and which
//! inputs are provably the same buffer (mapping). This module decides whether
//! donating is worthwhile from the launch's actual buffers.
//!
//! Physical shard handles are compared across all devices, so an input aliased
//! on any device is never donated. An automatic donor needs permission, a
//! result of the same logical byte size, and at least [`MIN_DONATION_BYTES`] of
//! device allocation; larger inputs are considered first, and each result
//! takes at most one donor. When the plugin cannot report allocation sizes,
//! nothing is donated automatically. Explicit donors and aliases skip the size
//! policy but still fail on missing permission or physical aliasing.
//!
//! Only the chosen program is built on an executable-cache miss; no donor
//! subsets are enumerated. Donation lets PJRT reuse a buffer; it does not
//! guarantee that it will.
use super::{
    Buffer, Error, Result,
    api::{Api, non_null},
    context,
    sys::*,
};
use reussir_stablehlo::{Argument, Donation, ResultType};
use std::collections::HashSet;

// A conservative compile/amortization floor, in total physical allocation bytes.
// This is a policy choice, not an ownership condition or a promise of XLA reuse.
const MIN_DONATION_BYTES: u64 = 4096;

#[derive(Debug)]
pub(super) struct BufferFacts {
    pub(super) handles: Vec<usize>,
    pub(super) logical_bytes: u64,
    pub(super) allocated_bytes: u64,
}

pub(super) fn donation_inputs(
    facts: &[BufferFacts],
    permissions: &[u8],
    mapping: &[u32],
    explicit: &[u32],
    aliases: &[[u32; 2]],
    minimum: u64,
) -> Result<DonationInputs> {
    let count = facts.len();
    if permissions.len() != count || mapping.len() != count {
        return Err(Error::local("donation permission/mapping count mismatch"));
    }
    for (i, &rep) in mapping.iter().enumerate() {
        let rep = rep as usize;
        if rep > i || mapping[rep] as usize != rep || facts[i].handles != facts[rep].handles {
            return Err(Error::local(
                "donation mapping does not match physical input identities",
            ));
        }
    }
    let distinct = |i: usize| {
        let handles: HashSet<_> = facts[i].handles.iter().copied().collect();
        // Check across every device, including duplicate handles within a donor.
        handles.len() == facts[i].handles.len()
            && !handles.contains(&0)
            && facts.iter().enumerate().all(|(j, other)| {
                mapping[j] as usize == i || other.handles.iter().all(|p| !handles.contains(p))
            })
    };
    let normalized = facts
        .iter()
        .enumerate()
        .map(|(i, fact)| DonationFact {
            distinct: distinct(i),
            logical_bytes: fact.logical_bytes,
            allocated_bytes: fact.allocated_bytes,
        })
        .collect();
    Ok(DonationInputs {
        facts: normalized,
        permissions: permissions.to_vec(),
        mapping: mapping.to_vec(),
        explicit: explicit.to_vec(),
        aliases: aliases.to_vec(),
        minimum,
    })
}

/// Compilation-relevant buffer facts, without process-local buffer addresses.
/// Revalidate physical identities at every launch before looking up this key.
#[derive(Debug, serde::Serialize)]
pub(super) struct DonationInputs {
    facts: Vec<DonationFact>,
    permissions: Vec<u8>,
    mapping: Vec<u32>,
    explicit: Vec<u32>,
    aliases: Vec<[u32; 2]>,
    minimum: u64,
}

#[derive(Debug, serde::Serialize)]
struct DonationFact {
    distinct: bool,
    logical_bytes: u64,
    allocated_bytes: u64,
}

impl DonationInputs {
    pub(super) fn select(&self, results: &[ResultType]) -> Result<Donation> {
        let output_bytes: Vec<_> = results.iter().map(result_bytes).collect();
        self.select_bytes(&output_bytes)
    }

    fn select_bytes(&self, output_bytes: &[u64]) -> Result<Donation> {
        let Self {
            facts,
            permissions,
            mapping,
            explicit,
            aliases,
            minimum,
        } = self;
        let count = facts.len();
        let mut donors = Vec::new();
        if !explicit.is_empty() || !aliases.is_empty() {
            if mapping
                .iter()
                .enumerate()
                .any(|(i, &rep)| rep as usize != i)
            {
                return Err(Error::local(
                    "explicit donation contracts cannot remap inputs",
                ));
            }
            for &i in explicit {
                let i = i as usize;
                if i >= count
                    || permissions[i] == 0
                    || !facts[i].distinct
                    || donors.contains(&(i as u32))
                {
                    return Err(Error::local(
                        "explicit donation requires unique ownership and distinct physical buffers",
                    ));
                }
                donors.push(i as u32);
            }
            let mut outputs = HashSet::new();
            let mut inputs = HashSet::new();
            for &[input, output] in aliases {
                if !donors.contains(&input)
                    || output as usize >= output_bytes.len()
                    || !outputs.insert(output)
                    || !inputs.insert(input)
                {
                    return Err(Error::local("invalid explicit input/output alias"));
                }
            }
        } else {
            let mut candidates: Vec<_> = (0..count)
                .filter(|&i| {
                    mapping[i] as usize == i
                        && mapping
                            .iter()
                            .enumerate()
                            .all(|(j, &rep)| rep as usize != i || permissions[j] != 0)
                        && facts[i].logical_bytes != 0
                        && facts[i].allocated_bytes >= *minimum
                        && facts[i].distinct
                })
                .collect();
            candidates.sort_by_key(|&i| (std::cmp::Reverse(facts[i].allocated_bytes), i));
            let mut available = output_bytes.to_vec();
            for i in candidates {
                if let Some(output) = available
                    .iter_mut()
                    .find(|bytes| **bytes == facts[i].logical_bytes)
                {
                    *output = 0;
                    donors.push(i as u32);
                }
            }
        }
        donors.sort_unstable();
        // Keep the baseline signature when there is no profitable donation. Do not
        // manufacture a second bytecode form merely because inputs are duplicated.
        let mapping = if donors.is_empty() {
            (0..count as u32).collect()
        } else {
            mapping.to_vec()
        };
        Ok(Donation {
            mapping,
            donors,
            aliases: aliases.to_vec(),
        })
    }
}

// Bytes of a refined result, or 0 when unknown, which never matches a donor.
fn result_bytes(result: &ResultType) -> u64 {
    let element = u64::from(result.element_bits.div_ceil(8));
    result
        .dimensions
        .iter()
        .try_fold(element, |n, &dim| n.checked_mul(u64::try_from(dim).ok()?))
        .unwrap_or(0)
}

macro_rules! buf_ty {
    ($name:ident) => {
        paste::paste! { [<PJRT_Buffer_Type_PJRT_Buffer_Type_ $name>] }
    };
    ($($name:ident),+ $(,)?) => {
        [$(buf_ty!($name)),+]
    };
}

#[allow(non_upper_case_globals)]
fn element_bytes(element: PJRT_Buffer_Type) -> Option<u64> {
    match element {
        buf_ty!(PRED) | buf_ty!(S8) | buf_ty!(U8) | buf_ty!(F8E8M0FNU) => Some(1),
        buf_ty!(F8E5M2) | buf_ty!(F8E4M3FN) | buf_ty!(F8E4M3) | buf_ty!(F8E3M4) => Some(1),
        buf_ty!(F8E4M3B11FNUZ) | buf_ty!(F8E5M2FNUZ) | buf_ty!(F8E4M3FNUZ) => Some(1),
        buf_ty!(S16) | buf_ty!(U16) | buf_ty!(F16) | buf_ty!(BF16) => Some(2),
        buf_ty!(S32) | buf_ty!(U32) | buf_ty!(F32) => Some(4),
        buf_ty!(S64) | buf_ty!(U64) | buf_ty!(F64) | buf_ty!(C64) => Some(8),
        buf_ty!(C128) => Some(16),
        _ => None,
    }
}

fn element_type(api: Api, buffer: *mut PJRT_Buffer) -> Result<PJRT_Buffer_Type> {
    // Api validates a prefix that contains this field; do not borrow its tail.
    let query = unsafe { (*api.0.as_ptr()).PJRT_Buffer_ElementType }
        .ok_or_else(|| Error::local("PjRt API lacks PJRT_Buffer_ElementType"))?;
    let args = PJRT_Buffer_ElementType_Args {
        struct_size: PJRT_Buffer_ElementType_Args_STRUCT_SIZE as usize,
        buffer,
        ..Default::default()
    };
    Ok(api.call(query, args)?.type_)
}

// Profitability queries are optional. A missing or failed query means there
// is insufficient information to justify automatic donation of this input.
fn allocation_info(api: Api, buffer: *mut PJRT_Buffer) -> Option<(PJRT_Buffer_Type, u64, u64)> {
    // Api validates a prefix containing these fields; avoid borrowing its tail.
    let size = unsafe { (*api.0.as_ptr()).PJRT_Buffer_OnDeviceSizeInBytes }?;
    let element = element_type(api, buffer).ok()?;
    let bytes = element_bytes(element)?;
    let size = api
        .call(
            size,
            PJRT_Buffer_OnDeviceSizeInBytes_Args {
                struct_size: PJRT_Buffer_OnDeviceSizeInBytes_Args_STRUCT_SIZE as usize,
                buffer,
                ..Default::default()
            },
        )
        .ok()?
        .on_device_size_in_bytes;
    Some((element, bytes, size as u64))
}

/// The launch inputs that remain arguments of the specialized program, in
/// order, with the donation contracts renumbered to their positions.
#[derive(Debug, PartialEq, Eq)]
struct RuntimeInputs {
    inputs: Vec<usize>,
    mapping: Vec<u32>,
    explicit: Vec<u32>,
    aliases: Vec<[u32; 2]>,
}

fn runtime_inputs(
    count: usize,
    constants: &[u32],
    mapping: &[u32],
    explicit: &[u32],
    aliases: &[[u32; 2]],
) -> Result<RuntimeInputs> {
    if !constants.windows(2).all(|pair| pair[0] < pair[1])
        || constants.last().is_some_and(|&last| last as usize >= count)
        || mapping.len() != count
        || mapping
            .iter()
            .enumerate()
            .any(|(i, &rep)| rep as usize > i || mapping[rep as usize] as usize != rep as usize)
    {
        return Err(Error::local("invalid constant inputs or donation mapping"));
    }
    let mut position = vec![None; count];
    let mut inputs = Vec::new();
    for (i, slot) in position.iter_mut().enumerate() {
        if constants.binary_search(&(i as u32)).is_err() {
            *slot = Some(inputs.len() as u32);
            inputs.push(i);
        }
    }
    // Inputs proven identical to a constant input map to the first of them.
    let mut constant_representatives = std::collections::HashMap::new();
    let mapping = inputs
        .iter()
        .map(|&i| {
            let rep = mapping[i] as usize;
            position[rep].unwrap_or_else(|| {
                *constant_representatives
                    .entry(rep)
                    .or_insert_with(|| position[i].unwrap())
            })
        })
        .collect();
    let renumber = |input: u32| {
        position
            .get(input as usize)
            .copied()
            .flatten()
            .ok_or_else(|| Error::local("constant inputs cannot be donated or aliased"))
    };
    Ok(RuntimeInputs {
        mapping,
        explicit: explicit
            .iter()
            .map(|&i| renumber(i))
            .collect::<Result<_>>()?,
        aliases: aliases
            .iter()
            .map(|&[input, output]| Ok([renumber(input)?, output]))
            .collect::<Result<_>>()?,
        inputs,
    })
}

/// Read each constant input's value from its first shard; every other input
/// contributes its logical shape.
///
/// # Safety
/// Each constant input descriptor addresses a live rank-zero buffer.
#[allow(non_upper_case_globals)]
unsafe fn specialization(
    api: Api,
    shapes: &[Vec<i64>],
    inputs: &[*const *mut PJRT_Buffer],
    constants: &[u32],
) -> Result<Vec<Argument>> {
    let mut arguments: Vec<_> = shapes.iter().cloned().map(Argument::Shape).collect();
    for &constant in constants {
        if !shapes[constant as usize].is_empty() {
            return Err(Error::local("constant input must be a rank-zero scalar"));
        }
        let descriptor = inputs[constant as usize];
        non_null(descriptor.cast_mut(), "input descriptor")?;
        let buffer = Buffer::new(unsafe { *descriptor })?;
        unsafe { buffer.dimensions(api, std::ptr::null_mut(), 0) }?;
        let (bytes, decode): (_, fn([u8; 8]) -> i64) = match element_type(api, buffer.as_ptr())? {
            buf_ty!(PRED) => (1, |b| i64::from(b[0] != 0)),
            buf_ty!(S8) => (1, |b| i64::from(b[0] as i8)),
            buf_ty!(U8) => (1, |b| i64::from(b[0])),
            buf_ty!(S16) => (2, |[a, b, ..]| i64::from(i16::from_ne_bytes([a, b]))),
            buf_ty!(U16) => (2, |[a, b, ..]| i64::from(u16::from_ne_bytes([a, b]))),
            buf_ty!(S32) => (4, |[a, b, c, d, ..]| {
                i64::from(i32::from_ne_bytes([a, b, c, d]))
            }),
            buf_ty!(U32) => (4, |[a, b, c, d, ..]| {
                i64::from(u32::from_ne_bytes([a, b, c, d]))
            }),
            buf_ty!(S64) | buf_ty!(U64) => (8, i64::from_ne_bytes),
            _ => return Err(Error::local("constant input must be an integer scalar")),
        };
        let mut raw = 0u64;
        unsafe { buffer.to_host_impl(api, std::ptr::from_mut(&mut raw).cast(), bytes, None) }?;
        arguments[constant as usize] = Argument::Constant(decode(raw.to_ne_bytes()));
    }
    Ok(arguments)
}

/// Inputs and shards are live borrowed buffers until synchronous execution
/// ends. `constants` lists, in increasing order, the inputs whose values the
/// kernel is specialized on; they are not passed to the executable.
#[allow(clippy::too_many_arguments)]
pub(super) unsafe fn launch(
    code: &[u8],
    checksum: &[u8],
    options: &[u8],
    shapes: Vec<Vec<i64>>,
    inputs: &[*const *mut PJRT_Buffer],
    constants: &[u32],
    devices: &[i32],
    permissions: &[u8],
    mapping: &[u32],
    explicit: &[u32],
    aliases: &[[u32; 2]],
    output_count: usize,
) -> Result<Vec<Vec<*mut PJRT_Buffer>>> {
    let context = context::get()?;
    if inputs.len() != shapes.len() || permissions.len() != inputs.len() || devices.is_empty() {
        return Err(Error::local("invalid launch input or device count"));
    }
    let expected = devices
        .iter()
        .map(|&device| {
            context
                .device(usize::try_from(device).map_err(|_| Error::local("negative device index"))?)
                .map(|device| device.as_ptr())
        })
        .collect::<Result<Vec<_>>>()?;
    let runtime = runtime_inputs(inputs.len(), constants, mapping, explicit, aliases)?;
    let cache = &context.executables;
    let api = cache.owner.api;
    let arguments = unsafe { specialization(api, &shapes, inputs, constants) }?;
    let explicit = &runtime.explicit[..];
    let aliases = &runtime.aliases[..];
    let mut facts = Vec::with_capacity(runtime.inputs.len());
    for &i in &runtime.inputs {
        let input = inputs[i];
        non_null(input.cast_mut(), "input descriptor")?;
        let row = unsafe { std::slice::from_raw_parts(input, devices.len()) };
        let mut fact = BufferFacts {
            handles: row.iter().map(|p| *p as usize).collect(),
            logical_bytes: 0,
            allocated_bytes: 0,
        };
        let mut query = explicit.is_empty() && aliases.is_empty() && permissions[i] != 0;
        let mut first_element = None;
        for (device, &buffer) in row.iter().enumerate() {
            non_null(buffer, "input shard")?;
            if !query {
                continue;
            }
            let Some((element, element_bytes, physical)) = allocation_info(api, buffer) else {
                fact.logical_bytes = 0;
                fact.allocated_bytes = 0;
                // Continue to check the remaining shards for null handles.
                query = false;
                continue;
            };
            fact.allocated_bytes = fact
                .allocated_bytes
                .checked_add(physical)
                .ok_or_else(|| Error::local("physical allocation size overflow"))?;
            if device == 0 {
                first_element = Some(element);
                fact.logical_bytes = shapes[i]
                    .iter()
                    .try_fold(element_bytes, |n, &dim| {
                        n.checked_mul(u64::try_from(dim).ok()?)
                    })
                    .unwrap_or(0);
            } else if first_element != Some(element) {
                return Err(Error::local("input shards have inconsistent element types"));
            }
        }
        facts.push(fact);
    }
    for (j, &rep) in runtime.mapping.iter().enumerate() {
        if shapes[runtime.inputs[rep as usize]] != shapes[runtime.inputs[j]] {
            return Err(Error::local("deduplicated arguments have different shapes"));
        }
    }
    let permissions: Vec<_> = runtime.inputs.iter().map(|&i| permissions[i]).collect();
    let donation = donation_inputs(
        &facts,
        &permissions,
        &runtime.mapping,
        explicit,
        aliases,
        MIN_DONATION_BYTES,
    )?;
    let executable =
        cache.compile_program(code, checksum, options, &arguments, &donation, output_count)?;
    let plan = &executable.plan;
    let remapped: Vec<_> = plan
        .inputs
        .iter()
        .map(|&j| inputs[runtime.inputs[j]])
        .collect();
    let denied = plan.non_donatable.clone();
    executable.validate_devices(&expected)?;
    unsafe { executable.execute(&remapped, output_count, &denied) }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn constant_inputs_leave_the_program_and_renumber_contracts() {
        let plain = runtime_inputs(2, &[], &[0, 0], &[], &[]).unwrap();
        assert_eq!((plain.inputs, plain.mapping), (vec![0, 1], vec![0, 0]));
        // Input 2 is the same array as constant input 1, so it becomes its
        // own representative; input 3 then maps to it.
        let mixed = runtime_inputs(4, &[1], &[0, 1, 1, 1], &[3], &[[3, 0]]).unwrap();
        assert_eq!(
            mixed,
            RuntimeInputs {
                inputs: vec![0, 2, 3],
                mapping: vec![0, 1, 1],
                explicit: vec![2],
                aliases: vec![[2, 0]],
            }
        );
        for (constants, explicit) in [(&[1, 0][..], &[][..]), (&[2], &[]), (&[0], &[0])] {
            assert!(runtime_inputs(2, constants, &[0, 1], explicit, &[]).is_err());
        }
        // Reject forward and non-idempotent mappings, also through constants.
        assert!(runtime_inputs(2, &[], &[1, 1], &[], &[]).is_err());
        assert!(runtime_inputs(3, &[1], &[1, 1, 1], &[], &[]).is_err());
        assert!(runtime_inputs(3, &[1], &[0, 0, 1], &[], &[]).is_err());
    }

    #[test]
    fn fp8_element_widths_and_typed_constant_specialization() {
        for t in buf_ty!(F8E5M2, F8E4M3FN, F8E4M3B11FNUZ, F8E5M2FNUZ)
            .into_iter()
            .chain(buf_ty!(F8E4M3FNUZ, F8E4M3, F8E3M4, F8E8M0FNU))
        {
            assert_eq!(element_bytes(t), Some(1));
        }
        assert_eq!(element_bytes(buf_ty!(S4)), None);

        struct Scalar<'a>(&'a [i64], PJRT_Buffer_Type, &'a [u8]);
        unsafe extern "C" fn dims(a: *mut PJRT_Buffer_UnpaddedDimensions_Args) -> *mut PJRT_Error {
            let (a, s) = unsafe { (&mut *a, &*(*a).buffer.cast::<Scalar>()) };
            (a.unpadded_dims, a.num_dims) = (s.0.as_ptr(), s.0.len());
            std::ptr::null_mut()
        }
        unsafe extern "C" fn elem(a: *mut PJRT_Buffer_ElementType_Args) -> *mut PJRT_Error {
            unsafe { (*a).type_ = (*(*a).buffer.cast::<Scalar>()).1 };
            std::ptr::null_mut()
        }
        unsafe extern "C" fn to_host(a: *mut PJRT_Buffer_ToHostBuffer_Args) -> *mut PJRT_Error {
            let (a, s) = unsafe { (&mut *a, &*(*a).src.cast::<Scalar>()) };
            assert_eq!(a.dst_size, s.2.len());
            unsafe { std::ptr::copy_nonoverlapping(s.2.as_ptr(), a.dst.cast(), a.dst_size) };
            a.event = std::ptr::NonNull::<PJRT_Event>::dangling().as_ptr();
            std::ptr::null_mut()
        }
        unsafe extern "C" fn noop<T>(_: *mut T) -> *mut PJRT_Error {
            std::ptr::null_mut()
        }
        let table = PJRT_Api {
            PJRT_Buffer_UnpaddedDimensions: Some(dims),
            PJRT_Buffer_ElementType: Some(elem),
            PJRT_Buffer_ToHostBuffer: Some(to_host),
            PJRT_Event_Await: Some(noop),
            PJRT_Event_Destroy: Some(noop),
            ..Default::default()
        };
        let api = Api(std::ptr::NonNull::from(&table));
        let run = |sh: &[i64], d: &[i64], ty, b: &[u8]| {
            let mut s = Scalar(d, ty, b);
            let row = [std::ptr::from_mut(&mut s).cast::<PJRT_Buffer>()];
            unsafe { specialization(api, &[sh.to_vec()], &[row.as_ptr()], &[0]) }
        };
        let ok = |t, b: &[u8], w| assert_eq!(run(&[], &[], t, b).unwrap(), [Argument::Constant(w)]);
        ok(buf_ty!(PRED), &[2], 1);
        ok(buf_ty!(S8), &(-5i8).to_ne_bytes(), -5);
        ok(buf_ty!(U8), &[250], 250);
        ok(buf_ty!(S16), &(-300i16).to_ne_bytes(), -300);
        ok(buf_ty!(U16), &65000u16.to_ne_bytes(), 65000);
        ok(buf_ty!(S32), &(-1i32).to_ne_bytes(), -1);
        ok(buf_ty!(U32), &u32::MAX.to_ne_bytes(), u32::MAX as i64);
        ok(buf_ty!(S64), &i64::MIN.to_ne_bytes(), i64::MIN);
        ok(buf_ty!(U64), &u64::MAX.to_ne_bytes(), -1);
        assert!(run(&[], &[], buf_ty!(F32), &[0; 4]).is_err());
        assert!(run(&[1], &[], buf_ty!(S64), &[0; 8]).is_err());
        assert!(run(&[], &[2], buf_ty!(S32), &[0; 4]).is_err());
        let empty = PJRT_Api::default();
        assert!(element_type(Api(std::ptr::NonNull::from(&empty)), std::ptr::null_mut()).is_err());
    }

    #[test]
    #[ignore = "requires REUSSIR_PJRT_PLUGIN pointing to a trusted CPU plugin"]
    fn launch_checks_secondary_null_shard_when_profitability_query_exits() {
        let data = [0u8; 2];
        let buffer = unsafe {
            Buffer::from_host(
                0,
                buf_ty!(S4),
                &[2],
                data.as_ptr().cast(),
                None,
                Default::default(),
            )
        }
        .unwrap();
        let row = [buffer.as_ptr(), std::ptr::null_mut()];
        let inputs = [row.as_ptr()];
        let error = unsafe {
            launch(
                b"",
                b"",
                b"",
                vec![vec![2]],
                &inputs,
                &[],
                &[0, 0],
                &[1],
                &[0],
                &[],
                &[],
                0,
            )
        }
        .unwrap_err();
        unsafe { buffer.deallocate().unwrap() };
        assert!(error.message().contains("null input shard"));
    }
    #[test]
    fn missing_profitability_queries_disable_automatic_donation() {
        unsafe extern "C" fn element(args: *mut PJRT_Buffer_ElementType_Args) -> *mut PJRT_Error {
            unsafe { (*args).type_ = 11 }; // PJRT F32.
            std::ptr::null_mut()
        }
        unsafe extern "C" fn size(
            args: *mut PJRT_Buffer_OnDeviceSizeInBytes_Args,
        ) -> *mut PJRT_Error {
            unsafe { (*args).on_device_size_in_bytes = 8192 };
            std::ptr::null_mut()
        }
        let mut table = PJRT_Api::default();
        // Mock callbacks do not dereference their buffer argument.
        let info = |table: &mut PJRT_Api| {
            allocation_info(Api(std::ptr::NonNull::from(table)), std::ptr::null_mut())
        };
        assert_eq!(info(&mut table), None);
        table.PJRT_Buffer_ElementType = Some(element);
        assert_eq!(info(&mut table), None);
        table.PJRT_Buffer_OnDeviceSizeInBytes = Some(size);
        assert_eq!(info(&mut table), Some((11, 4, 8192)));
        table.PJRT_Buffer_ElementType = None;
        assert_eq!(info(&mut table), None);
    }

    fn select(
        facts: &[BufferFacts],
        permissions: &[u8],
        mapping: &[u32],
        explicit: &[u32],
        aliases: &[[u32; 2]],
        output_bytes: &[u64],
        minimum: u64,
    ) -> Result<Donation> {
        donation_inputs(facts, permissions, mapping, explicit, aliases, minimum)?
            .select_bytes(output_bytes)
    }

    fn fact(handles: &[usize], logical: u64, actual: u64) -> BufferFacts {
        BufferFacts {
            handles: handles.to_vec(),
            logical_bytes: logical,
            allocated_bytes: actual,
        }
    }
    #[test]
    fn permission_and_profitability_are_independent() {
        let facts = [fact(&[1], 8192, 8192), fact(&[2], 16, 16)];
        assert!(
            select(&facts, &[0, 1], &[0, 1], &[], &[], &[8192, 16], 4096)
                .unwrap()
                .donors
                .is_empty()
        );
        assert_eq!(
            select(&facts, &[1, 1], &[0, 1], &[], &[], &[8192, 16], 4096)
                .unwrap()
                .donors,
            [0]
        );
        assert_eq!(
            select(&facts, &[1, 1], &[0, 1], &[1], &[], &[16], 4096)
                .unwrap()
                .donors,
            [1]
        );
    }
    #[test]
    fn deduplication_and_all_device_alias_safety() {
        let facts = [fact(&[1, 2], 8192, 8192), fact(&[1, 2], 8192, 8192)];
        let selected = select(&facts, &[1, 1], &[0, 0], &[], &[], &[8192], 4096).unwrap();
        assert_eq!(selected.donors, [0]);
        assert_eq!(selected.mapping, [0, 0]);
        assert!(
            select(&facts, &[1, 0], &[0, 0], &[], &[], &[8192], 4096)
                .unwrap()
                .donors
                .is_empty()
        );
        let crossed = [fact(&[1, 2], 8192, 8192), fact(&[3, 1], 8192, 8192)];
        assert!(
            select(&crossed, &[1, 1], &[0, 1], &[], &[], &[8192], 4096)
                .unwrap()
                .donors
                .is_empty()
        );
        assert!(select(&crossed, &[1, 1], &[0, 1], &[0], &[], &[8192], 4096).is_err());
    }
    #[test]
    fn one_donor_per_output_and_invalid_proofs() {
        let facts = [fact(&[1], 8192, 16384), fact(&[2], 8192, 8192)];
        assert_eq!(
            select(&facts, &[1, 1], &[0, 1], &[], &[], &[8192], 4096)
                .unwrap()
                .donors,
            [0]
        );
        assert!(select(&facts, &[1, 1], &[0, 0], &[], &[], &[8192], 4096).is_err());
        assert!(select(&facts, &[0, 1], &[0, 1], &[0], &[], &[8192], 4096).is_err());
        assert!(select(&facts, &[1, 1], &[0, 1], &[0], &[[0, 2]], &[8192], 4096).is_err());
    }
}
