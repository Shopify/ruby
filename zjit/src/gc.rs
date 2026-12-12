//! This module is responsible for marking/moving objects on GC.

use std::collections::HashSet;
use std::ptr::{addr_of, addr_of_mut, null};
use std::{ffi::c_void, ops::Range};
use crate::{cruby::*, state::ZJITState, stats::with_time_stat, virtualmem::CodePtr};
use crate::payload::{IseqPayload, IseqVersionRef, get_iseq_payload_ptr};
use crate::stats::Counter::gc_time_ns;

/// Objects the compiler holds in Rust heap memory, which the GC doesn't scan. Every such VALUE is
/// in this set from when it's stored until the VM lock is released; [rb_zjit_root_mark] pins them.
static mut COMPILE_ROOTS: Option<HashSet<VALUE>> = None;

/// Nesting depth of [with_vm_lock]. [COMPILE_ROOTS] is cleared when the outermost one returns.
static mut JIT_LOCK_DEPTH: usize = 0;

/// Keep `obj` alive and unmoved until ZJIT releases the VM lock.
pub fn pin_for_compile(obj: VALUE) {
    if obj.special_const_p() {
        return;
    }
    unsafe { (*addr_of_mut!(COMPILE_ROOTS)).get_or_insert_with(HashSet::new).insert(obj) };
}

/// [pin_for_compile] for pointers to GC-managed objects such as ISEQs and CMEs.
pub fn pin_ptr_for_compile<T>(ptr: *const T) {
    pin_for_compile(VALUE(ptr as usize));
}

/// Return true if `obj` is pinned by [pin_for_compile].
pub fn pinned_for_compile(obj: VALUE) -> bool {
    obj.special_const_p() || unsafe { &*addr_of!(COMPILE_ROOTS) }.as_ref().is_some_and(|roots| roots.contains(&obj))
}

/// Assert that `obj` is pinned by [pin_for_compile] and was neither freed nor moved.
#[cfg(debug_assertions)]
pub fn assert_pinned_for_compile(obj: VALUE) {
    assert!(pinned_for_compile(obj), "a compile holds an unpinned object: {obj:?}");
    assert!(obj.special_const_p() || !matches!(obj.builtin_type(), RUBY_T_NONE | RUBY_T_MOVED), "a compile holds a dead object: {obj:?}");
}

/// Called by [with_vm_lock] after acquiring the VM lock.
pub fn enter_jit_lock() {
    unsafe {
        *addr_of_mut!(JIT_LOCK_DEPTH) += 1;
        #[cfg(debug_assertions)]
        if *addr_of!(JIT_LOCK_DEPTH) == 1 {
            set_gc_stress(true);
        }
    }
}

/// Called by [with_vm_lock] before releasing the VM lock.
pub fn leave_jit_lock() {
    unsafe {
        let depth = addr_of_mut!(JIT_LOCK_DEPTH);
        *depth -= 1;
        if *depth == 0 {
            #[cfg(debug_assertions)]
            set_gc_stress(false);
            if let Some(roots) = (*addr_of_mut!(COMPILE_ROOTS)).as_mut() {
                roots.clear();
            }
        }
    }
}

/// Test hook that runs a GC at every allocation while ZJIT holds the VM lock.
/// ZJIT_COMPILE_GC_STRESS=full|lazy|compact picks a full GC, one that leaves sweeping, or compaction.
/// `move` instead moves every movable object at each [compile_gc_point].
#[cfg(debug_assertions)]
#[derive(Clone, Copy, PartialEq, Debug)]
pub enum CompileGcStress { Off, Full, Lazy, Compact, Move }

#[cfg(debug_assertions)]
static mut COMPILE_GC_STRESS: Option<CompileGcStress> = None;

#[cfg(debug_assertions)]
fn compile_gc_stress() -> CompileGcStress {
    let mode = unsafe { &mut *addr_of_mut!(COMPILE_GC_STRESS) };
    *mode.get_or_insert_with(|| match std::env::var("ZJIT_COMPILE_GC_STRESS").as_deref() {
        Err(_) => CompileGcStress::Off,
        Ok("full") => CompileGcStress::Full,
        Ok("lazy") => CompileGcStress::Lazy,
        Ok("compact") => CompileGcStress::Compact,
        Ok("move") => CompileGcStress::Move,
        Ok(mode) => panic!("ZJIT_COMPILE_GC_STRESS must be full, lazy, compact or move: {mode}"),
    })
}

#[cfg(test)]
pub fn set_compile_gc_stress(mode: CompileGcStress) {
    unsafe { *addr_of_mut!(COMPILE_GC_STRESS) = Some(mode) };
    init_compile_gc_stress();
}

#[cfg(debug_assertions)]
fn set_gc_stress(enable: bool) {
    let mode = compile_gc_stress();
    if matches!(mode, CompileGcStress::Off | CompileGcStress::Move) {
        return;
    }
    let stress = match (enable, mode) {
        (false, _) => Qfalse,
        (true, CompileGcStress::Lazy) => VALUE::fixnum_from_usize(1 << 1), // gc_stress_no_immediate_sweep
        (true, _) => Qtrue,
    };
    unsafe { rb_gc_stress_set(stress) };
}

/// Make every stress GC compact for [CompileGcStress::Compact]. Called once outside of any instruction.
#[cfg(debug_assertions)]
pub fn init_compile_gc_stress() {
    if compile_gc_stress() == CompileGcStress::Compact {
        unsafe {
            let gc = rb_const_get(rb_cObject, rust_str_to_id("GC"));
            rb_funcallv(gc, rust_str_to_id("auto_compact="), 1, &Qtrue);
        }
    }
}

/// Set while code is patched, which may overwrite VALUEs at gc_offsets. Patching must not allocate.
#[cfg(debug_assertions)]
static mut PATCHING_CODE: bool = false;

#[cfg(debug_assertions)]
pub fn set_patching_code(patching: bool) {
    unsafe { *addr_of_mut!(PATCHING_CODE) = patching };
}

/// Test hook: run a GC here as if the compile allocated, when [CompileGcStress] is on.
#[cfg(debug_assertions)]
pub fn compile_gc_point() {
    let patching = unsafe { *addr_of!(PATCHING_CODE) };
    if unsafe { *addr_of!(JIT_LOCK_DEPTH) } == 0 || patching {
        return;
    }
    match compile_gc_stress() {
        CompileGcStress::Off => {}
        // It runs the GC even if it's disabled, so skip non-main Ractors, which compile with it disabled
        CompileGcStress::Move => if unsafe { rb_jit_main_ractor_p() } {
            unsafe { rb_gc_verify_compaction_toward_empty() };
        },
        CompileGcStress::Full | CompileGcStress::Lazy | CompileGcStress::Compact => unsafe { rb_ary_new_capa(0); },
    }
}

/// Assert that a compile pinned every object in its HIR and in the code it wrote.
#[cfg(debug_assertions)]
pub fn assert_compile_roots(function: &crate::hir::Function, cb: &crate::asm::CodeBlock, gc_offsets: &[CodePtr]) {
    function.assert_gc_refs_pinned();
    for &offset in gc_offsets.iter() {
        let obj = unsafe { (offset.raw_ptr(cb) as *const VALUE).read_unaligned() };
        assert_pinned_for_compile(obj);
    }
}

fn mark_compile_roots() {
    let Some(roots) = (unsafe { &*addr_of!(COMPILE_ROOTS) }).as_ref() else { return };
    for &obj in roots.iter() {
        unsafe { rb_gc_mark(obj) };
    }
}

/// GC callback for marking GC objects in the per-ISEQ payload.
#[unsafe(no_mangle)]
pub extern "C" fn rb_zjit_iseq_mark(payload: *mut c_void) {
    #[cfg(debug_assertions)]
    assert!(!unsafe { *addr_of!(PATCHING_CODE) }, "GC ran while ZJIT was patching code");
    let payload = if payload.is_null() {
        return; // nothing to mark
    } else {
        // SAFETY: The GC takes the VM lock while marking, which
        // we assert, so we should be synchronized and data race free.
        //
        // For aliasing, having the VM lock hopefully also implies that no one
        // else has an overlapping &mut IseqPayload.
        unsafe {
            rb_assert_holding_vm_lock();
            &*(payload as *const IseqPayload)
        }
    };
    with_time_stat(gc_time_ns, || iseq_mark(payload));
}

/// GC callback for updating GC objects in the per-ISEQ payload.
#[unsafe(no_mangle)]
pub extern "C" fn rb_zjit_iseq_update_references(payload: *mut c_void) {
    #[cfg(debug_assertions)]
    assert!(!unsafe { *addr_of!(PATCHING_CODE) }, "GC ran while ZJIT was patching code");
    let payload = if payload.is_null() {
        return; // nothing to update
    } else {
        // SAFETY: The GC takes the VM lock while marking, which
        // we assert, so we should be synchronized and data race free.
        //
        // For aliasing, having the VM lock hopefully also implies that no one
        // else has an overlapping &mut IseqPayload.
        unsafe {
            rb_assert_holding_vm_lock();
            &mut *(payload as *mut IseqPayload)
        }
    };
    with_time_stat(gc_time_ns, || iseq_update_references(payload));
}

/// GC callback for finalizing an ISEQ. ISEQs are shareable, so sweeping one only happens during
/// global GC or when there's 1 Ractor running so it doesn't have to be protected by a lock.
#[unsafe(no_mangle)]
pub extern "C" fn rb_zjit_iseq_free(iseq: IseqPtr) {
    if !ZJITState::has_instance() {
        return;
    }
    debug_assert!(!pinned_for_compile(VALUE::from(iseq)), "freeing an ISEQ pinned by a compile");

    ZJITState::get_invariants().forget_iseq(iseq);

    // If ZJIT has never created a payload for this ISEQ, do nothing.
    let payload_ptr = get_iseq_payload_ptr(iseq);
    if payload_ptr.is_null() {
        return;
    }

    // Take ownership of the payload and unset it from the ISEQ.
    let payload = unsafe { Box::from_raw(payload_ptr) };
    unsafe { rb_iseq_clear_jit_payload(iseq) };

    // Clear IseqVersion references. Patch points may hold raw pointers to them, so
    // they have to outlive the ISEQ. They're dropped when the assumption is broken.
    for &version in payload.versions.iter() {
        unsafe { (*version.as_ptr()).iseq = null() };
    }

    // Free the IseqPayload.
    drop(payload);
}

/// GC callback for finalizing a CME. CMEs are shareable, so sweeping one only happens during
/// global GC or when there's 1 Ractor running so it doesn't have to be protected by a lock.
#[unsafe(no_mangle)]
pub extern "C" fn rb_zjit_cme_free(cme: *const rb_callable_method_entry_struct) {
    if !ZJITState::has_instance() {
        return;
    }
    debug_assert!(!pinned_for_compile(VALUE(cme as usize)), "freeing a CME pinned by a compile");
    let invariants = ZJITState::get_invariants();
    invariants.forget_cme(cme);
}

/// GC callback for finalizing a class. Classes are shareable, so sweeping one only happens during
/// global GC or when there's 1 Ractor running so it doesn't have to be protected by a lock.
#[unsafe(no_mangle)]
pub extern "C" fn rb_zjit_klass_free(klass: VALUE) {
    if !ZJITState::has_instance() {
        return;
    }
    debug_assert!(!pinned_for_compile(klass), "freeing a class pinned by a compile");
    let invariants = ZJITState::get_invariants();
    invariants.forget_klass(klass);
}

/// GC callback after marking, for the object made by rb_zjit_weak_references_new().
/// Drop the weak references to objects that the GC is going to free.
#[unsafe(no_mangle)]
pub extern "C" fn rb_zjit_handle_weak_references(objspace: *mut c_void) {
    if !ZJITState::has_instance() {
        return;
    }
    with_time_stat(gc_time_ns, || ZJITState::get_invariants().handle_weak_references(objspace));
}

/// GC callback for updating object references after all object moves
#[unsafe(no_mangle)]
pub extern "C" fn rb_zjit_root_update_references() {
    if !ZJITState::has_instance() {
        return;
    }
    let invariants = ZJITState::get_invariants();
    invariants.update_references();

    // Update iseq pointers in all JITFrames for GC compaction.
    // rb_execution_context_update only updates JITFrames currently on the stack,
    // but JITFrames not on the stack also need their iseq pointers updated
    // because the JIT code will reuse them on the next call.
    // SAFETY: Only pointers to mutable memory from allocator(s) make it into the list.
    for &jit_frame in ZJITState::get_jit_frames().iter() {
        unsafe { &mut *jit_frame }.update_references();
    }
    // The set is keyed by address, so rebuild it with the new addresses
    let jit_frame_iseqs = ZJITState::get_jit_frame_iseqs();
    *jit_frame_iseqs = jit_frame_iseqs.iter()
        .map(|&iseq| unsafe { rb_gc_location(VALUE::from(iseq)) }.as_iseq())
        .collect();
}

fn iseq_mark(payload: &IseqPayload) {
    // Mark objects retained by profiling instructions
    payload.profile.each_object(|object| {
        unsafe { rb_gc_mark_movable(object); }
    });

    // Mark objects baked in JIT code
    let cb = ZJITState::get_code_block();
    for version in payload.versions.iter() {
        for &offset in unsafe { version.as_ref() }.gc_offsets.iter() {
            let value_ptr: *const u8 = offset.raw_ptr(cb);
            // Creating an unaligned pointer is well defined unlike in C.
            let value_ptr = value_ptr as *const VALUE;

            unsafe {
                let object = value_ptr.read_unaligned();
                rb_gc_mark_movable(object);
            }
        }
    }
}

/// This is a mirror of [iseq_mark].
fn iseq_update_references(payload: &mut IseqPayload) {
    // Move objects retained by profiling instructions
    payload.profile.each_object_mut(|old_object| {
        let new_object = unsafe { rb_gc_location(*old_object) };
        if *old_object != new_object {
            *old_object = new_object;
        }
    });

    for &version in payload.versions.iter() {
        iseq_version_update_references(version);
    }
}

fn iseq_version_update_references(mut version: IseqVersionRef) {
    // Move ISEQ in the payload
    unsafe { version.as_mut() }.iseq = unsafe { rb_gc_location(version.as_ref().iseq.into()) }.as_iseq();

    // Move ISEQ references in incoming IseqCalls
    for iseq_call in unsafe { version.as_mut() }.incoming.iter_mut() {
        let old_iseq = iseq_call.iseq.get();
        let new_iseq = unsafe { rb_gc_location(VALUE(old_iseq as usize)) }.0 as IseqPtr;
        if old_iseq != new_iseq {
            iseq_call.iseq.set(new_iseq);
        }
    }

    // Move ISEQ references in outgoing IseqCalls
    for iseq_call in unsafe { version.as_mut() }.outgoing.iter_mut() {
        let old_iseq = iseq_call.iseq.get();
        let new_iseq = unsafe { rb_gc_location(VALUE(old_iseq as usize)) }.0 as IseqPtr;
        if old_iseq != new_iseq {
            iseq_call.iseq.set(new_iseq);
        }
    }

    // Move objects baked in JIT code.
    // The code region is already writable because rb_zjit_mark_all_writable() was called
    // before the GC update_references phase. We write directly to avoid per-page mprotect calls.
    let cb = ZJITState::get_code_block();
    for &offset in unsafe { version.as_ref() }.gc_offsets.iter() {
        let value_ptr: *const u8 = offset.raw_ptr(cb);
        // Creating an unaligned pointer is well defined unlike in C.
        let value_ptr = value_ptr as *const VALUE;

        let object = unsafe { value_ptr.read_unaligned() };
        let new_addr = unsafe { rb_gc_location(object) };

        // Only write when the VALUE moves, to be copy-on-write friendly.
        if new_addr != object {
            let value_ptr = value_ptr as *mut VALUE;
            unsafe { value_ptr.write_unaligned(new_addr) };
        }
    }
}

/// Append a set of gc_offsets to the iseq's payload
pub fn append_gc_offsets(iseq: IseqPtr, mut version: IseqVersionRef, offsets: &Vec<CodePtr>) {
    unsafe { version.as_mut() }.gc_offsets.extend(offsets);

    // Call writebarrier on each newly added value
    let cb = ZJITState::get_code_block();
    for &offset in offsets.iter() {
        let value_ptr: *const u8 = offset.raw_ptr(cb);
        let value_ptr = value_ptr as *const VALUE;
        unsafe {
            let object = value_ptr.read_unaligned();
            VALUE::from(iseq).write_barrier(object);
        }
    }
}

/// Remove GC offsets that overlap with a given removed_range.
/// We do this when invalidation rewrites some code with a jump instruction
/// and GC offsets are corrupted by the rewrite, assuming no on-stack code
/// will step into the instruction with the GC offsets after invalidation.
pub fn remove_gc_offsets(mut version: IseqVersionRef, removed_range: &Range<CodePtr>) {
    unsafe { version.as_mut() }.gc_offsets.retain(|&gc_offset| {
        let offset_range = gc_offset..(gc_offset.add_bytes(SIZEOF_VALUE));
        !ranges_overlap(&offset_range, removed_range)
    });
}

/// Return true if given `Range<CodePtr>` ranges overlap with each other
fn ranges_overlap<T>(left: &Range<T>, right: &Range<T>) -> bool where T: PartialOrd {
    left.start < right.end && right.start < left.end
}

/// GC callback for making all JIT code writable before updating references in bulk.
/// This avoids toggling W^X permissions per-page during GC compaction.
#[unsafe(no_mangle)]
pub extern "C" fn rb_zjit_mark_all_writable() {
    if !ZJITState::has_instance() {
        return;
    }
    ZJITState::get_code_block().mark_all_writable();
}

/// GC callback for making all JIT code executable after updating references in bulk.
#[unsafe(no_mangle)]
pub extern "C" fn rb_zjit_mark_all_executable() {
    if !ZJITState::has_instance() {
        return;
    }
    ZJITState::get_code_block().mark_all_executable();
}

/// Callback for marking GC objects inside [crate::invariants::Invariants].
#[unsafe(no_mangle)]
pub extern "C" fn rb_zjit_root_mark() {
    mark_compile_roots();

    // Mark iseq pointers in all JITFrames. JITFrames that are currently on the
    // stack are also marked via rb_execution_context_mark_ctx, but JITFrames not on
    // the stack still need their iseqs kept alive because JIT code will reuse them.
    if !ZJITState::has_instance() {
        return;
    }
    // There are far fewer distinct ISEQs than JITFrames, so mark the ISEQs without
    // loading every JITFrame.
    with_time_stat(gc_time_ns, || {
        for &iseq in ZJITState::get_jit_frame_iseqs().iter() {
            unsafe { rb_gc_mark_movable(VALUE::from(iseq)); }
        }
    });
}

#[cfg(test)]
mod tests {
    use crate::cruby::*;
    use crate::cruby::test_utils::{eval, with_rubyvm};
    use crate::options::set_call_threshold;
    use super::{CompileGcStress, compile_gc_point, pin_for_compile, set_compile_gc_stress};

    #[test]
    fn test_pinned_objects_survive_compacting_gc_under_lock() {
        with_rubyvm(|| {
            set_compile_gc_stress(CompileGcStress::Compact);
            with_vm_lock(src_loc!(), || {
                let objects: Vec<VALUE> = (0..100).map(|_| {
                    let object = unsafe { rb_ary_new_capa(1) };
                    pin_for_compile(object);
                    object
                }).collect();
                compile_gc_point();
                for &object in objects.iter() {
                    assert_eq!(object.builtin_type(), RUBY_T_ARRAY);
                }
            });
            set_compile_gc_stress(CompileGcStress::Off);
        });
    }

    /// Regression test that freeing an ISEQ must not leave an `IseqPayload` behind.
    #[test]
    fn test_freed_iseqs_do_not_retain_payloads() {
        with_rubyvm(|| {
            // A high call threshold to keep any ISEQs out of the JIT
            let old_call_threshold = unsafe { crate::options::rb_zjit_call_threshold };
            set_call_threshold(1_000_000);

            eval(r#"
                def zjit_eval_iseqs(n)
                  n.times do |i|
                    eval("def __zjit_churn#{i}(x) = x + 1", TOPLEVEL_BINDING, "zjit_churn#{i}.rb")
                    send(:"__zjit_churn#{i}", i)
                    Object.send(:remove_method, :"__zjit_churn#{i}")
                  end
                  3.times { GC.start }
                end
            "#);

            // Each iteration creates and frees several ISEQs. It should not grow the heap usage.
            let alloc_bytes_after_eval = |n: usize| {
                eval(&format!("zjit_eval_iseqs({n})"));
                crate::stats::zjit_alloc_bytes()
            };
            let small = alloc_bytes_after_eval(200);
            let large = alloc_bytes_after_eval(2000);

            set_call_threshold(old_call_threshold);

            let alloc_growth = large.saturating_sub(small);
            assert!(alloc_growth < 100_000, "zjit_alloc_bytes grew by {alloc_growth} bytes across freed ISEQs");
        });
    }
}
