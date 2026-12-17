//! This module is for native code generation.

#![allow(clippy::let_and_return)]

mod gc_fastpath;

use std::cell::{Cell, RefCell};
use std::collections::HashMap;
use std::rc::Rc;
use std::ffi::{c_int, c_long, c_void};
use std::slice;

use crate::asm::LabelName;
use crate::backend::current::ALLOC_REGS;
use crate::invariants::{
    track_bop_assumption, track_cme_assumption, track_no_ep_escape_assumption, track_no_trace_point_assumption,
    track_single_ractor_assumption, track_stable_constant_names_assumption, track_no_singleton_class_assumption,
    track_root_box_assumption, track_no_newobj_hook_assumption
};
use crate::gc::append_gc_offsets;
use crate::jit_frame::PendingJITFrame;
use crate::payload::{IseqCodePtrs, IseqStatus, IseqVersion, IseqVersionRef, IseqPayload, JITFrame, ResumeEntry, get_iseq_payload_ptr, get_or_create_iseq_payload};
use crate::profile::reset_profiles_remaining;
use crate::perf;
use crate::state::{can_start_compile, rb_zjit_compiling_p, ZJITState};
use crate::stats::{CompileError, exit_counter_for_compile_error, exit_counter_for_unhandled_hir_insn, incr_counter, incr_counter_by, send_fallback_counter, send_fallback_counter_for_method_type, send_fallback_counter_for_super_method_type, send_fallback_counter_ptr_for_opcode, send_fallback_counter_for_optimized_method_type};
use crate::stats::{counter_ptr, with_compile_time_stat, trace_compile_phase, trace_compile_phase_with, Counter, Counter::{compile_time_ns, exit_compile_error}};
use crate::{asm::CodeBlock, cruby::*, options::debug, virtualmem::CodePtr};
use crate::backend::lir::{self, Assembler, CArgLocation, FloatOpKind, C_ARG_OPNDS, C_RET_OPND, CFP, EC, NATIVE_BASE_PTR, NATIVE_STACK_PTR, Opnd, SP, SideExit, SideExitRecompile, SideExitStackMap, SideExitTarget, StackMapEntry, Target, asm_ccall, asm_comment};
use crate::hir::{self, iseq_to_hir, iseq_to_hir_resume, BlockId, Dominators, Invariant, RangeType, SideExitReason::{self, *}, SpecialBackrefSymbol, SpecialObjectType};
use crate::hir::{BlockHandler, CCallVariadicData, CCallWithFrameData, CondBranchFixnumCmpData, CondBranchHasTypeData, Const, FieldName, FixnumCmpOp, FrameState, Function, Insn, InsnId, Recompile, SendDirectData, SendFallbackReason, qualified_method_name};
use crate::hir_type::{types, Type};
use crate::options::{get_option, InlineDepth, DEFAULT_MAX_VERSIONS};
use crate::cast::IntoUsize;

/// Maximum number of compiled versions per ISEQ.
/// Configurable via --zjit-max-versions.
pub fn max_iseq_versions() -> usize {
    unsafe { crate::options::OPTIONS.as_ref() }
        .map_or(DEFAULT_MAX_VERSIONS, |opts| opts.max_versions)
}

/// Sentinel program counter stored in C frames when runtime checks are enabled.
const PC_POISON: Option<*const VALUE> = if cfg!(feature = "runtime_checks") {
    Some(usize::MAX as *const VALUE)
} else {
    None
};

/// Ephemeral code generation state
struct JITState {
    /// ISEQ version that is being compiled, which will be used by PatchPoint
    version: IseqVersionRef,

    /// Low-level IR Operands indexed by High-level IR's Instruction ID
    opnds: Vec<Option<Opnd>>,

    /// Labels for each basic block indexed by the BlockId
    labels: Vec<Option<Target>>,

    /// JIT entry point for the `iseq`
    jit_entries: Vec<Rc<RefCell<JITEntry>>>,

    /// ISEQ calls that need to be compiled later
    iseq_calls: Vec<IseqCallRef>,

    /// The number of native stack slots reserved for JITFrame, one per
    /// simultaneously live frame (`inlining_depth() + 1`), plus one shared slot
    /// for the saved SP register at the bottom. gen_write_jit_frame() and the
    /// inlined frame push write a JITFrame into the slot selected by the current
    /// frame's depth; gen_prepare_non_leaf_call() writes the SP slot.
    jit_frame_size: usize,

    /// Bytes above the top-level SP that a depth-0 stack overflow check needs to cover every
    /// frame push in the function. See function_stack_peak().
    function_stack_peak: usize,

    /// Dominator tree of the HIR function, used to skip redundant stack overflow checks.
    dominators: Dominators,

    /// HIR blocks whose main path has already checked `function_stack_peak` at depth 0.
    stack_checked_blocks: Vec<bool>,

    /// True if the function may execute any non-leaf call needing the SP stack-map anchor.
    needs_base_ptr_anchor: bool,

    /// Raw f64 bits of Float values that have already been decoded or computed, keyed by the
    /// HIR instruction of the Float. Only reused within the same HIR block, where the
    /// definition dominates every later instruction.
    raw_doubles: HashMap<InsnId, (BlockId, Opnd)>,
}

impl JITState {
    /// Create a new JITState instance
    fn new(version: IseqVersionRef, num_insns: usize, num_blocks: usize, jit_frame_size: usize, function_stack_peak: usize, dominators: Dominators, needs_base_ptr_anchor: bool) -> Self {
        JITState {
            version,
            opnds: vec![None; num_insns],
            labels: vec![None; num_blocks],
            jit_entries: Vec::default(),
            iseq_calls: Vec::default(),
            jit_frame_size,
            function_stack_peak,
            dominators,
            stack_checked_blocks: vec![false; num_blocks],
            needs_base_ptr_anchor,
            raw_doubles: HashMap::default(),
        }
    }

    fn stack_overflow_checked_at(&self, mut block: BlockId) -> bool {
        loop {
            if self.stack_checked_blocks[block.0 as usize] {
                return true;
            }
            let idom = self.dominators.idom(block);
            if idom == block {
                return false;
            }
            block = idom;
        }
    }

    /// Retrieve the output of a given instruction that has been compiled
    fn get_opnd(&self, insn_id: InsnId) -> lir::Opnd {
        self.opnds[insn_id].unwrap_or_else(|| panic!("Failed to get_opnd({insn_id})"))
    }

    /// Get the ISEQ for the version currently being compiled.
    fn iseq(&self) -> IseqPtr {
        unsafe { self.version.as_ref().iseq }
    }

    /// Find or create a label for a given BlockId
    fn get_label(&mut self, asm: &mut Assembler, lir_block_id: lir::BlockId, hir_block_id: BlockId) -> Target {
        // Extend labels vector if the requested index is out of bounds
        if lir_block_id.0 >= self.labels.len() {
            self.labels.resize(lir_block_id.0 + 1, None);
        }

        match &self.labels[lir_block_id.0] {
            Some(label) => label.clone(),
            None => {
                let label = asm.new_label(LabelName::Block(hir_block_id, lir_block_id));
                self.labels[lir_block_id.0] = Some(label.clone());
                label
            }
        }
    }

    /// Byte offset from [NATIVE_BASE_PTR] to the slot holding the SP VM stack base pointer.
    fn base_ptr_slot_native_base_ptr_offset(&self) -> i32 {
        -(i32::try_from(SIZEOF_VALUE * self.jit_frame_size).expect("base_ptr_slot_index overflow"))
    }

    /// The VALUE index a frame at `depth` uses to read the saved SP register as
    /// `((VALUE **)cfp->jit_return)[-index]`. Distance between this inline frame's
    /// `jit_return` and first slot past all `jit_frame` slots.
    /// Encoded into [`StackMapEntry::BasePtr`]. See [crate::backend::lir::StackState].
    fn base_ptr_slot_index(&self, depth: InlineDepth) -> u32 {
        (self.jit_frame_size - depth).try_into().expect("base_ptr slot index overflow")
    }
}

impl Assembler {
    /// Emit a conditional jump that splits the current block, creating a new
    /// fall-through block for instructions that follow.
    fn split_block_jump(&mut self, jit: &mut JITState, emit: impl FnOnce(&mut Assembler, Target), target: Target) {
        let hir_block_id = self.current_block().hir_block_id;
        let rpo_idx = self.current_block().rpo_index;

        let fall_through_target = self.new_block(hir_block_id, false, rpo_idx);
        let fall_through_edge = lir::BranchEdge {
            target: fall_through_target,
            args: vec![],
        };
        emit(self, target);
        self.jmp(Target::Block(Box::new(fall_through_edge)));

        self.set_current_block(fall_through_target);

        let label = jit.get_label(self, fall_through_target, hir_block_id);
        self.write_label(label);
    }
}

macro_rules! define_split_jumps {
    ($($name:ident => $insn:ident),+ $(,)?) => {
        impl Assembler {
            $(
                fn $name(&mut self, jit: &mut JITState, target: Target) {
                    self.split_block_jump(jit, |asm, target| asm.push_insn(lir::Insn::$insn(target)), target);
                }
            )+
        }
    };
}

define_split_jumps! {
    jbe => Jbe,
    je => Je,
    jge => Jge,
    jl => Jl,
    jne => Jne,
    jnz => Jnz,
    jo => Jo,
    jo_mul => JoMul,
    jz => Jz,
}

/// Record on the ISEQ payload whether `self` is guaranteed to be a heap object,
/// derived from the owning class of the method entry on `cfp`. Called from compile
/// triggers before the HIR is built so the `self`-producing instructions can be
/// typed precisely. Must be called while holding the VM lock (it writes the payload).
fn update_self_is_heap_object(iseq: IseqPtr, cfp: CfpPtr) {
    let cme = unsafe { rb_vm_frame_method_entry(cfp) };
    let self_is_heap_object = !cme.is_null()
        && iseq_self_is_heap_object(iseq, unsafe { (*cme).owner });
    get_or_create_iseq_payload(iseq).self_is_heap_object = self_is_heap_object;
}

/// Record the lexical scope (cref) of `iseq` if it's not known yet. Folded constant paths use it
/// in [`crate::invariants::rb_zjit_constant_state_changed`]. `cref` is null if ZJIT doesn't record
/// the scope: one that isn't shareable, one pushed by eval, a dynamic one, or one with a singleton
/// class.
/// Must be called while holding the VM lock.
pub fn update_cref(iseq: IseqPtr, cref: *const rb_cref_t) {
    // A top-level ISEQ gets a new cref every time it's evaluated, e.g. with a wrapper module under
    // load(path, true), so don't record one for it or for the blocks in it.
    if unsafe { rb_get_iseq_body_type(rb_get_iseq_body_local_iseq(iseq)) } == ISEQ_TYPE_TOP {
        return;
    }
    let Some(cref) = std::ptr::NonNull::new(cref.cast_mut()) else { return };
    ZJITState::get_invariants().record_iseq_cref(iseq, cref);
}

/// CRuby API to compile a given ISEQ.
/// Exception handlers are compiled by [rb_zjit_resume_entry] instead.
#[unsafe(no_mangle)]
pub extern "C" fn rb_zjit_iseq_gen_entry_point(iseq: IseqPtr, ec: EcPtr) -> *const u8 {
    // Don't compile when there is insufficient native stack space
    if unsafe { rb_ec_stack_check(ec as _) } != 0 {
        incr_counter!(skipped_native_stack_full);
        return std::ptr::null();
    }

    // Take a lock to avoid writing to ISEQ in parallel with Ractors.
    // Don't disable the GC until we know we are going to compile, because
    // rb_gc_disable() finishes lazy sweeping on every call.
    with_vm_lock_no_gc_disable(src_loc!(), || {
        if !can_start_compile() {
            return std::ptr::null();
        }

        let cb = ZJITState::get_code_block();
        let payload = get_or_create_iseq_payload(iseq);
        let last_status = payload.versions.last().map(|version| &unsafe { version.as_ref() }.status);
        match last_status {
            Some(IseqStatus::Compiled(code_ptrs)) => return code_ptrs.start_ptr.raw_ptr(cb),
            Some(IseqStatus::CantCompile(_)) if !get_option!(stats) => return std::ptr::null(),
            _ if payload.versions.len() >= max_iseq_versions() && !get_option!(stats) => return std::ptr::null(),
            _ => {}
        }

        // The current frame is this ISEQ's method frame, so its method entry tells
        // us the owning class and thus whether `self` is always a heap object.
        update_self_is_heap_object(iseq, unsafe { get_ec_cfp(ec) });
        update_cref(iseq, unsafe { rb_zjit_frame_cref(get_ec_cfp(ec)) });

        // Compiling needs the GC disabled. See with_vm_lock().
        let gc_disabled = unsafe { rb_gc_disable() }.test();
        let mut code_ptr = with_compile_time_stat(compile_time_ns, || gen_iseq_entry_point(cb, iseq));
        if !gc_disabled {
            unsafe { rb_gc_enable(); }
        }

        if let Err(err) = &code_ptr {
            // Assert that the ISEQ compiles if RubyVM::ZJIT.assert_compiles is enabled.
            if ZJITState::assert_compiles_enabled() {
                let iseq_location = iseq_get_location(iseq, 0);
                panic!("Failed to compile: {iseq_location}: {err:?}");
            }

            // For --zjit-stats, generate an entry that just increments exit_compilation_failure and exits
            if get_option!(stats) {
                code_ptr = gen_compile_error_counter(cb, err);
            }
        }

        // Always mark the code region executable if asm.compile() has been used.
        // We need to do this even if code_ptr is None because gen_iseq() may have already used asm.compile().
        cb.mark_all_executable();

        code_ptr.map_or(std::ptr::null(), |ptr| ptr.raw_ptr(cb))
    })
}

/// Compile an entry point for a given ISEQ
fn gen_iseq_entry_point(cb: &mut CodeBlock, iseq: IseqPtr) -> Result<CodePtr, CompileError> {
    trace_compile_phase_with(|| iseq_get_location(iseq, 0), || {
        // Compile ISEQ into High-level IR
        let function = crate::stats::with_time_stat(Counter::compile_hir_time_ns, || compile_iseq(iseq).inspect_err(|_| {
            incr_counter!(failed_iseq_count);
        }))?;

        // Compile the High-level IR
        let IseqCodePtrs { start_ptr, .. } = gen_iseq(cb, iseq, Some(&function)).inspect_err(|err| {
            debug!("{err:?}: gen_iseq failed: {}", iseq_get_location(iseq, 0));
        })?;

        Ok(start_ptr)
    })
}

/// Return JIT code that resumes a frame of `iseq` at `insn_idx` with `stack_size` values on its
/// operand stack, or null to keep running the frame in the interpreter. The interpreter calls
/// this when it resumes a frame whose JIT code was unwound, i.e. for exception handlers and for
/// the frames that an exception handler or a non-local exit returns to. See zjit_exec_resume()
/// in vm.c.
///
/// An entry is compiled once a frame has been resumed at the same PC and stack depth
/// [`resume_threshold`] times. An ISEQ that calls haven't profiled, e.g. a rescue clause, is
/// profiled from `--zjit-profile-threshold` resumes like calls to it would.
#[unsafe(no_mangle)]
pub extern "C" fn rb_zjit_resume_entry(ec: EcPtr, iseq: IseqPtr, payload: *const IseqPayload, insn_idx: usize, stack_size: usize) -> *const u8 {
    let (Ok(insn_idx), Ok(stack_size)) = (u16::try_from(insn_idx), u8::try_from(stack_size)) else { return std::ptr::null() };

    // The payload is written only while holding the VM lock, which also stops other Ractors
    // at a barrier, so reading it here without the lock is safe. This fast path only returns
    // compiled entries.
    let find_entry = |payload: &IseqPayload| payload.resume_entries.iter()
        .position(|entry| entry.insn_idx == insn_idx && entry.stack_size == stack_size);
    let entry_idx = unsafe { payload.as_ref() }.and_then(find_entry);
    if let Some(entry_idx) = entry_idx {
        let entry = &unsafe { &*payload }.resume_entries[entry_idx];
        let status = entry.version.map(|version| &unsafe { version.as_ref() }.status);
        if let Some(IseqStatus::Compiled(code_ptrs)) = status {
            incr_counter!(resumed_frame_count);
            // Without the VM lock, another Ractor may be writing code, so don't borrow the code block.
            return code_ptrs.start_ptr.raw_ptr(&ZJITState::get_code_region_base());
        }
        // An entry that failed to compile or used up its versions stays in the interpreter.
        // Don't take the VM lock, which stops every other Ractor, on each resume to find that out.
        if matches!(status, Some(IseqStatus::CantCompile(_))) || entry.num_versions >= max_iseq_versions() {
            incr_counter!(exit_exception_handler);
            return std::ptr::null();
        }
    }
    // Nor when there is nothing to count toward, because ZJIT has stopped compiling.
    if unsafe { !rb_zjit_compiling_p } {
        return std::ptr::null();
    }
    // Otherwise, count the resume and maybe compile the entry. Other Ractors may be doing the same,
    // so hold the VM lock, and the entry may have been compiled since the check above. Don't disable
    // the GC for the lock, since that would finish any lazy sweep on every resume.
    with_vm_lock_no_gc_disable(src_loc!(), || {
        let payload = get_or_create_iseq_payload(iseq);
        let profiled = !payload.versions.is_empty();
        let entry_idx = find_entry(payload).unwrap_or_else(|| {
            payload.resume_entries.push(ResumeEntry { insn_idx, stack_size, count: 0, num_versions: 0, version: None });
            payload.resume_entries.len() - 1
        });
        let entry = &mut payload.resume_entries[entry_idx];
        if let Some(version) = entry.version {
            match &unsafe { version.as_ref() }.status {
                IseqStatus::Compiled(code_ptrs) => {
                    incr_counter!(resumed_frame_count);
                    return code_ptrs.start_ptr.raw_ptr(ZJITState::get_code_block());
                }
                IseqStatus::CantCompile(_) => {
                    incr_counter!(exit_exception_handler);
                    return std::ptr::null();
                }
                IseqStatus::NotCompiled | IseqStatus::Invalidated => {}
            }
        }
        if entry.num_versions >= max_iseq_versions() {
            incr_counter!(exit_exception_handler);
            return std::ptr::null();
        }

        // Like a call to the ISEQ, profile the frames resumed here before compiling the entry,
        // unless calls to the ISEQ already profiled it. Rescue and ensure ISEQs, for example,
        // run only on this path.
        entry.count += 1;
        if !profiled && entry.count == unsafe { crate::options::rb_zjit_profile_threshold } {
            unsafe { rb_zjit_profile_enable(iseq) };
        }
        if entry.count < resume_threshold()
            || !can_start_compile() || unsafe { rb_ec_stack_check(ec as _) } != 0 {
            return std::ptr::null();
        }

        entry.count = 0;
        // Compiling needs the GC disabled. See with_vm_lock().
        let gc_disabled = unsafe { rb_gc_disable() }.test();
        let cb = ZJITState::get_code_block();
        let code_ptr = with_compile_time_stat(compile_time_ns, || gen_resume_entry(cb, iseq, entry_idx));
        cb.mark_all_executable();
        if !gc_disabled {
            unsafe { rb_gc_enable(); }
        }
        code_ptr.map_or_else(|_| {
            incr_counter!(exit_exception_handler);
            std::ptr::null()
        }, |code_ptr| code_ptr.raw_ptr(cb))
    })
}

/// Number of times a frame has to be resumed at the same PC and stack depth to compile a resume
/// entry for it. A resumed frame usually runs only the rest of its body, often just returning
/// what a call returned, which the interpreter runs cheaply, so an entry needs more evidence
/// than a call to pay off its compile time. This is like HotSpot, whose tiered OSR compile
/// threshold for back-edges (Tier4BackEdgeThreshold) is 8x its invocation threshold.
fn resume_threshold() -> u32 {
    unsafe { crate::options::rb_zjit_call_threshold }.saturating_mul(10)
}

/// Compile a version of `iseq` for `payload.resume_entries[entry_idx]`
fn gen_resume_entry(cb: &mut CodeBlock, iseq: IseqPtr, entry_idx: usize) -> Result<CodePtr, CompileError> {
    let payload = get_or_create_iseq_payload(iseq);
    let ResumeEntry { insn_idx, stack_size, .. } = payload.resume_entries[entry_idx];
    let mut version = IseqVersion::new(iseq);
    unsafe { version.as_mut() }.is_resume = true;
    let code_ptrs = trace_compile_phase_with(|| iseq_get_location(iseq, insn_idx.into()), || {
        let function = crate::stats::with_time_stat(Counter::compile_hir_time_ns, || compile_iseq_with_resume(iseq, Some((insn_idx, stack_size))))?;
        gen_iseq_body(cb, iseq, version, Some(&function))
    });
    let result = match code_ptrs {
        Ok(code_ptrs) => {
            let start_ptr = code_ptrs.start_ptr;
            unsafe { version.as_mut() }.status = IseqStatus::Compiled(code_ptrs);
            incr_counter!(compiled_resume_entry_count);
            Ok(start_ptr)
        }
        Err(err) => {
            unsafe { version.as_mut() }.status = IseqStatus::CantCompile(err.clone());
            incr_counter!(failed_iseq_count);
            Err(err)
        }
    };
    let payload = get_or_create_iseq_payload(iseq);
    payload.resume_versions.push(version);
    let entry = &mut payload.resume_entries[entry_idx];
    entry.version = Some(version);
    entry.num_versions += 1;
    result
}

/// Invalidate an ISEQ version and allow it to be recompiled on the next call.
/// Both PatchPoint invalidation and exit-profiling recompilation go through this
/// function, serving as the central point for all invalidation/recompile decisions.
///
/// TODO: evolve this into a general `handle_event(iseq, event)` state machine that
/// handles all compile lifecycle events (interpreter profiles, JIT profiles, invalidation,
/// GC) so that all compile/recompile tuning decisions live in one place.
/// Returns whether `version` was invalidated by this call.
pub fn invalidate_iseq_version(cb: &mut CodeBlock, iseq: IseqPtr, version: &mut IseqVersionRef) -> bool {
    if unsafe { version.as_ref() }.is_resume {
        // Only the interpreter enters a resume entry. rb_zjit_resume_entry() compiles it again.
        let invalidated = !unsafe { version.as_ref() }.is_invalidated();
        unsafe { version.as_mut() }.status = IseqStatus::Invalidated;
        return invalidated;
    }
    let payload = get_or_create_iseq_payload(iseq);
    // Once the code region is full, a new version can't be compiled, so keep this one as at the
    // version limit: its patch points exit, but its other paths and callers keep running JIT code.
    if !unsafe { version.as_ref() }.is_invalidated()
        && payload.versions.len() < max_iseq_versions()
        && !cb.has_dropped_bytes()
    {
        unsafe { version.as_mut() }.status = IseqStatus::Invalidated;
        unsafe { rb_iseq_reset_jit_func(iseq) };

        // Recompile JIT-to-JIT calls into the invalidated ISEQ
        for incoming in unsafe { version.as_ref() }.incoming.iter() {
            if let Err(err) = gen_iseq_call(cb, incoming) {
                debug!("{err:?}: gen_iseq_call failed during invalidation: {}", iseq_get_location(incoming.iseq.get(), 0));
            }
        }
        true
    } else {
        false
    }
}

/// Stub a branch for a JIT-to-JIT call
pub fn gen_iseq_call(cb: &mut CodeBlock, iseq_call: &IseqCallRef) -> Result<(), CompileError> {
    trace_compile_phase("compile_stub", || {
        // Compile a function stub
        let stub_ptr = match iseq_call.stub_addr.get() {
            // When gen_iseq_call() is called from invalidation and therefore this IseqCall has been
            // compiled before, reuse the address of the previously-compiled stub.
            Some(stub_ptr) => {
                // gen_function_stub leaked one Rc reference into the stub's baked IseqCall pointer,
                // and the previous function_stub_hit consumed it. Restore one leaked reference for
                // the next stub hit's Rc::from_raw to reclaim.
                unsafe { Rc::increment_strong_count(Rc::as_ptr(iseq_call)); }
                stub_ptr
            }
            // When gen_iseq_call() is called from gen_iseq_body() and this IseqCall is compiled for
            // the first time, generate a function stub and remember the address in the IseqCall.
            None => {
                let stub_ptr = gen_function_stub(cb, iseq_call.clone()).inspect_err(|err| {
                    debug!("{err:?}: gen_function_stub failed: {}", iseq_get_location(iseq_call.iseq.get(), 0));
                })?;
                iseq_call.stub_addr.set(Some(stub_ptr));
                stub_ptr
            }
        };

        // Update the JIT-to-JIT call to call the stub
        let stub_addr = stub_ptr.raw_ptr(cb);
        let iseq = iseq_call.iseq.get();
        iseq_call.regenerate(cb, |asm| {
            asm_comment!(asm, "call function stub: {}", iseq_get_location(iseq, 0));
            asm.ccall_into(C_RET_OPND, stub_addr, vec![]);
        });
        Ok(())
    })
}

/// Compile a shared JIT entry trampoline
pub fn gen_entry_trampoline(cb: &mut CodeBlock) -> Result<CodePtr, CompileError> {
    // Set up registers for CFP, EC, SP, and basic block arguments
    let mut asm = Assembler::new();
    asm.new_block_without_id("gen_entry_trampoline");
    gen_entry_prologue(&mut asm);

    // Jump to the first block using a call instruction. This trampoline is used
    // as rb_zjit_func_t in jit_exec(), which takes (EC, CFP, rb_jit_func_t).
    // So C_ARG_OPNDS[2] is rb_jit_func_t, which is (EC, CFP) -> VALUE.
    let out = asm.ccall_reg(C_ARG_OPNDS[2], VALUE_BITS);

    // Restore registers for CFP, EC, and SP after use
    asm_comment!(asm, "return to the interpreter");
    asm.frame_teardown(lir::JIT_PRESERVED_REGS);
    asm.cret(out);

    let (code_ptr, gc_offsets) = asm.compile(cb)?;
    assert!(gc_offsets.is_empty());
    perf::register_current_code_range(cb, "entry trampoline", code_ptr);
    Ok(code_ptr)
}

/// Compile an ISEQ into machine code if not compiled yet
fn gen_iseq(cb: &mut CodeBlock, iseq: IseqPtr, function: Option<&Function>) -> Result<IseqCodePtrs, CompileError> {
    // Return an existing pointer if it's already compiled
    let payload = get_or_create_iseq_payload(iseq);
    let last_status = payload.versions.last().map(|version| &unsafe { version.as_ref() }.status);
    match last_status {
        Some(IseqStatus::Compiled(code_ptrs)) => return Ok(code_ptrs.clone()),
        Some(IseqStatus::CantCompile(err)) => return Err(err.clone()),
        _ => {},
    }
    // If the ISEQ already has max versions, do not compile a new version.
    if payload.versions.len() >= max_iseq_versions() {
        return Err(CompileError::IseqVersionLimitReached);
    }

    // Compile the ISEQ. When function is None, this is a lazy compile
    // from a stub hit -- wrap in a trace event covering the full compile.
    let mut version = IseqVersion::new(iseq);
    let start_pos = cb.total_code_bytes();
    let code_ptrs = if function.is_none() {
        trace_compile_phase_with(|| iseq_get_location(iseq, 0), || gen_iseq_body(cb, iseq, version, function))
    } else {
        gen_iseq_body(cb, iseq, version, function)
    };
    match &code_ptrs {
        Ok(code_ptrs) => {
            unsafe { version.as_mut() }.status = IseqStatus::Compiled(code_ptrs.clone());
            incr_counter!(compiled_iseq_count);
            // Give the new version a fresh budget of recompile exits. See exit_recompile().
            payload.num_exits_until_invalidate = get_option!(num_exits_until_invalidate);
            trace_compile_size_with(cb, || iseq_get_location(iseq, 0), start_pos);
        }
        Err(err) => {
            unsafe { version.as_mut() }.status = IseqStatus::CantCompile(err.clone());
            incr_counter!(failed_iseq_count);
        }
    }
    payload.versions.push(version);
    code_ptrs
}

/// Report how many bytes of machine code were generated since `start_pos`.
/// Writes the size to the Perfetto trace as a one-off event (labeled with
/// `name`) and as a point on the running "code size" graph. We call this for
/// method compiles and the startup trampolines, so the code-size graph is
/// attributable from the moment ZJIT starts up.
/// Dynamic names go through [`trace_compile_size_with`] so they're only built when tracing.
pub fn trace_compile_size(cb: &CodeBlock, name: &'static str, start_pos: usize) {
    trace_compile_size_with(cb, || name, start_pos);
}

/// Like [`trace_compile_size`], but only builds the name when tracing is enabled.
pub fn trace_compile_size_with<S: AsRef<str>>(cb: &CodeBlock, name: impl FnOnce() -> S, start_pos: usize) {
    if get_option!(trace_compiles, false) {
        if let Some(tracer) = ZJITState::get_tracer() {
            let end_pos = cb.total_code_bytes();
            let size = u64::try_from(end_pos.saturating_sub(start_pos)).unwrap();
            let end_pos = u64::try_from(end_pos).unwrap();
            tracer.write_compile_size(name().as_ref(), size, end_pos);
            tracer.write_code_size_counter(size, end_pos);
        }
    }
}

/// Compile an ISEQ into machine code
fn gen_iseq_body(cb: &mut CodeBlock, iseq: IseqPtr, mut version: IseqVersionRef, function: Option<&Function>) -> Result<IseqCodePtrs, CompileError> {
    // If we ran out of code region, we shouldn't attempt to generate new code.
    if cb.has_dropped_bytes() {
        return Err(CompileError::OutOfMemory);
    }

    // Convert ISEQ into optimized High-level IR if not given
    let function = match function {
        Some(function) => function,
        None => &crate::stats::with_time_stat(Counter::compile_hir_time_ns, || compile_iseq(iseq))?,
    };

    // Compile the High-level IR
    let (iseq_code_ptrs, gc_offsets, iseq_calls) =
        trace_compile_phase("codegen", || {
            let (iseq_code_ptrs, gc_offsets, iseq_calls) =
                crate::stats::with_time_stat(Counter::compile_lir_time_ns, || gen_function(cb, iseq, version, function))?;

            // Stub callee ISEQs for JIT-to-JIT calls
            trace_compile_phase("generate_jit_jit_stubs", || {
                for iseq_call in iseq_calls.iter() {
                    gen_iseq_call(cb, iseq_call)?;
                }
                Ok::<(), CompileError>(())
            })?;

            Ok((iseq_code_ptrs, gc_offsets, iseq_calls))
        })?;

    // Prepare for GC
    unsafe { version.as_mut() }.outgoing.extend(iseq_calls);
    append_gc_offsets(iseq, version, &gc_offsets);
    Ok(iseq_code_ptrs)
}

/// Compile a function
fn gen_function(cb: &mut CodeBlock, iseq: IseqPtr, version: IseqVersionRef, function: &Function) -> Result<(IseqCodePtrs, Vec<CodePtr>, Vec<IseqCallRef>), CompileError> {
    let (mut jit, asm) = trace_compile_phase("codegen", || {
        // Reserve one JITFrame slot per simultaneously live frame. The top-level
        // frame is depth 0, and each level of inlining adds another frame that
        // can be on the CFP chain at the same time, so we need
        // `inlining_depth() + 1` slots. gen_write_jit_frame() and the inlined
        // frame push select among these slots by the frame's depth, keeping each
        // frame's `cfp->jit_return` pointed at its own slot rather than a shared
        // one.
        //
        // One more slot below those holds the saved SP register that stack maps
        // are anchored on (see base_ptr_slot_offset()).
        let jit_frame_size = function.inlining_depth() + 2;
        let reverse_post_order = function.reverse_post_order();
        let needs_base_ptr_anchor = reverse_post_order.iter().any(|&bb| {
            bb != function.entries_block && function.block(bb).insns().any(|&id| {
                let insn = function.find_ref(id);
                !matches!(
                    insn,
                    Insn::EntryPoint { .. } | Insn::ResumeEntryPoint { .. } | Insn::Return { .. } | Insn::Jump(_)
                    | Insn::CondBranch { .. } | Insn::CondBranchTest { .. } | Insn::CondBranchHasType { .. }
                    | Insn::SideExit { .. } | Insn::PushInlineFrame { .. } | Insn::PopInlineFrame { .. }
                    | Insn::StoreField { .. } | Insn::WriteBarrier { .. }
                ) && !crate::hir_effect::abstract_heaps::Stats
                    .union(crate::hir_effect::abstract_heaps::Control)
                    .includes(insn.effects_of().write_bits())
            })
        });
        let mut jit = JITState::new(version, function.num_insns(), function.num_blocks(), jit_frame_size, function_stack_peak(function), Dominators::new(function), needs_base_ptr_anchor);
        let mut asm = Assembler::new_with_stack_slots(jit_frame_size);

        // Mapping from HIR block IDs to LIR block IDs.
        // This is is a one-to-one mapping from HIR to LIR blocks used for finding
        // jump targets in LIR (LIR should always jump to the head of an HIR block)
        let mut hir_to_lir: Vec<Option<lir::BlockId>> = vec![None; function.num_blocks()];

        // Create all LIR basic blocks corresponding to HIR basic blocks
        for (rpo_idx, &block_id) in reverse_post_order.iter().enumerate() {
            // Skip the entries superblock -- it's an internal CFG artifact
            if block_id == function.entries_block { continue; }
            let lir_block_id = asm.new_block(block_id, function.is_entry_block(block_id), rpo_idx);
            hir_to_lir[block_id] = Some(lir_block_id);
        }

        // Compile each basic block
        for &block_id in reverse_post_order.iter() {
            // Skip the entries superblock -- it's an internal CFG artifact
            if block_id == function.entries_block { continue; }
            // Set the current block to the LIR block that corresponds to this
            // HIR block.
            let lir_block_id = hir_to_lir[block_id].unwrap();
            asm.set_current_block(lir_block_id);

            // Write a label to jump to the basic block
            let label = jit.get_label(&mut asm, lir_block_id, block_id);
            asm.write_label(label);

            let block = function.block(block_id);
            asm_comment!(
                asm, "{block_id}({}): {}",
                block.params().map(|param| format!("{param}")).collect::<Vec<_>>().join(", "),
                iseq_get_location(iseq, block.insn_idx),
            );

            // Compile all parameters
            for (idx, &insn_id) in block.params().enumerate() {
                let insn_id = function.find_id(insn_id);
                // Param does not have operands, so fake a ResolvedInsnId.
                match crate::hir::ResolvedInsnId(insn_id).insn(function) {
                    Insn::Param => {
                        jit.opnds[insn_id] = Some(gen_param(&mut asm, idx));
                    },
                    insn => unreachable!("Non-param insn found in block.params: {insn:?}"),
                }
            }

            // In JIT entry blocks, compile LoadArg instructions before other instructions
            // so that calling convention registers are reserved early, like Param.
            if function.is_entry_block(block_id) {
                for &insn_id in block.insns() {
                    let insn_id = function.find_id(insn_id);
                    // Param does not have operands, so fake a ResolvedInsnId.
                    if let &Insn::LoadArg { idx, .. } = crate::hir::ResolvedInsnId(insn_id).insn(function) {
                        jit.opnds[insn_id] = Some(gen_param(&mut asm, idx as usize));
                    }
                }
            }

            // Compile all instructions
            for (insn_idx, &insn_id) in block.insns().enumerate() {
                let insn = function.find(insn_id);
                let symbol_range = perf::hir_symbol_range_start(&mut asm, &insn);

                asm_comment!(asm, "Insn: {insn_id} {insn}");
                let result = match &insn {
                    Insn::CondBranch { val, if_true, if_false } => {
                        let val_opnd = jit.get_opnd(*val);
                        let true_target = hir_to_lir[if_true.target].unwrap();
                        let false_target = hir_to_lir[if_false.target].unwrap();

                        let true_branch = lir::BranchEdge {
                            target: true_target,
                            args: if_true.args.iter().map(|insn_id| jit.get_opnd(*insn_id)).collect()
                        };

                        let false_branch = lir::BranchEdge {
                            target: false_target,
                            args: if_false.args.iter().map(|insn_id| jit.get_opnd(*insn_id)).collect()
                        };

                        asm.test(val_opnd, val_opnd);
                        asm.push_insn(lir::Insn::Jnz(Target::Block(Box::new(true_branch))));
                        asm.jmp(Target::Block(Box::new(false_branch)));

                        assert!(asm.current_block().insns.last().unwrap().is_terminator());
                        Ok(())
                    }
                    Insn::CondBranchHasType(cond_branch) => {
                        let CondBranchHasTypeData { val, expected, if_true, if_false } = &**cond_branch;
                        let val_opnd = jit.get_opnd(*val);
                        let val_type = function.type_of(*val);

                        let true_branch = lir::BranchEdge {
                            target: hir_to_lir[if_true.target].unwrap(),
                            args: if_true.args.iter().map(|insn_id| jit.get_opnd(*insn_id)).collect()
                        };

                        let false_branch = lir::BranchEdge {
                            target: hir_to_lir[if_false.target].unwrap(),
                            args: if_false.args.iter().map(|insn_id| jit.get_opnd(*insn_id)).collect()
                        };

                        gen_cond_branch_has_type(&mut jit, &mut asm, val_opnd, val_type, *expected, true_branch, false_branch);

                        assert!(asm.current_block().insns.last().unwrap().is_terminator());
                        Ok(())
                    }
                    Insn::CondBranchTest { val, if_true, if_false } => {
                        let val_opnd = jit.get_opnd(*val);

                        let true_branch = lir::BranchEdge {
                            target: hir_to_lir[if_true.target].unwrap(),
                            args: if_true.args.iter().map(|insn_id| jit.get_opnd(*insn_id)).collect()
                        };

                        let false_branch = lir::BranchEdge {
                            target: hir_to_lir[if_false.target].unwrap(),
                            args: if_false.args.iter().map(|insn_id| jit.get_opnd(*insn_id)).collect()
                        };

                        gen_cond_branch_test(&mut asm, val_opnd, true_branch, false_branch);

                        assert!(asm.current_block().insns.last().unwrap().is_terminator());
                        Ok(())
                    }
                    Insn::CondBranchFixnumCmp(cond_branch) => {
                        let CondBranchFixnumCmpData { op, left, right, if_true, if_false } = &**cond_branch;
                        let left_opnd = jit.get_opnd(*left);
                        let right_opnd = jit.get_opnd(*right);

                        let true_branch = lir::BranchEdge {
                            target: hir_to_lir[if_true.target].unwrap(),
                            args: if_true.args.iter().map(|insn_id| jit.get_opnd(*insn_id)).collect()
                        };

                        let false_branch = lir::BranchEdge {
                            target: hir_to_lir[if_false.target].unwrap(),
                            args: if_false.args.iter().map(|insn_id| jit.get_opnd(*insn_id)).collect()
                        };

                        gen_cond_branch_fixnum_cmp(&mut asm, *op, left_opnd, right_opnd, true_branch, false_branch);

                        assert!(asm.current_block().insns.last().unwrap().is_terminator());
                        Ok(())
                    }
                    Insn::Jump(target) => {
                        let lir_target = hir_to_lir[target.target].unwrap();
                        let branch_edge = lir::BranchEdge {
                            target: lir_target,
                            args: target.args.iter().map(|insn_id| jit.get_opnd(*insn_id)).collect()
                        };
                        asm.jmp(Target::Block(Box::new(branch_edge)));
                        assert!(asm.current_block().insns.last().unwrap().is_terminator());

                        // Jump should always be the last instruction in an HIR block
                        assert!(insn_idx == block.insns().len() - 1, "Jump must be the last instruction in HIR block");
                        Ok(())
                    },
                    _ => {
                        gen_insn(cb, &mut jit, &mut asm, function, insn_id, &insn)
                    }
                };

                // Close the current perf range for the HIR instruction.
                if let Some(symbol_range) = &symbol_range {
                    if result.is_ok() && insn.is_terminator() {
                        assert!(asm.current_block().insns.last().is_some_and(|insn| insn.is_terminator()));
                        perf::symbol_range_end_at_block_end(&mut asm, symbol_range);
                    } else {
                        perf::symbol_range_end(&mut asm, symbol_range);
                    }
                }

                if let Err(last_snapshot) = result {
                    debug!("ZJIT: gen_function: Failed to compile insn: {insn_id} {insn}. Generating side-exit.");
                    gen_incr_counter(&mut asm, exit_counter_for_unhandled_hir_insn(&insn));
                    let reason = match insn {
                        Insn::InvokeBuiltin { .. } => SideExitReason::UnhandledHIRInvokeBuiltin,
                        _                          => SideExitReason::UnhandledHIRUnknown(insn_id),
                    };
                    gen_side_exit(&mut jit, &mut asm, function, &reason, None, &function.frame_state(last_snapshot));
                    // Don't bother generating code after a side-exit. We won't run it.
                    // TODO(max): Generate ud2 or equivalent.
                    break;
                };
                // It's fine; we generated the instruction
            }
            // Blocks should always end with control flow
            assert!(asm.current_block().insns.last().unwrap().is_terminator());
        }

        assert!(!asm.reverse_post_order().is_empty());

        // Validate CFG invariants after HIR to LIR lowering
        asm.validate_jump_positions();

        (jit, asm)
    });

    // Generate code if everything can be compiled
    let cold_start = cb.get_outlined_ptr();
    let result = asm.compile(cb);
    if let Ok((start_ptr, _)) = result {
        perf::register_current_iseq_range(cb, iseq, start_ptr);
        if let (Some(cs), Some(ce)) = (cold_start, cb.get_outlined_ptr()) {
            if cs != ce {
                perf::register_iseq_range(cb, iseq, cs, ce);
            }
        }
        if ZJITState::should_log_compiled_iseqs() {
            let iseq_name = iseq_get_location(iseq, 0);
            ZJITState::log_compile(iseq_name);
        }
    }
    result.map(|(start_ptr, gc_offsets)| {
        // Make sure jit_entry_ptrs can be used as a parallel vector to jit_entry_insns()
        jit.jit_entries.sort_by_key(|jit_entry| jit_entry.borrow().jit_entry_idx);

        let jit_entry_ptrs = jit.jit_entries.iter().map(|jit_entry|
            jit_entry.borrow().start_addr.get().expect("start_addr should have been set by pos_marker in gen_entry_point")
        ).collect();
        (IseqCodePtrs { start_ptr, jit_entry_ptrs }, gc_offsets, jit.iseq_calls)
    })
}

/// Compile an instruction
fn gen_insn(cb: &mut CodeBlock, jit: &mut JITState, asm: &mut Assembler, function: &Function, insn_id: InsnId, insn: &Insn) -> Result<(), InsnId> {
    // Convert InsnId to lir::Opnd
    macro_rules! opnd {
        ($insn_id:ident) => {
            jit.get_opnd($insn_id.clone())
        };
    }

    macro_rules! opnds {
        ($insn_ids:ident) => {
            {
                $insn_ids.iter().map(|insn_id| jit.get_opnd(*insn_id)).collect::<Vec<_>>()
            }
        };
    }

    macro_rules! no_output {
        ($call:expr) => {
            { let () = $call; return Ok(()); }
        };
    }

    if !matches!(*insn, Insn::Snapshot { .. }) {
        asm_comment!(asm, "Insn: {insn_id} {insn}");
    }

    let out_opnd = match insn {
        Insn::Comment { .. } => return Ok(()), // comment instruction, no code generation
        &Insn::Const { val: Const::Value(val) } => gen_const_value(val),
        &Insn::Const { val: Const::CPtr(val) } => gen_const_cptr(val),
        &Insn::Const { val: Const::CInt64(val) } => gen_const_long(val),
        &Insn::Const { val: Const::CUInt16(val) } => gen_const_uint16(val),
        &Insn::Const { val: Const::CUInt32(val) } => gen_const_uint32(val),
        &Insn::Const { val: Const::CUInt64(val) } => Opnd::UImm(val),
        &Insn::Const { val: Const::CAttrIndex(val) } => gen_const_attr_index_t(val),
        &Insn::Const { val: Const::CShape(val) } => {
            assert_eq!(SHAPE_ID_NUM_BITS, 32);
            gen_const_uint32(val.0)
        }
        &Insn::Const { val: Const::CBool(val) } => Opnd::UImm(val.into()),
        Insn::Const { .. } => panic!("Unexpected Const in gen_insn: {insn}"),
        Insn::NewArray { elements, state } => gen_new_array(jit, asm, function, opnds!(elements), &function.frame_state(*state)),
        Insn::NewHash { elements, state } => {
            // See hash.c rb_any_cmp / rb_any_hash
            // Both Symbol and exact String are hashed and compared without ever invoking
            // a Ruby method as long as they're compared to the same type.
            let simple_keys =
              elements.iter().step_by(2).all(|&key| function.type_of(key).is_subtype(types::Symbol) ) ||
              elements.iter().step_by(2).all(|&key| function.type_of(key).is_subtype(types::StringExact) );
            gen_new_hash(jit, asm, function, opnds!(elements), simple_keys, &function.frame_state(*state))
        }
        Insn::NewRange { low, high, flag, state } => gen_new_range(jit, asm, function, opnd!(low), opnd!(high), *flag, &function.frame_state(*state)),
        Insn::NewRangeFixnum { low, high, flag, state } => gen_new_range_fixnum(jit, asm, function, opnd!(low), opnd!(high), *flag, &function.frame_state(*state)),
        Insn::ArrayDup { val, state } => gen_array_dup(jit, asm, function, *val, opnd!(val), &function.frame_state(*state)),
        Insn::AdjustBounds { index, length } => gen_adjust_bounds(asm, opnd!(index), opnd!(length)),
        Insn::ArrayAref { array, index, .. } => gen_array_aref(asm, opnd!(array), opnd!(index)),
        Insn::ArrayArefChecked { array, index, length } => gen_array_aref_checked(jit, asm, opnd!(array), opnd!(index), opnd!(length)),
        Insn::ArrayStore { array, index, val, state } => {
            no_output!(gen_array_store(jit, asm, function, opnd!(array), opnd!(index), opnd!(val), function.type_of(*val), &function.frame_state(*state)))
        }
        Insn::ArrayPop { array, state } => gen_array_pop(asm, opnd!(array), &function.frame_state(*state)),
        Insn::ArrayShift { array, state } => gen_array_shift(asm, opnd!(array), &function.frame_state(*state)),
        Insn::ArrayLength { array } => gen_array_length(asm, opnd!(array)),
        Insn::ObjectAlloc { val, state } => gen_object_alloc(jit, asm, function, opnd!(val), &function.frame_state(*state)),
        &Insn::ObjectAllocClass { class, state } => gen_object_alloc_class(jit, asm, function, class, &function.frame_state(state)),
        Insn::StringCopy { val, chilled, state } => gen_string_copy(jit, asm, function, *val, opnd!(val), *chilled, &function.frame_state(*state)),
        Insn::StringConcat { strings, state } => gen_string_concat(jit, asm, function, opnds!(strings), &function.frame_state(*state)),
        Insn::StringCoderange { string, cached } => gen_string_coderange(jit, asm, opnd!(string), opnd!(cached)),
        &Insn::StringGetbyte { string, index } => gen_string_getbyte(asm, opnd!(string), opnd!(index)),
        Insn::StringByteslice { string, beg, len, state } => gen_string_byteslice(asm, opnd!(string), opnd!(beg), opnd!(len), &function.frame_state(*state)),
        Insn::StringSetbyteFixnum { string, index, value } => gen_string_setbyte_fixnum(asm, opnd!(string), opnd!(index), opnd!(value)),
        Insn::StringAppend { recv, other, state } => gen_string_append(jit, asm, function, opnd!(recv), opnd!(other), &function.frame_state(*state)),
        Insn::StringAppendCodepoint { recv, other, state } => gen_string_append_codepoint(jit, asm, function, opnd!(recv), opnd!(other), &function.frame_state(*state)),
        Insn::StringEqual { left, right } => gen_string_equal(jit, asm, opnd!(left), opnd!(right)),
        Insn::RegexpMatchP { regexp, string, state } => gen_regexp_match_p(jit, asm, function, opnd!(regexp), opnd!(string), &function.frame_state(*state)),
        &Insn::LoadFixnum { ptr, num_bytes, byteswap } => gen_load_fixnum(asm, opnd!(ptr), num_bytes, byteswap),
        Insn::StringIntern { val, state } => gen_intern(jit, asm, function, opnd!(val), &function.frame_state(*state)),
        Insn::ToRegexp { opt, values, state } => gen_toregexp(jit, asm, function, *opt, opnds!(values), &function.frame_state(*state)),
        Insn::Param => unreachable!("block.insns should not have Insn::Param"),
        Insn::LoadArg { .. } => return Ok(()), // compiled in the LoadArg pre-pass above
        Insn::Snapshot { .. } => return Ok(()), // we don't need to do anything for this instruction at the moment
        &Insn::Send { cd, block: None, state, reason, .. } => gen_send_without_block(jit, asm, function, cd, &function.frame_state(state), reason),
        &Insn::Send { cd, block: Some(BlockHandler::BlockIseq(blockiseq)), state, reason, .. } => gen_send(jit, asm, function, cd, blockiseq, &function.frame_state(state), reason),
        &Insn::Send { cd, block: Some(BlockHandler::BlockArg), state, reason, .. } => gen_send(jit, asm, function, cd, std::ptr::null(), &function.frame_state(state), reason),
        &Insn::Send { block: Some(BlockHandler::BlockArgProc(_) | BlockHandler::FrameBlock(_)), .. } => unreachable!("BlockArgProc and FrameBlock only appear in SendDirect"),
        &Insn::SendForward { cd, blockiseq, state, reason, .. } => gen_send_forward(jit, asm, function, cd, blockiseq, &function.frame_state(state), reason),
        Insn::SendDirect(insn) => {
            let SendDirectData { cd, cme, iseq, recv, args, jit_entry_idx, block, state, exit_state, .. } = &**insn;
            gen_send_iseq_direct(
                cb, jit, asm,
                function, *cd, *cme, *iseq, opnd!(recv), opnds!(args),
                *jit_entry_idx, &function.frame_state(*state), &function.frame_state(*exit_state), block.map(|bh| lower_block_handler(jit, bh)),
            )
        }
        Insn::PushInlineFrame { cme, iseq, recv, num_args, block, state, exit_state, captured } => {
            no_output!(gen_push_inline_frame(jit, asm, function, *cme, *iseq, opnd!(recv), *num_args, &function.frame_state(*state), &function.frame_state(*exit_state), block.map(|bh| lower_block_handler(jit, bh)), captured.map(|c| jit.get_opnd(c))))
        },
        Insn::PopInlineFrame { iseq, argc, state } => {
            no_output!(gen_pop_inline_frame(jit, asm, *iseq, *argc, &function.frame_state(*state)))
        },
        &Insn::InvokeSuper { cd, blockiseq, state, reason, .. } => gen_invokesuper(jit, asm, function, cd, blockiseq, &function.frame_state(state), reason),
        &Insn::InvokeSuperForward { cd, blockiseq, state, reason, .. } => gen_invokesuperforward(jit, asm, function, cd, blockiseq, &function.frame_state(state), reason),
        &Insn::InvokeBlock { cd, state, reason, .. } => gen_invokeblock(jit, asm, function, cd, &function.frame_state(state), reason),
        Insn::InvokeBlockIfunc { cd, block_handler, args, state, .. } => gen_invokeblock_ifunc(jit, asm, function, *cd, opnd!(block_handler), opnds!(args), &function.frame_state(*state)),
        Insn::InvokeProc { recv, args, state } => gen_invokeproc(jit, asm, function, opnd!(recv), opnds!(args), &function.frame_state(*state)),
        Insn::InvokeBuiltin { bf, leaf, args, state, .. } => gen_invokebuiltin(jit, asm, function, &function.frame_state(*state), unsafe { &**bf }, *leaf, opnds!(args)),
        Insn::InvokeBlockIseqDirect { iseq, captured, args, state } => gen_invoke_block_iseq_direct(cb, jit, asm, function, *iseq, opnd!(captured), opnds!(args), &function.frame_state(*state)),
        &Insn::EntryPoint { jit_entry_idx } => no_output!(gen_entry_point(jit, asm, jit_entry_idx)),
        &Insn::ResumeEntryPoint { insn_idx, stack_size } => no_output!(gen_resume_entry_point(jit, asm, insn_idx, stack_size)),
        Insn::Return { val } => no_output!(gen_return(asm, opnd!(val))),
        Insn::FixnumAdd { left, right, state } => gen_fixnum_add(jit, asm, function, opnd!(left), opnd!(right), &function.frame_state(*state)),
        Insn::FixnumSub { left, right, state } => gen_fixnum_sub(jit, asm, function, opnd!(left), opnd!(right), &function.frame_state(*state)),
        Insn::FixnumMult { left, right, state } => gen_fixnum_mult(jit, asm, function, opnd!(left), opnd!(right), &function.frame_state(*state)),
        Insn::FixnumDiv { left, right, state } => gen_fixnum_div(jit, asm, function, opnd!(left), opnd!(right), &function.frame_state(*state)),
        &Insn::FloatAdd { recv, other, state } if is_flonum_pair(function, recv, other) => gen_flonum_op(jit, asm, function, insn_id, FloatOpKind::Add, recv, other, &function.frame_state(state)),
        &Insn::FloatSub { recv, other, state } if is_flonum_pair(function, recv, other) => gen_flonum_op(jit, asm, function, insn_id, FloatOpKind::Sub, recv, other, &function.frame_state(state)),
        &Insn::FloatMul { recv, other, state } if is_flonum_pair(function, recv, other) => gen_flonum_op(jit, asm, function, insn_id, FloatOpKind::Mul, recv, other, &function.frame_state(state)),
        &Insn::FloatDiv { recv, other, state } if is_flonum_pair(function, recv, other) => gen_flonum_op(jit, asm, function, insn_id, FloatOpKind::Div, recv, other, &function.frame_state(state)),
        Insn::FloatAdd { recv, other, state } => gen_float_add(asm, opnd!(recv), opnd!(other), &function.frame_state(*state)),
        Insn::FloatSub { recv, other, state } => gen_float_sub(asm, opnd!(recv), opnd!(other), &function.frame_state(*state)),
        Insn::FloatMul { recv, other, state } => gen_float_mul(asm, opnd!(recv), opnd!(other), &function.frame_state(*state)),
        Insn::FloatDiv { recv, other, state } => gen_float_div(asm, opnd!(recv), opnd!(other), &function.frame_state(*state)),
        Insn::FloatToInt { recv, state } => gen_float_to_int(asm, opnd!(recv), &function.frame_state(*state)),
        &Insn::FloatSqrt { val, state } => gen_float_sqrt(jit, asm, function, insn_id, val, &function.frame_state(state)),
        Insn::FixnumEq { left, right } => gen_fixnum_eq(asm, opnd!(left), opnd!(right)),
        Insn::FixnumLt { left, right } => gen_fixnum_lt(asm, opnd!(left), opnd!(right)),
        Insn::FixnumLe { left, right } => gen_fixnum_le(asm, opnd!(left), opnd!(right)),
        Insn::FixnumGt { left, right } => gen_fixnum_gt(asm, opnd!(left), opnd!(right)),
        Insn::FixnumGe { left, right } => gen_fixnum_ge(asm, opnd!(left), opnd!(right)),
        Insn::FixnumAnd { left, right } => gen_fixnum_and(asm, opnd!(left), opnd!(right)),
        Insn::FixnumOr { left, right } => gen_fixnum_or(asm, opnd!(left), opnd!(right)),
        Insn::FixnumXor { left, right } => gen_fixnum_xor(asm, opnd!(left), opnd!(right)),
        Insn::IntAdd { left, right } => asm.add(opnd!(left), opnd!(right)),
        Insn::IntLt { left, right } => {
            asm.cmp(opnd!(left), opnd!(right));
            asm.csel_l(1.into(), 0.into())
        }
        Insn::IntAnd { left, right } => asm.and(opnd!(left), opnd!(right)),
        Insn::IntOr { left, right } => gen_int_or(asm, opnd!(left), opnd!(right)),
        &Insn::FixnumLShift { left, right, state } => {
            // We only create FixnumLShift when we know the shift amount statically and it's in [0,
            // 63].
            let shift_amount = function.type_of(right).fixnum_value().unwrap() as u64;
            gen_fixnum_lshift(jit, asm, function, opnd!(left), shift_amount, &function.frame_state(state))
        }
        &Insn::FixnumRShift { left, right } => {
            // We only create FixnumRShift when we know the shift amount statically and it's in [0,
            // 63].
            let shift_amount = function.type_of(right).fixnum_value().unwrap() as u64;
            gen_fixnum_rshift(asm, opnd!(left), shift_amount)
        }
        &Insn::FixnumMod { left, right, state } => gen_fixnum_mod(jit, asm, function, opnd!(left), opnd!(right), &function.frame_state(state)),
        &Insn::FixnumAref { recv, index } => gen_fixnum_aref(asm, opnd!(recv), opnd!(index)),
        &Insn::IsMethodCfunc { val, cd, cfunc, state } => gen_is_method_cfunc(asm, opnd!(val), cd, cfunc, &function.frame_state(state)),
        &Insn::IsBitEqual { left, right } => gen_is_bit_equal(asm, opnd!(left), opnd!(right)),
        &Insn::IsBitNotEqual { left, right } => gen_is_bit_not_equal(asm, opnd!(left), opnd!(right)),
        &Insn::BoxBool { val } => gen_box_bool(asm, opnd!(val)),
        &Insn::BoxFixnum { val, state } => gen_box_fixnum(jit, asm, function, opnd!(val), &function.frame_state(state)),
        &Insn::UnboxFixnum { val } => gen_unbox_fixnum(asm, opnd!(val)),
        Insn::Test { val } => gen_test(asm, opnd!(val)),
        Insn::BoolNegate { val } => gen_bool_negate(asm, opnd!(val), function.type_of(*val)),
        Insn::RefineType { val, .. } => opnd!(val),
        &Insn::GuardType { val, guard_type, state, recompile } => {
            let val_type = function.type_of(val);
            gen_guard_type(jit, asm, function, opnd!(val), val_type, guard_type, recompile, &function.frame_state(state))
        }
        &Insn::GuardBitEquals { val, expected, ref reason, state, recompile } => gen_guard_bit_equals(jit, asm, function, opnd!(val), expected, **reason, recompile, &function.frame_state(state)),
        &Insn::GuardAnyBitSet { val, mask, ref reason, state, recompile, .. } => gen_guard_any_bit_set(jit, asm, function, opnd!(val), mask, **reason, recompile, &function.frame_state(state)),
        &Insn::GuardNoBitsSet { val, mask, ref reason, state, .. } => gen_guard_no_bits_set(jit, asm, function, opnd!(val), mask, **reason, &function.frame_state(state)),
        &Insn::GuardNotNull { val, ref reason, state } => gen_guard_not_null(jit, asm, function, opnd!(val), **reason, &function.frame_state(state)),
        &Insn::GuardLess { left, right, ref reason, state } => gen_guard_less(jit, asm, function, opnd!(left), opnd!(right), **reason, &function.frame_state(state)),
        &Insn::GuardGreaterEq { left, right, state, .. } => gen_guard_greater_eq(jit, asm, function, opnd!(left), opnd!(right), &function.frame_state(state)),
        Insn::PatchPoint { invariant, state } => no_output!(gen_patch_point(jit, asm, function, invariant, &function.frame_state(*state))),
        Insn::CCall { cfunc, recv, args, name, owner, return_type: _, elidable: _ } => gen_ccall(asm, *cfunc, *name, *owner, opnd!(recv), opnds!(args)),
        Insn::CCallWithFrame(insn) => {
            let CCallWithFrameData { cfunc, recv, name, args, cme, state, block, .. } = &**insn;
            gen_ccall_with_frame(jit, asm, function, *cfunc, *name, opnd!(recv), opnds!(args), *cme, *block, &function.frame_state(*state))
        }
        Insn::CCallVariadic(insn) => {
            let CCallVariadicData { cfunc, recv, name, args, cme, state, block, .. } = &**insn;
            let recv_type = function.type_of(*recv);
            let first_arg_type = args.first().map(|a| function.type_of(*a));
            gen_ccall_variadic(jit, asm, function, *cfunc, *name, opnd!(recv), recv_type, opnds!(args), first_arg_type, *cme, *block, &function.frame_state(*state))
        }
        Insn::GetIvar { self_val, id, ic, state } => gen_getivar(jit, asm, function, *self_val, opnd!(self_val), *id, *ic, &function.frame_state(*state)),
        Insn::SetGlobal { id, val, state } => no_output!(gen_setglobal(jit, asm, function, *id, opnd!(val), &function.frame_state(*state))),
        Insn::GetGlobal { id, state } => gen_getglobal(jit, asm, function, *id, &function.frame_state(*state)),
        &Insn::IsBlockParamModified { flags } => gen_is_block_param_modified(asm, opnd!(flags)),
        &Insn::GetBlockParam { ep_offset, level, state } => gen_getblockparam(jit, asm, function, ep_offset, level, &function.frame_state(state), false),
        &Insn::SymToProc { ep_offset, level, state } => gen_getblockparam(jit, asm, function, ep_offset, level, &function.frame_state(state), true),
        &Insn::SetLocal { val, ep_offset, level, .. } => no_output!(gen_setlocal(jit, asm, opnd!(val), function.type_of(val), ep_offset, level)),
        Insn::GetConstant { klass, id, allow_nil, state } => gen_getconstant(jit, asm, function, opnd!(klass), *id, opnd!(allow_nil), &function.frame_state(*state)),
        Insn::GetConstantPath { ic, state } => gen_get_constant_path(jit, asm, function, *ic, &function.frame_state(*state)),
        Insn::GetClassVar { id, ic, state } => gen_getclassvar(jit, asm, function, *id, *ic, &function.frame_state(*state)),
        Insn::SetClassVar { id, val, ic, state } => no_output!(gen_setclassvar(jit, asm, function, *id, opnd!(val), *ic, &function.frame_state(*state))),
        Insn::SetIvar { self_val, id, ic, val, state } => no_output!(gen_setivar(jit, asm, function, opnd!(self_val), *id, *ic, opnd!(val), &function.frame_state(*state))),
        Insn::FixnumBitCheck { val, index } => gen_fixnum_bit_check(asm, opnd!(val), *index),
        Insn::SideExit { state, reason, recompile } => no_output!(gen_side_exit(jit, asm, function, reason, *recompile, &function.frame_state(*state))),
        Insn::PutSpecialObject { value_type, state } => gen_putspecialobject(jit, asm, function, *value_type, &function.frame_state(*state)),
        Insn::AnyToString { val, state } => gen_anytostring(asm, opnd!(val), &function.frame_state(*state)),
        Insn::FixnumToString { val, state } => gen_fixnum_to_string(asm, opnd!(val), &function.frame_state(*state)),
        Insn::Defined { op_type, obj, pushval, v, lep_level, state } => gen_defined(jit, asm, function, *op_type, *obj, *pushval, opnd!(v), *lep_level, &function.frame_state(*state)),
        Insn::CheckMatch { target, pattern, flag, state } => gen_checkmatch(jit, asm, function, opnd!(target), opnd!(pattern), *flag, &function.frame_state(*state)),
        Insn::GetSpecialSymbol { symbol_type, state } => gen_getspecial_symbol(asm, *symbol_type, &function.frame_state(*state)),
        Insn::GetSpecialNumber { nth, state } => gen_getspecial_number(asm, *nth, &function.frame_state(*state)),
        &Insn::IncrCounter(counter) => no_output!(gen_incr_counter(asm, counter)),
        Insn::IncrCounterPtr { counter_ptr } => no_output!(gen_incr_counter_ptr(asm, *counter_ptr)),
        &Insn::CheckInterrupts { state } => no_output!(gen_check_interrupts(jit, asm, function, &function.frame_state(state))),
        Insn::BreakPoint => no_output!(asm.breakpoint()),
        Insn::Unreachable => no_output!(asm.abort()),
        &Insn::HashDup { val, state } => { gen_hash_dup(jit, asm, function, val, opnd!(val), &function.frame_state(state)) },
        &Insn::HashCopy { val, state } => { gen_hash_copy(asm, opnd!(val), &function.frame_state(state)) },
        &Insn::HashAref { hash, key, state } => { gen_hash_aref(jit, asm, function, opnd!(hash), opnd!(key), function.type_of(key), &function.frame_state(state)) },
        &Insn::HashAset { hash, key, val, state } => { no_output!(gen_hash_aset(jit, asm, function, opnd!(hash), opnd!(key), opnd!(val), function.type_of(key), function.type_of(val), &function.frame_state(state))) },
        &Insn::HashHasKey { hash, key, state } => { gen_hash_has_key(jit, asm, function, opnd!(hash), opnd!(key), function.type_of(key), &function.frame_state(state)) },
        &Insn::HashFetch { hash, key, default, state } => { gen_hash_fetch(jit, asm, function, opnd!(hash), opnd!(key), default.map(|d| opnd!(d)), function.type_of(key), &function.frame_state(state)) },
        &Insn::FiberStorageAref { storage, key, state } => { gen_fiber_storage_aref(jit, asm, function, opnd!(storage), opnd!(key), function.type_of(key), &function.frame_state(state)) },
        &Insn::ClockGettimeMonotonic { unit_kind, state } => { gen_clock_gettime_monotonic(asm, unit_kind, &function.frame_state(state)) },
        &Insn::ArrayPush { array, val, state } => { no_output!(gen_array_push(jit, asm, opnd!(array), opnd!(val), function.type_of(val), &function.frame_state(state))) },
        &Insn::ToNewArray { val, state } => { gen_to_new_array(jit, asm, function, opnd!(val), &function.frame_state(state)) },
        &Insn::ToArray { val, state } => { gen_to_array(jit, asm, function, opnd!(val), &function.frame_state(state)) },
        &Insn::DefinedIvar { self_val, id, pushval, .. } => { gen_defined_ivar(asm, opnd!(self_val), id, pushval) },
        &Insn::ArrayExtend { left, right, state } => { no_output!(gen_array_extend(jit, asm, function, opnd!(left), opnd!(right), &function.frame_state(state))) },
        Insn::LoadPC => gen_load_pc(asm),
        Insn::LoadEC => gen_load_ec(),
        Insn::LoadSP => gen_load_sp(),
        &Insn::GetEP { level } => gen_get_ep(asm, level),
        Insn::LoadSelf => gen_load_self(asm),
        &Insn::LoadField { recv, id, offset, return_type: _, num_bits } => gen_load_field(asm, opnd!(recv), id, offset, num_bits),
        &Insn::StoreField { recv, id, offset, val, num_bits } => no_output!(gen_store_field(asm, opnd!(recv), id, offset, opnd!(val), num_bits)),
        &Insn::WriteBarrier { recv, val } => no_output!(gen_write_barrier(jit, asm, opnd!(recv), opnd!(val), function.type_of(val))),
        &Insn::IsBlockGiven { block_handler } => gen_is_block_given(asm, opnd!(block_handler)),
        Insn::ArrayInclude { elements, target, state } => gen_array_include(jit, asm, function, opnds!(elements), opnd!(target), &function.frame_state(*state)),
        Insn::ArrayPackBuffer { elements, fmt, buffer, state } => gen_array_pack_buffer(jit, asm, function, opnds!(elements), opnd!(fmt), (*buffer).map(|buffer| opnd!(buffer)), &function.frame_state(*state)),
        &Insn::DupArrayInclude { ary, target, state } => gen_dup_array_include(jit, asm, function, ary, opnd!(target), &function.frame_state(state)),
        Insn::ArrayHash { elements, state } => gen_opt_newarray_hash(jit, asm, function, opnds!(elements), &function.frame_state(*state)),
        &Insn::IsA { val, class } => gen_is_a(jit, asm, opnd!(val), opnd!(class)),
        // The inline handler only emits IsInstanceOf for a constant class.
        &Insn::IsInstanceOf { val, class } => gen_is_instance_of(jit, asm, opnd!(val), function.type_of(class).ruby_object().expect("IsInstanceOf with a non-constant class")),
        &Insn::ArrayMax { ref elements, state } => gen_array_max(jit, asm, function, opnds!(elements), &function.frame_state(state)),
        &Insn::ArrayMin { ref elements, state } => gen_array_min(jit, asm, function, opnds!(elements), &function.frame_state(state)),
        &Insn::Throw { throw_state, val, state } => no_output!(gen_throw(jit, asm, function, throw_state, opnd!(val), &function.frame_state(state))),
        &Insn::CondBranch { .. } | &Insn::CondBranchHasType { .. } | &Insn::CondBranchTest { .. } | &Insn::CondBranchFixnumCmp { .. }
        | &Insn::Jump { .. } | Insn::Entries { .. } => unreachable!(),
    };

    assert!(insn.has_output(), "Cannot write LIR output of HIR instruction with no output: {insn}");

    // If the instruction has an output, remember it in jit.opnds
    jit.opnds[insn_id] = Some(out_opnd);

    Ok(())
}

// Get EP at `level` from CFP
fn gen_get_ep(asm: &mut Assembler, level: u32) -> Opnd {
    // Load environment pointer EP from CFP into a register
    let ep_opnd = Opnd::mem(64, CFP, RUBY_OFFSET_CFP_EP);
    let mut ep_opnd = asm.load(ep_opnd);

    for _ in 0..level {
        // Get the previous EP from the current EP
        // See GET_PREV_EP(ep) macro
        // VALUE *prev_ep = ((VALUE *)((ep)[VM_ENV_DATA_INDEX_SPECVAL] & ~0x03))
        const UNTAGGING_MASK: Opnd = Opnd::Imm(!0x03);
        let offset = SIZEOF_VALUE_I32 * VM_ENV_DATA_INDEX_SPECVAL;
        ep_opnd = asm.load(Opnd::mem(64, ep_opnd, offset));
        ep_opnd = asm.and(ep_opnd, UNTAGGING_MASK);
    }

    ep_opnd
}

fn gen_defined(jit: &JITState, asm: &mut Assembler, function: &Function, op_type: defined_type, obj: VALUE, pushval: VALUE, tested_value: Opnd, lep_level: u32, state: &FrameState) -> Opnd {
    match op_type as defined_type {
        DEFINED_YIELD => {
            // `lep_level` was precomputed at HIR construction so we can materialize the local EP
            // inline without walking the parent iseq chain here.
            let lep = gen_get_ep(asm, lep_level);
            let block_handler = asm.load(Opnd::mem(64, lep, SIZEOF_VALUE_I32 * VM_ENV_DATA_INDEX_SPECVAL));
            let pushval = asm.load(pushval.into());
            asm.cmp(block_handler, VM_BLOCK_HANDLER_NONE.into());
            asm.csel_e(Qnil.into(), pushval)
        }
        _ => {
            // Save the PC and SP because the callee may allocate or call #respond_to?
            gen_prepare_non_leaf_call(jit, asm, function, state);

            // TODO: Inline the cases for each op_type
            // Call vm_defined(ec, reg_cfp, op_type, obj, v)
            let def_result = asm_ccall!(asm, rb_vm_defined, EC, CFP, op_type.into(), obj.into(), tested_value);

            asm.cmp(def_result.with_num_bits(8), 0.into());
            asm.csel_ne(pushval.into(), Qnil.into())
        }
    }
}

/// Similar to gen_defined for DEFINED_YIELD
fn gen_is_block_given(asm: &mut Assembler, block_handler: Opnd) -> Opnd {
    asm.cmp(block_handler, VM_BLOCK_HANDLER_NONE.into());
    asm.csel_e(Qfalse.into(), Qtrue.into())
}

fn gen_unbox_fixnum(asm: &mut Assembler, val: Opnd) -> Opnd {
    asm.rshift(val, Opnd::UImm(1))
}

/// Set a local variable from a higher scope or the heap. `local_ep_offset` is in number of VALUEs.
/// We generate this instruction with level=0 only when the local variable is on the heap, so we
/// can't optimize the level=0 case using the SP register.
fn gen_setlocal(jit: &mut JITState, asm: &mut Assembler, val: Opnd, val_type: Type, local_ep_offset: u32, level: u32) {
    let local_ep_offset = c_int::try_from(local_ep_offset).unwrap_or_else(|_| panic!("Could not convert local_ep_offset {local_ep_offset} to i32"));
    if level > 0 {
        gen_incr_counter(asm, Counter::vm_write_to_parent_iseq_local_count);
    }
    let ep = gen_get_ep(asm, level);

    // When we've proved that we're writing an immediate,
    // we can skip the write barrier.
    let offset = -(SIZEOF_VALUE_I32 * local_ep_offset);
    if val_type.is_immediate() {
        asm.mov(Opnd::mem(64, ep, offset), val);
    } else {
        // Fast path: stack-allocated environments don't have VM_ENV_FLAG_WB_REQUIRED set,
        // so write directly to ep[-local_ep_offset] without calling rb_vm_env_write.
        let hir_block_id = asm.current_block().hir_block_id;
        let rpo_idx = asm.current_block().rpo_index;
        let slow_block = asm.new_block(hir_block_id, false, rpo_idx);
        let done_block = asm.new_block(hir_block_id, false, rpo_idx);
        let edge = |target| Target::Block(Box::new(lir::BranchEdge { target, args: vec![] }));

        let env_flags = asm.load(Opnd::mem(VALUE_BITS, ep, SIZEOF_VALUE_I32 * (VM_ENV_DATA_INDEX_FLAGS as i32)));
        asm.test(env_flags, Opnd::UImm(u64::from(VM_ENV_FLAG_WB_REQUIRED)));
        asm.jnz(jit, edge(slow_block));
        asm.mov(Opnd::mem(64, ep, offset), val);
        asm.jmp(edge(done_block));

        asm.set_current_block(slow_block);
        let label = jit.get_label(asm, slow_block, hir_block_id);
        asm.write_label(label);
        let local_index = -local_ep_offset;
        asm_ccall!(asm, rb_vm_env_write, ep, local_index.into(), val);
        asm.jmp(edge(done_block));

        asm.set_current_block(done_block);
        let label = jit.get_label(asm, done_block, hir_block_id);
        asm.write_label(label);
    }
}

/// Returns 1 (as CBool) when VM_FRAME_FLAG_MODIFIED_BLOCK_PARAM is set; returns 0 otherwise.
fn gen_is_block_param_modified(asm: &mut Assembler, flags: Opnd) -> Opnd {
    asm.test(flags, VM_FRAME_FLAG_MODIFIED_BLOCK_PARAM.into());
    asm.csel_nz(Opnd::Imm(1), Opnd::Imm(0))
}

/// Get the block parameter as a Proc, write it to the environment,
/// and mark the flag as modified.
fn gen_getblockparam(jit: &mut JITState, asm: &mut Assembler, function: &Function, ep_offset: u32, level: u32, state: &FrameState, known_symbol: bool) -> Opnd {
    unsafe extern "C" {
        fn rb_sym_to_proc(sym: VALUE) -> VALUE;
    }

    // This is leaf, but we must put a description
    // of locals here to handle environment escape.
    gen_prepare_non_leaf_call(jit, asm, function, state);
    // Bail out if write barrier is required.
    let ep = gen_get_ep(asm, level);
    let flags = Opnd::mem(VALUE_BITS, ep, SIZEOF_VALUE_I32 * (VM_ENV_DATA_INDEX_FLAGS as i32));
    asm.test(flags, VM_ENV_FLAG_WB_REQUIRED.into());
    asm.jnz(jit, side_exit(jit, function, state, SideExitReason::BlockParamWbRequired));

    // Convert block handler to Proc. When the caller proved the block handler is a symbol,
    // VM_BH_TO_SYMBOL() is an identity cast, so call rb_sym_to_proc() on it directly.
    let block_handler = asm.load(Opnd::mem(VALUE_BITS, ep, SIZEOF_VALUE_I32 * VM_ENV_DATA_INDEX_SPECVAL));
    let proc = if known_symbol {
        asm_ccall!(asm, rb_sym_to_proc, block_handler)
    } else {
        asm_ccall!(asm, rb_vm_bh_to_procval, EC, block_handler)
    };

    let local_ep_offset = c_int::try_from(ep_offset).unwrap_or_else(|_| {
        panic!("Could not convert local_ep_offset {ep_offset} to i32")
    });
    let offset = -(SIZEOF_VALUE_I32 * local_ep_offset);
    asm.mov(Opnd::mem(VALUE_BITS, ep, offset), proc);

    let flags = Opnd::mem(VALUE_BITS, ep, SIZEOF_VALUE_I32 * (VM_ENV_DATA_INDEX_FLAGS as i32));
    let flags_val = asm.load(flags);
    let modified = asm.or(flags_val, VM_FRAME_FLAG_MODIFIED_BLOCK_PARAM.into());
    asm.store(flags, modified);

    asm.load(Opnd::mem(VALUE_BITS, ep, offset))
}

fn gen_guard_less(jit: &mut JITState, asm: &mut Assembler, function: &Function, left: Opnd, right: Opnd, reason: SideExitReason, state: &FrameState) -> Opnd {
    asm.cmp(left, right);
    asm.jge(jit, side_exit(jit, function, state, reason));
    left
}

fn gen_guard_greater_eq(jit: &mut JITState, asm: &mut Assembler, function: &Function, left: Opnd, right: Opnd, state: &FrameState) -> Opnd {
    asm.cmp(left, right);
    asm.jl(jit, side_exit(jit, function, state, SideExitReason::GuardGreaterEq));
    left
}

fn gen_get_constant_path(jit: &JITState, asm: &mut Assembler, function: &Function, ic: *const iseq_inline_constant_cache, state: &FrameState) -> Opnd {
    unsafe extern "C" {
        fn rb_vm_opt_getconstant_path(ec: EcPtr, cfp: CfpPtr, ic: *const iseq_inline_constant_cache) -> VALUE;
    }

    // Anything could be called on const_missing
    gen_prepare_non_leaf_call(jit, asm, function, state);

    asm_ccall!(asm, rb_vm_opt_getconstant_path, EC, CFP, Opnd::const_ptr(ic))
}

fn gen_getconstant(jit: &mut JITState, asm: &mut Assembler, function: &Function, klass: Opnd, id: ID, allow_nil: Opnd, state: &FrameState) -> Opnd {
    unsafe extern "C" {
        fn rb_vm_get_ev_const(ec: EcPtr, klass: VALUE, id: ID, allow_nil: VALUE) -> VALUE;
    }

    // Constant lookup can raise and run arbitrary Ruby code via const_missing.
    gen_prepare_non_leaf_call(jit, asm, function, state);

    asm_ccall!(asm, rb_vm_get_ev_const, EC, klass, id.0.into(), allow_nil)
}

fn gen_fixnum_bit_check(asm: &mut Assembler, val: Opnd, index: u8) -> Opnd {
    let bit_test: u64 = 0x01 << (index + 1);
    asm.test(val, bit_test.into());
    asm.csel_z(Qtrue.into(), Qfalse.into())
}

fn gen_invokebuiltin(jit: &JITState, asm: &mut Assembler, function: &Function, state: &FrameState, bf: &rb_builtin_function, leaf: bool, args: Vec<Opnd>) -> lir::Opnd {
    if leaf {
        gen_prepare_leaf_call_with_gc(asm, state);
    } else {
        // Anything can happen inside builtin functions
        gen_prepare_non_leaf_call(jit, asm, function, state);
    }

    let mut cargs = vec![EC];
    cargs.extend(args);

    asm.count_call_to_with(|| unsafe { std::ffi::CStr::from_ptr(bf.name) }.to_str().unwrap().to_owned());
    asm.ccall(bf.func_ptr as *const u8, cargs)
}

/// Record a patch point that should be invalidated on a given invariant
fn gen_patch_point(jit: &mut JITState, asm: &mut Assembler, function: &Function, invariant: &Invariant, state: &FrameState) {
    let invariant = *invariant;
    let exit = build_side_exit(jit, function, state);

    // Let compile_exits compile a side exit. Let scratch_split lower it with split_patch_point.
    asm.patch_point(Target::SideExit(Box::new(SideExitTarget { exit, reason: PatchPoint(invariant) })), invariant, jit.version);
}

/// This is used by scratch_split to lower PatchPoint into PatchPointPad and PosMarker.
/// It's called at scratch_split so that we can use the Label after side-exit deduplication in compile_exits.
pub fn split_patch_point(asm: &mut Assembler, target: &Target, invariant: Invariant, version: IseqVersionRef) {
    let Target::Label(exit_label) = *target else {
        unreachable!("PatchPoint's target should have been lowered to Target::Label by compile_exits: {target:?}");
    };

    // Fill nop instructions if the last patch point is too close and can't share its address.
    asm.patch_point_pad(exit_label);

    // Remember the current address as a patch point
    asm.pos_marker(move |code_ptr, cb| {
        let side_exit_ptr = cb.resolve_label(exit_label);
        match invariant {
            Invariant::BOPRedefined { klass, bop } => {
                track_bop_assumption(klass, bop, code_ptr, side_exit_ptr, version);
            }
            Invariant::MethodRedefined { klass: _, method: _, cme } => {
                track_cme_assumption(cme, code_ptr, side_exit_ptr, version);
            }
            Invariant::StableConstantNames { const_path, cref } => {
                track_stable_constant_names_assumption(const_path, cref, code_ptr, side_exit_ptr, version);
            }
            Invariant::NoTracePoint => {
                track_no_trace_point_assumption(code_ptr, side_exit_ptr, version);
            }
            Invariant::NoNewObjHook => {
                track_no_newobj_hook_assumption(code_ptr, side_exit_ptr, version);
            }
            Invariant::NoEPEscape(iseq) => {
                track_no_ep_escape_assumption(iseq, code_ptr, side_exit_ptr, version);
            }
            Invariant::SingleRactorMode => {
                track_single_ractor_assumption(code_ptr, side_exit_ptr, version);
            }
            Invariant::NoSingletonClass { klass } => {
                track_no_singleton_class_assumption(klass, code_ptr, side_exit_ptr, version);
            }
            Invariant::RootBoxOnly => {
                track_root_box_assumption(code_ptr, side_exit_ptr, version);
            }
        }
    });
}

/// Generate code for a C function call that pushes a frame
fn gen_ccall_with_frame(
    jit: &mut JITState,
    asm: &mut Assembler,
    function: &Function,
    cfunc: *const u8,
    name: ID,
    recv: Opnd,
    args: Vec<Opnd>,
    cme: *const rb_callable_method_entry_t,
    block: Option<BlockHandler>,
    state: &FrameState,
) -> lir::Opnd {
    let owner = unsafe { (*cme).owner };
    let is_fast_freeze = args.is_empty()
        && block.is_none()
        && unsafe { get_def_original_id((*cme).def) } == ID!(freeze)
        && (owner == unsafe { rb_mKernel }
            || owner == unsafe { rb_cString }
            || owner == unsafe { rb_cArray }
            || owner == unsafe { rb_cHash });

    if is_fast_freeze {
        let hir_block_id = asm.current_block().hir_block_id;
        let rpo_idx = asm.current_block().rpo_index;
        let slow_block = asm.new_block(hir_block_id, false, rpo_idx);
        let done_block = asm.new_block(hir_block_id, false, rpo_idx);
        let done_edge = |val| Target::Block(Box::new(lir::BranchEdge { target: done_block, args: vec![val] }));

        asm_comment!(asm, "freeze already-frozen fast path");
        let recv_val = asm.load_mem(recv);
        asm.test(recv_val, Opnd::UImm(RUBY_IMMEDIATE_MASK as u64));
        asm.jnz(jit, done_edge(recv_val));
        asm.cmp(recv_val, Qfalse.into());
        asm.je(jit, done_edge(recv_val));
        let flags = asm.load(Opnd::mem(VALUE_BITS, recv_val, RUBY_OFFSET_RBASIC_FLAGS));
        asm.test(flags, Opnd::UImm(u64::try_from(RUBY_FL_FREEZE).unwrap()));
        asm.jnz(jit, done_edge(recv_val));
        asm.jmp(Target::Block(Box::new(lir::BranchEdge { target: slow_block, args: vec![] })));

        asm.set_current_block(slow_block);
        let label = jit.get_label(asm, slow_block, hir_block_id);
        asm.write_label(label);
        let slow_result = gen_ccall_with_frame_body(jit, asm, function, cfunc, name, recv_val, args, cme, block, state);
        asm.jmp(done_edge(slow_result));

        asm.set_current_block(done_block);
        let label = jit.get_label(asm, done_block, hir_block_id);
        asm.write_label(label);
        let result = asm.new_block_param(VALUE_BITS);
        asm.current_block().add_parameter(result);
        return result;
    }

    gen_ccall_with_frame_body(jit, asm, function, cfunc, name, recv, args, cme, block, state)
}

fn gen_ccall_with_frame_body(
    jit: &mut JITState,
    asm: &mut Assembler,
    function: &Function,
    cfunc: *const u8,
    name: ID,
    recv: Opnd,
    args: Vec<Opnd>,
    cme: *const rb_callable_method_entry_t,
    block: Option<BlockHandler>,
    state: &FrameState,
) -> lir::Opnd {
    gen_incr_counter(asm, Counter::non_variadic_cfunc_optimized_send_count);
    gen_stack_overflow_check(jit, asm, function, state, state);

    let args_with_recv_len = args.len() + 1;
    let caller_stack_size = state.stack().len() - args_with_recv_len;

    // Can't use gen_prepare_non_leaf_call() because we need to adjust the SP
    // to account for the receiver and arguments (and block arguments if any)
    let mut stack_map = vec![StackMapEntry::BasePtr {
        slot_index: jit.base_ptr_slot_index(state.depth),
        stack_size: caller_stack_size.try_into().expect("stack size overflow"),
    }];
    stack_map.extend(build_stack_map(jit, function, &state.with_stack_size(caller_stack_size)));
    let jit_frame = gen_write_jit_frame(asm, state);
    gen_save_sp(asm, caller_stack_size);
    asm.stack_map(stack_map, jit_frame, state.depth);

    let block_handler_specval = if let Some(BlockHandler::BlockIseq(block_iseq)) = block {
        // Change cfp->block_code in the current frame. See vm_caller_setup_arg_block().
        // VM_CFP_TO_CAPTURED_BLOCK then turns &cfp->self into a block handler.
        // rb_captured_block->code.iseq aliases with cfp->block_code.
        asm.store(Opnd::mem(64, CFP, RUBY_OFFSET_CFP_BLOCK_CODE), VALUE::from(block_iseq).into());
        let cfp_self_addr = asm.lea(Opnd::mem(64, CFP, RUBY_OFFSET_CFP_SELF));
        asm.or(cfp_self_addr, Opnd::Imm(1))
    } else {
        VM_BLOCK_HANDLER_NONE.into()
    };

    gen_push_frame(asm, args_with_recv_len, state, ControlFrame {
        recv,
        iseq: None,
        cme,
        frame_type: VM_FRAME_MAGIC_CFUNC | VM_FRAME_FLAG_CFRAME | VM_ENV_FLAG_LOCAL,
        specval: block_handler_specval,
        write_block_code: false,
        forwarded_argc: None, // cfunc doesn't support forwarded arguments
    });

    // Publish the pushed C frame to ec->cfp without modifying caller SP or CFP registers.
    asm_comment!(asm, "switch to new CFP");
    let new_cfp = asm.lea(Opnd::mem(64, CFP, -i32::try_from(RUBY_SIZEOF_CONTROL_FRAME).unwrap()));
    asm.store(Opnd::mem(64, EC, RUBY_OFFSET_EC_CFP), new_cfp);

    let mut cfunc_args = vec![recv];
    cfunc_args.extend(args);
    asm.count_call_to_with(|| qualified_method_name(unsafe { (*cme).owner }, name));
    let result = asm.ccall(cfunc, cfunc_args);

    asm_comment!(asm, "pop C frame");
    asm.store(Opnd::mem(64, EC, RUBY_OFFSET_EC_CFP), CFP);

    result
}

/// Lowering for [`Insn::CCall`]. This is a low-level raw call that doesn't know
/// anything about the callee, so handling for e.g. GC safety is dealt with elsewhere.
fn gen_ccall(asm: &mut Assembler, cfunc: *const u8, name: ID, owner: VALUE, recv: Opnd, args: Vec<Opnd>) -> lir::Opnd {
    let mut cfunc_args = vec![recv];
    cfunc_args.extend(args);
    asm.count_call_to_with(|| if owner == Qnil { name.contents_lossy().to_string() } else { qualified_method_name(owner, name) });
    asm.ccall(cfunc, cfunc_args)
}

// Change cfp->block_code in the current frame. See vm_caller_setup_arg_block().
// VM_CFP_TO_CAPTURED_BLOCK then turns &cfp->self into a block handler.
// rb_captured_block->code.iseq aliases with cfp->block_code.
fn gen_block_handler_specval(asm: &mut Assembler, blockiseq: IseqPtr) -> lir::Opnd {
    asm.store(Opnd::mem(VALUE_BITS, CFP, RUBY_OFFSET_CFP_BLOCK_CODE), VALUE::from(blockiseq).into());
    let cfp_self_addr = asm.lea(Opnd::mem(VALUE_BITS, CFP, RUBY_OFFSET_CFP_SELF));
    asm.or(cfp_self_addr, Opnd::Imm(1))
}

fn lower_block_handler(jit: &JITState, bh: BlockHandler) -> lir::BlockHandler {
    match bh {
        BlockHandler::BlockIseq(blockiseq) => lir::BlockHandler::Iseq(blockiseq),
        BlockHandler::BlockArgProc(proc_id) => lir::BlockHandler::Proc(jit.get_opnd(proc_id)),
        // A raw block handler is a valid specval as is, like a Proc
        BlockHandler::FrameBlock(block_handler) => lir::BlockHandler::Proc(jit.get_opnd(block_handler)),
        BlockHandler::BlockArg => unreachable!("BlockArg in a direct iseq call"),
    }
}

fn gen_block_handler_opnd(asm: &mut Assembler, bh: lir::BlockHandler) -> Opnd {
    match bh {
        lir::BlockHandler::Iseq(blockiseq) => gen_block_handler_specval(asm, blockiseq),
        lir::BlockHandler::Proc(proc) => proc,
    }
}

/// Generate code for a variadic C function call
/// func(int argc, VALUE *argv, VALUE recv)
fn gen_ccall_variadic(
    jit: &mut JITState,
    asm: &mut Assembler,
    function: &Function,
    cfunc: *const u8,
    name: ID,
    recv: Opnd,
    recv_type: Type,
    args: Vec<Opnd>,
    first_arg_type: Option<Type>,
    cme: *const rb_callable_method_entry_t,
    block: Option<BlockHandler>,
    state: &FrameState,
) -> lir::Opnd {
    // Fast path for `Hash#fetch(key) { ... }` (1-arg fetch with a block):
    // on an ar_table hit, return pair->val directly without pushing a C frame or calling rb_hash_fetch_m.
    let is_hash_fetch_1arg = args.len() == 1
        && unsafe { (*cme).owner == rb_cHash && get_def_original_id((*cme).def) == ID!(fetch) }
        && recv_type.is_subtype(types::Hash)
        && first_arg_type.map_or(false, hash_key_has_c_hash);

    if is_hash_fetch_1arg {
        let hir_block_id = asm.current_block().hir_block_id;
        let rpo_idx = asm.current_block().rpo_index;
        let loop_block = asm.new_block(hir_block_id, false, rpo_idx);
        let hit_block = asm.new_block(hir_block_id, false, rpo_idx);
        let slow_block = asm.new_block(hir_block_id, false, rpo_idx);
        let done_block = asm.new_block(hir_block_id, false, rpo_idx);
        let edge = |target| Target::Block(Box::new(lir::BranchEdge { target, args: vec![] }));
        let done_edge = |val| Target::Block(Box::new(lir::BranchEdge { target: done_block, args: vec![val] }));

        asm_comment!(asm, "Hash#fetch(key) with block ar_table hit fast path");
        let hash_val = asm.load_mem(recv);
        let key_val = asm.load_mem(args[0]);
        let flags = asm.load(Opnd::mem(VALUE_BITS, hash_val, RUBY_OFFSET_RBASIC_FLAGS));
        asm.test(flags, Opnd::UImm(u64::from(RHASH_ST_TABLE_FLAG)));
        asm.jnz(jit, edge(slow_block));

        let bound = asm.and(flags, Opnd::UImm(u64::from(RHASH_AR_TABLE_BOUND_MASK)));
        let bound = asm.rshift(bound, Opnd::UImm(u64::from(RHASH_AR_TABLE_BOUND_SHIFT)));
        asm.cmp(bound, Opnd::UImm(0));
        asm.je(jit, edge(slow_block));

        let ptr_init = asm.lea(Opnd::mem(VALUE_BITS, hash_val, RUBY_OFFSET_RHASH_AR_PAIRS));
        let byte_len = asm.lshift(bound, Opnd::UImm(4));
        let end_ptr = asm.add(ptr_init, byte_len);
        asm.jmp(Target::Block(Box::new(lir::BranchEdge { target: loop_block, args: vec![ptr_init] })));

        asm.set_current_block(loop_block);
        let label = jit.get_label(asm, loop_block, hir_block_id);
        asm.write_label(label);
        let ptr = asm.new_block_param(VALUE_BITS);
        asm.current_block().add_parameter(ptr);
        let pair_key = asm.load(Opnd::mem(VALUE_BITS, ptr, 0));
        asm.cmp(pair_key, key_val);
        asm.je(jit, Target::Block(Box::new(lir::BranchEdge { target: hit_block, args: vec![ptr] })));
        let next_ptr = asm.add(ptr, Opnd::UImm(16));
        asm.cmp(next_ptr, end_ptr);
        asm.jne(jit, Target::Block(Box::new(lir::BranchEdge { target: loop_block, args: vec![next_ptr] })));
        asm.jmp(edge(slow_block));

        asm.set_current_block(hit_block);
        let label = jit.get_label(asm, hit_block, hir_block_id);
        asm.write_label(label);
        let hit_ptr = asm.new_block_param(VALUE_BITS);
        asm.current_block().add_parameter(hit_ptr);
        let val = asm.load(Opnd::mem(VALUE_BITS, hit_ptr, SIZEOF_VALUE_I32));
        asm.jmp(done_edge(val));

        asm.set_current_block(slow_block);
        let label = jit.get_label(asm, slow_block, hir_block_id);
        asm.write_label(label);
        let slow_result = gen_ccall_variadic_body(jit, asm, function, cfunc, name, hash_val, vec![key_val], cme, block, state);
        asm.jmp(done_edge(slow_result));

        asm.set_current_block(done_block);
        let label = jit.get_label(asm, done_block, hir_block_id);
        asm.write_label(label);
        let result = asm.new_block_param(VALUE_BITS);
        asm.current_block().add_parameter(result);
        return result;
    }

    gen_ccall_variadic_body(jit, asm, function, cfunc, name, recv, args, cme, block, state)
}

fn gen_ccall_variadic_body(
    jit: &mut JITState,
    asm: &mut Assembler,
    function: &Function,
    cfunc: *const u8,
    name: ID,
    recv: Opnd,
    args: Vec<Opnd>,
    cme: *const rb_callable_method_entry_t,
    block: Option<BlockHandler>,
    state: &FrameState,
) -> lir::Opnd {
    gen_incr_counter(asm, Counter::variadic_cfunc_optimized_send_count);
    gen_stack_overflow_check(jit, asm, function, state, state);

    let args_with_recv_len = args.len() + 1;

    // Compute the caller's stack size after consuming recv and args.
    // state.stack() includes recv + args, so subtract both.
    let caller_stack_size = state.stack_size() - args_with_recv_len;

    // Can't use gen_prepare_non_leaf_call() because we need to adjust the SP
    // to account for the receiver and arguments.
    // TODO(alan): adjust HIR FrameState to be during-send so we *could* use gen_prepare_non_leaf_call()
    let mut stack_map = vec![StackMapEntry::BasePtr {
        slot_index: jit.base_ptr_slot_index(state.depth),
        stack_size: caller_stack_size.try_into().expect("stack size overflow"),
    }];
    stack_map.extend(build_stack_map(jit, function, &state.with_stack_size(caller_stack_size)));
    let jit_frame = gen_write_jit_frame(asm, state);
    gen_save_sp(asm, caller_stack_size);
    asm.stack_map(stack_map, jit_frame, state.depth);

    let block_handler_specval = if let Some(BlockHandler::BlockIseq(blockiseq)) = block {
        gen_block_handler_specval(asm, blockiseq)
    } else {
        VM_BLOCK_HANDLER_NONE.into()
    };

    gen_push_frame(asm, args_with_recv_len, state, ControlFrame {
        recv,
        iseq: None,
        cme,
        frame_type: VM_FRAME_MAGIC_CFUNC | VM_FRAME_FLAG_CFRAME | VM_ENV_FLAG_LOCAL,
        specval: block_handler_specval,
        write_block_code: false,
        forwarded_argc: None, // cfunc doesn't support forwarded arguments
    });

    // Publish the pushed C frame to ec->cfp without modifying caller SP or CFP registers.
    asm_comment!(asm, "switch to new CFP");
    let new_cfp = asm.lea(Opnd::mem(64, CFP, -i32::try_from(RUBY_SIZEOF_CONTROL_FRAME).unwrap()));
    asm.store(Opnd::mem(64, EC, RUBY_OFFSET_EC_CFP), new_cfp);

    let argv_ptr = gen_push_opnds(jit, asm, &args);
    asm.count_call_to_with(|| qualified_method_name(unsafe { (*cme).owner }, name));
    let result = asm.ccall(cfunc, vec![args.len().into(), argv_ptr, recv]);

    asm_comment!(asm, "pop C frame");
    asm.store(Opnd::mem(64, EC, RUBY_OFFSET_EC_CFP), CFP);

    result
}

/// Allocate an ivar inline cache for JIT code. It's leaked since JIT code is never freed.
/// TODO: Track these in the ISEQ payload and free them once we start freeing JIT code.
fn new_ivar_cache() -> *const iseq_inline_iv_cache_entry {
    Box::leak(Box::new(iseq_inline_iv_cache_entry { value: IVAR_CACHE_INIT }))
}

/// Emit a generic instance variable lookup
fn gen_getivar(jit: &mut JITState, asm: &mut Assembler, function: &Function, recv_id: InsnId, recv: Opnd, id: ID, ic: *const iseq_inline_iv_cache_entry, state: &FrameState) -> Opnd {
    gen_trace_fallback(asm, "getivar");
    if function.type_of(recv_id).could_be(types::Module) {
        // Reading a class or module ivar from a non-owner Ractor raises Ractor::IsolationError.
        gen_prepare_non_leaf_call(jit, asm, function, state);
    }
    // A call to an attr_reader has no inline cache in the ISEQ. rb_ivar_get() would look up the
    // ivar's index in the shape on every call, so give the call an inline cache of its own.
    let ic = if ic.is_null() { new_ivar_cache() } else { ic };
    let iseq = Opnd::Value(state.iseq.into());
    asm_ccall!(asm, rb_zjit_getinstancevariable, iseq, recv, id.0.into(), Opnd::const_ptr(ic))
}

/// Emit an uncached instance variable store
fn gen_setivar(jit: &mut JITState, asm: &mut Assembler, function: &Function, recv: Opnd, id: ID, ic: *const iseq_inline_iv_cache_entry, val: Opnd, state: &FrameState) {
    gen_trace_fallback(asm, "setivar");
    // Setting an ivar can raise FrozenError, so we need proper frame state for exception handling.
    gen_prepare_non_leaf_call(jit, asm, function, state);
    if ic.is_null() {
        asm_ccall!(asm, rb_ivar_set, recv, id.0.into(), val);
    } else {
        let iseq = Opnd::Value(state.iseq.into());
        asm_ccall!(asm, rb_vm_setinstancevariable, iseq, recv, id.0.into(), val, Opnd::const_ptr(ic));
    }
}

fn gen_getclassvar(jit: &mut JITState, asm: &mut Assembler, function: &Function, id: ID, ic: *const iseq_inline_cvar_cache_entry, state: &FrameState) -> Opnd {
    gen_prepare_non_leaf_call(jit, asm, function, state);
    asm_ccall!(asm, rb_vm_getclassvariable, VALUE::from(state.iseq).into(), CFP, id.0.into(), Opnd::const_ptr(ic))
}

fn gen_setclassvar(jit: &mut JITState, asm: &mut Assembler, function: &Function, id: ID, val: Opnd, ic: *const iseq_inline_cvar_cache_entry, state: &FrameState) {
    gen_prepare_non_leaf_call(jit, asm, function, state);
    asm_ccall!(asm, rb_vm_setclassvariable, VALUE::from(state.iseq).into(), CFP, id.0.into(), val, Opnd::const_ptr(ic));
}

/// Look up global variables
fn gen_getglobal(jit: &mut JITState, asm: &mut Assembler, function: &Function, id: ID, state: &FrameState) -> Opnd {
    // `Warning` module's method `warn` can be called when reading certain global variables
    gen_prepare_non_leaf_call(jit, asm, function, state);

    asm_ccall!(asm, rb_gvar_get, id.0.into())
}

/// Intern a string
fn gen_intern(jit: &JITState, asm: &mut Assembler, function: &Function, val: Opnd, state: &FrameState) -> Opnd {
    // rb_str_intern can allocate and raise EncodingError.
    gen_prepare_non_leaf_call(jit, asm, function, state);

    asm_ccall!(asm, rb_str_intern, val)
}

/// Set global variables
fn gen_setglobal(jit: &mut JITState, asm: &mut Assembler, function: &Function, id: ID, val: Opnd, state: &FrameState) {
    // When trace_var is used, setting a global variable can cause exceptions
    gen_prepare_non_leaf_call(jit, asm, function, state);

    asm_ccall!(asm, rb_gvar_set, id.0.into(), val);
}

/// Side-exit into the interpreter
fn gen_side_exit(jit: &mut JITState, asm: &mut Assembler, function: &Function, reason: &SideExitReason, recompile: Option<Recompile>, state: &FrameState) {
    asm.jmp(side_exit_with_recompile(jit, function, state, *reason, recompile));
}

/// Emit a special object lookup
fn gen_putspecialobject(jit: &JITState, asm: &mut Assembler, function: &Function, value_type: SpecialObjectType, state: &FrameState) -> Opnd {
    // rb_vm_get_special_object for CBASE/CONST_BASE can call rb_singleton_class,
    // which allocates (may trigger GC) and can raise TypeError on non-class
    // receivers (e.g. `123.instance_eval { Const = 1 }`). Treat as non-leaf so
    // the PC is saved for GC and stack/locals are spilled for rescue.
    gen_prepare_non_leaf_call(jit, asm, function, state);

    // Get the EP of the current CFP and load it into a register
    let ep_opnd = Opnd::mem(64, CFP, RUBY_OFFSET_CFP_EP);
    let ep_reg = asm.load(ep_opnd);

    asm_ccall!(asm, rb_vm_get_special_object, ep_reg, Opnd::UImm(u64::from(value_type)))
}

fn gen_getspecial_symbol(asm: &mut Assembler, symbol_type: SpecialBackrefSymbol, state: &FrameState) -> Opnd {
    // rb_backref_get reaches rb_vm_svar_lep, which calls CFP_PC/CFP_ISEQ on the
    // current frame, so the PC must be saved before the call.
    gen_prepare_leaf_call_with_gc(asm, state);

    // Fetch a "special" backref based on the symbol type
    let backref = asm_ccall!(asm, rb_backref_get,);

    match symbol_type {
        SpecialBackrefSymbol::LastMatch => {
            asm_ccall!(asm, rb_reg_last_match, backref)
        }
        SpecialBackrefSymbol::PreMatch => {
            asm_ccall!(asm, rb_reg_match_pre, backref)
        }
        SpecialBackrefSymbol::PostMatch => {
            asm_ccall!(asm, rb_reg_match_post, backref)
        }
        SpecialBackrefSymbol::LastGroup => {
            asm_ccall!(asm, rb_reg_match_last, backref)
        }
    }
}

fn gen_getspecial_number(asm: &mut Assembler, nth: u64, state: &FrameState) -> Opnd {
    // rb_backref_get reaches rb_vm_svar_lep, which calls CFP_PC/CFP_ISEQ on the
    // current frame, so the PC must be saved before the call.
    gen_prepare_leaf_call_with_gc(asm, state);

    // Fetch the N-th match from the last backref based on type shifted by 1
    let backref = asm_ccall!(asm, rb_backref_get,);

    asm_ccall!(asm, rb_reg_nth_match, Opnd::Imm((nth >> 1).try_into().unwrap()), backref)
}

fn gen_check_interrupts(jit: &mut JITState, asm: &mut Assembler, function: &Function, state: &FrameState) {
    // Check for interrupts
    // see RUBY_VM_CHECK_INTS(ec) macro
    asm_comment!(asm, "RUBY_VM_CHECK_INTS(ec)");
    // Not checking interrupt_mask since it's zero outside finalize_deferred_heap_pages,
    // signal_exec, or rb_postponed_job_flush.
    if cfg!(target_arch = "x86_64") {
        asm.cmp(Opnd::mem(32, EC, RUBY_OFFSET_EC_INTERRUPT_FLAG), 0.into());
        asm.jne(jit, side_exit(jit, function, state, SideExitReason::Interrupt));
    } else {
        let interrupt_flag = asm.load(Opnd::mem(32, EC, RUBY_OFFSET_EC_INTERRUPT_FLAG));
        asm.test(interrupt_flag, interrupt_flag);
        asm.jnz(jit, side_exit(jit, function, state, SideExitReason::Interrupt));
    }
}

fn gen_hash_dup(
    jit: &mut JITState,
    asm: &mut Assembler,
    function: &Function,
    val_id: InsnId,
    val: Opnd,
    state: &FrameState,
) -> lir::Opnd {
    if let Some(src) = function.type_of(val_id).ruby_object() {
        let mut alloc_size: usize = 0;
        let mut flags = VALUE(0);
        let mut ifnone = VALUE(0);
        let mut bound: c_long = 0;
        if unsafe { rb_zjit_hash_dup_can_fastpath(src, &mut alloc_size, &mut flags, &mut ifnone, &mut bound) } {
            let klass = unsafe { rb_cHash };

            let src_ptr = src.as_usize() as *const u8;
            let hint_word = unsafe { (src_ptr.add(RUBY_OFFSET_RHASH_AR_HINT as usize) as *const u64).read() };
            let pairs_base = unsafe { src_ptr.add(RUBY_OFFSET_RHASH_AR_PAIRS as usize) as *const VALUE };

            return gc_fastpath::gc_fastpath_new_obj(jit, asm, function, state, alloc_size, flags.into(), klass,
                |asm, obj| {
                    asm.store(Opnd::mem(VALUE_BITS, obj, RUBY_OFFSET_RHASH_IFNONE), Opnd::Value(ifnone));
                    asm.store(Opnd::mem(VALUE_BITS, obj, RUBY_OFFSET_RHASH_AR_HINT), Opnd::UImm(hint_word));
                    for i in 0..bound {
                        let pair = unsafe { pairs_base.add(2 * (i as usize)) };
                        let (key, value) = unsafe { (pair.read(), pair.add(1).read()) };
                        let offset = RUBY_OFFSET_RHASH_AR_PAIRS + (i as i32) * 2 * SIZEOF_VALUE_I32;
                        asm.store(Opnd::mem(VALUE_BITS, obj, offset), Opnd::Value(key));
                        asm.store(Opnd::mem(VALUE_BITS, obj, offset + SIZEOF_VALUE_I32), Opnd::Value(value));
                    }
                },
                |asm| {
                    gen_prepare_leaf_call_with_gc(asm, state);
                    asm_ccall!(asm, rb_hash_resurrect, val)
                });
        }
    }

    gen_prepare_leaf_call_with_gc(asm, state);
    asm_ccall!(asm, rb_hash_resurrect, val)
}

fn gen_hash_copy(asm: &mut Assembler, val: Opnd, state: &FrameState) -> lir::Opnd {
    gen_prepare_leaf_call_with_gc(asm, state);
    asm_ccall!(asm, rb_hash_dup, val)
}

fn hash_key_is_non_flonum_imm(key_type: Type) -> bool {
    key_type.is_subtype(types::StaticSymbol)
        || key_type.is_subtype(types::Fixnum)
        || key_type.is_subtype(types::NilClass)
        || key_type.is_subtype(types::TrueClass)
        || key_type.is_subtype(types::FalseClass)
}

fn gen_hash_aref(jit: &mut JITState, asm: &mut Assembler, function: &Function, hash: Opnd, key: Opnd, key_type: Type, state: &FrameState) -> lir::Opnd {
    let hir_block_id = asm.current_block().hir_block_id;
    let rpo_idx = asm.current_block().rpo_index;
    let scan_start_block = asm.new_block(hir_block_id, false, rpo_idx);
    let empty_block = asm.new_block(hir_block_id, false, rpo_idx);
    let loop_imm_block = asm.new_block(hir_block_id, false, rpo_idx);
    let loop_any_block = asm.new_block(hir_block_id, false, rpo_idx);
    let hit_block = asm.new_block(hir_block_id, false, rpo_idx);
    let slow_block = asm.new_block(hir_block_id, false, rpo_idx);
    let done_block = asm.new_block(hir_block_id, false, rpo_idx);
    let edge = |target| Target::Block(Box::new(lir::BranchEdge { target, args: vec![] }));
    let done_edge = |val| Target::Block(Box::new(lir::BranchEdge { target: done_block, args: vec![val] }));

    asm_comment!(asm, "Hash#[] ar_table fast path");
    let hash_val = asm.load_mem(hash);
    let key_val = asm.load_mem(key);

    // If key isn't statically known to use C-only any_hash(), check at runtime for any immediate
    // (Fixnum, Flonum, StaticSymbol, nil, true, false all hash in C without calling Ruby #hash).
    if !hash_key_has_c_hash(key_type) {
        asm.test(key_val, Opnd::UImm(RUBY_IMMEDIATE_MASK as u64));
        asm.jnz(jit, edge(scan_start_block));
        asm.cmp(key_val, Qfalse.into());
        asm.je(jit, edge(scan_start_block));
        asm.jmp(edge(slow_block));
    } else {
        asm.jmp(edge(scan_start_block));
    }

    asm.set_current_block(scan_start_block);
    let label = jit.get_label(asm, scan_start_block, hir_block_id);
    asm.write_label(label);
    let flags = asm.load(Opnd::mem(VALUE_BITS, hash_val, RUBY_OFFSET_RBASIC_FLAGS));
    asm.test(flags, Opnd::UImm(u64::from(RHASH_ST_TABLE_FLAG)));
    asm.jnz(jit, edge(slow_block));

    let bound = asm.and(flags, Opnd::UImm(u64::from(RHASH_AR_TABLE_BOUND_MASK)));
    let bound = asm.rshift(bound, Opnd::UImm(u64::from(RHASH_AR_TABLE_BOUND_SHIFT)));
    asm.cmp(bound, Opnd::UImm(0));
    asm.je(jit, edge(empty_block));

    let ptr_init = asm.lea(Opnd::mem(VALUE_BITS, hash_val, RUBY_OFFSET_RHASH_AR_PAIRS));
    let byte_len = asm.lshift(bound, Opnd::UImm(4));
    let end_ptr = asm.add(ptr_init, byte_len);
    let first_loop = if hash_key_is_non_flonum_imm(key_type) { loop_imm_block } else { loop_any_block };
    asm.jmp(Target::Block(Box::new(lir::BranchEdge { target: first_loop, args: vec![ptr_init] })));

    // Empty ar_table (or immediate-only miss): return ifnone directly unless RHASH_PROC_DEFAULT is set.
    asm.set_current_block(empty_block);
    let label = jit.get_label(asm, empty_block, hir_block_id);
    asm.write_label(label);
    asm.test(flags, Opnd::UImm(u64::from(RHASH_PROC_DEFAULT)));
    asm.jnz(jit, edge(slow_block));
    let ifnone = asm.load(Opnd::mem(VALUE_BITS, hash_val, RUBY_OFFSET_RHASH_IFNONE));
    asm.jmp(done_edge(ifnone));

    // Two-loop scan for non-Flonum immediate keys: if every pair_key has low 3 bits non-zero
    // (StaticSymbol, Fixnum, nil, true, Qundef), no entry is a heap object that could have a
    // custom #eql?, so a miss goes directly to empty_block (ifnone) with zero C calls!
    asm.set_current_block(loop_imm_block);
    let label = jit.get_label(asm, loop_imm_block, hir_block_id);
    asm.write_label(label);
    let ptr_imm = asm.new_block_param(VALUE_BITS);
    asm.current_block().add_parameter(ptr_imm);
    let pair_key_imm = asm.load(Opnd::mem(VALUE_BITS, ptr_imm, 0));
    asm.cmp(pair_key_imm, key_val);
    asm.je(jit, Target::Block(Box::new(lir::BranchEdge { target: hit_block, args: vec![ptr_imm] })));
    let next_ptr_imm = asm.add(ptr_imm, Opnd::UImm(16));
    asm.test(pair_key_imm, Opnd::UImm(RUBY_IMMEDIATE_MASK as u64));
    let imm_cont_block = asm.new_block(hir_block_id, false, rpo_idx);
    asm.jnz(jit, edge(imm_cont_block));
    // Saw a heap object or Qfalse: finish scan in loop_any (or slow_block if at end).
    asm.cmp(next_ptr_imm, end_ptr);
    asm.jne(jit, Target::Block(Box::new(lir::BranchEdge { target: loop_any_block, args: vec![next_ptr_imm] })));
    asm.jmp(edge(slow_block));

    asm.set_current_block(imm_cont_block);
    let label = jit.get_label(asm, imm_cont_block, hir_block_id);
    asm.write_label(label);
    asm.cmp(next_ptr_imm, end_ptr);
    asm.jne(jit, Target::Block(Box::new(lir::BranchEdge { target: loop_imm_block, args: vec![next_ptr_imm] })));
    asm.jmp(edge(empty_block));

    // General scan: hit on exact VALUE match, miss falls back to rb_hash_aref.
    asm.set_current_block(loop_any_block);
    let label = jit.get_label(asm, loop_any_block, hir_block_id);
    asm.write_label(label);
    let ptr = asm.new_block_param(VALUE_BITS);
    asm.current_block().add_parameter(ptr);
    let pair_key = asm.load(Opnd::mem(VALUE_BITS, ptr, 0));
    asm.cmp(pair_key, key_val);
    asm.je(jit, Target::Block(Box::new(lir::BranchEdge { target: hit_block, args: vec![ptr] })));
    let next_ptr = asm.add(ptr, Opnd::UImm(16));
    asm.cmp(next_ptr, end_ptr);
    asm.jne(jit, Target::Block(Box::new(lir::BranchEdge { target: loop_any_block, args: vec![next_ptr] })));
    asm.jmp(edge(slow_block));

    // Found matching key: load pair->val at [hit_ptr + 8].
    asm.set_current_block(hit_block);
    let label = jit.get_label(asm, hit_block, hir_block_id);
    asm.write_label(label);
    let hit_ptr = asm.new_block_param(VALUE_BITS);
    asm.current_block().add_parameter(hit_ptr);
    let val = asm.load(Opnd::mem(VALUE_BITS, hit_ptr, SIZEOF_VALUE_I32));
    asm.jmp(done_edge(val));

    // Slow path: st_table, default_proc, non-immediate unknown key, or heap-key ar_table miss.
    asm.set_current_block(slow_block);
    let label = jit.get_label(asm, slow_block, hir_block_id);
    asm.write_label(label);
    gen_prepare_non_leaf_call(jit, asm, function, state);
    let slow_val = asm_ccall!(asm, rb_hash_aref, hash_val, key_val);
    asm.jmp(done_edge(slow_val));

    asm.set_current_block(done_block);
    let label = jit.get_label(asm, done_block, hir_block_id);
    asm.write_label(label);
    let result = asm.new_block_param(VALUE_BITS);
    asm.current_block().add_parameter(result);
    result
}

fn gen_fiber_storage_aref(jit: &mut JITState, asm: &mut Assembler, function: &Function, storage: Opnd, key: Opnd, key_type: Type, state: &FrameState) -> lir::Opnd {
    let hir_block_id = asm.current_block().hir_block_id;
    let rpo_idx = asm.current_block().rpo_index;
    let hash_block = asm.new_block(hir_block_id, false, rpo_idx);
    let done_block = asm.new_block(hir_block_id, false, rpo_idx);
    let done_edge = |val| Target::Block(Box::new(lir::BranchEdge { target: done_block, args: vec![val] }));

    asm_comment!(asm, "Fiber.[] storage fast path");
    let storage_val = asm.load_mem(storage);
    asm.cmp(storage_val, Qnil.into());
    asm.je(jit, done_edge(Qnil.into()));
    asm.jmp(Target::Block(Box::new(lir::BranchEdge { target: hash_block, args: vec![] })));

    asm.set_current_block(hash_block);
    let label = jit.get_label(asm, hash_block, hir_block_id);
    asm.write_label(label);
    let val = gen_hash_aref(jit, asm, function, storage_val, key, key_type, state);
    asm.jmp(done_edge(val));

    asm.set_current_block(done_block);
    let label = jit.get_label(asm, done_block, hir_block_id);
    asm.write_label(label);
    let result = asm.new_block_param(VALUE_BITS);
    asm.current_block().add_parameter(result);
    result
}

fn gen_clock_gettime_monotonic(asm: &mut Assembler, unit_kind: i32, state: &FrameState) -> lir::Opnd {
    gen_prepare_leaf_call_with_gc(asm, state);
    asm_ccall!(asm, rb_zjit_clock_gettime_monotonic, Opnd::Imm(unit_kind as i64))
}

fn hash_key_has_c_hash(key_type: Type) -> bool {
    key_type.is_subtype(types::Symbol)
        || key_type.is_subtype(types::Fixnum)
        || key_type.is_subtype(types::NilClass)
        || key_type.is_subtype(types::TrueClass)
        || key_type.is_subtype(types::FalseClass)
        || key_type.is_subtype(types::StringExact)
}

fn gen_hash_aset(jit: &mut JITState, asm: &mut Assembler, function: &Function, hash: Opnd, key: Opnd, val: Opnd, key_type: Type, val_type: Type, state: &FrameState) {
    if !hash_key_has_c_hash(key_type) {
        gen_prepare_non_leaf_call(jit, asm, function, state);
        asm_ccall!(asm, rb_hash_aset, hash, key, val);
        return;
    }

    let hir_block_id = asm.current_block().hir_block_id;
    let rpo_idx = asm.current_block().rpo_index;
    let loop_block = asm.new_block(hir_block_id, false, rpo_idx);
    let hit_block = asm.new_block(hir_block_id, false, rpo_idx);
    let slow_block = asm.new_block(hir_block_id, false, rpo_idx);
    let done_block = asm.new_block(hir_block_id, false, rpo_idx);
    let edge = |target| Target::Block(Box::new(lir::BranchEdge { target, args: vec![] }));

    asm_comment!(asm, "Hash#[]= ar_table existing-key fast path");
    let hash_val = asm.load_mem(hash);
    let key_val = asm.load_mem(key);
    let val_opnd = asm.load_mem(val);
    let flags = asm.load(Opnd::mem(VALUE_BITS, hash_val, RUBY_OFFSET_RBASIC_FLAGS));
    let slow_flags = u64::from(RHASH_ST_TABLE_FLAG) | u64::try_from(RUBY_FL_FREEZE).unwrap();
    asm.test(flags, Opnd::UImm(slow_flags));
    asm.jnz(jit, edge(slow_block));

    let bound = asm.and(flags, Opnd::UImm(u64::from(RHASH_AR_TABLE_BOUND_MASK)));
    let bound = asm.rshift(bound, Opnd::UImm(u64::from(RHASH_AR_TABLE_BOUND_SHIFT)));
    asm.cmp(bound, Opnd::UImm(0));
    asm.je(jit, edge(slow_block));

    let ptr_init = asm.lea(Opnd::mem(VALUE_BITS, hash_val, RUBY_OFFSET_RHASH_AR_PAIRS));
    let byte_len = asm.lshift(bound, Opnd::UImm(4));
    let end_ptr = asm.add(ptr_init, byte_len);
    asm.jmp(Target::Block(Box::new(lir::BranchEdge { target: loop_block, args: vec![ptr_init] })));

    asm.set_current_block(loop_block);
    let label = jit.get_label(asm, loop_block, hir_block_id);
    asm.write_label(label);
    let ptr = asm.new_block_param(VALUE_BITS);
    asm.current_block().add_parameter(ptr);
    let pair_key = asm.load(Opnd::mem(VALUE_BITS, ptr, 0));
    asm.cmp(pair_key, key_val);
    asm.je(jit, Target::Block(Box::new(lir::BranchEdge { target: hit_block, args: vec![ptr] })));
    let next_ptr = asm.add(ptr, Opnd::UImm(16));
    asm.cmp(next_ptr, end_ptr);
    asm.jne(jit, Target::Block(Box::new(lir::BranchEdge { target: loop_block, args: vec![next_ptr] })));
    asm.jmp(edge(slow_block));

    asm.set_current_block(hit_block);
    let label = jit.get_label(asm, hit_block, hir_block_id);
    asm.write_label(label);
    let hit_ptr = asm.new_block_param(VALUE_BITS);
    asm.current_block().add_parameter(hit_ptr);
    asm.store(Opnd::mem(VALUE_BITS, hit_ptr, SIZEOF_VALUE_I32), val_opnd);
    gen_write_barrier(jit, asm, hash_val, val_opnd, val_type);
    asm.jmp(edge(done_block));

    asm.set_current_block(slow_block);
    let label = jit.get_label(asm, slow_block, hir_block_id);
    asm.write_label(label);
    gen_prepare_non_leaf_call(jit, asm, function, state);
    asm_ccall!(asm, rb_hash_aset, hash_val, key_val, val_opnd);
    asm.jmp(edge(done_block));

    asm.set_current_block(done_block);
    let label = jit.get_label(asm, done_block, hir_block_id);
    asm.write_label(label);
}

fn gen_hash_has_key(jit: &mut JITState, asm: &mut Assembler, function: &Function, hash: Opnd, key: Opnd, key_type: Type, state: &FrameState) -> lir::Opnd {
    let hir_block_id = asm.current_block().hir_block_id;
    let rpo_idx = asm.current_block().rpo_index;
    let scan_start_block = asm.new_block(hir_block_id, false, rpo_idx);
    let loop_imm_block = asm.new_block(hir_block_id, false, rpo_idx);
    let loop_any_block = asm.new_block(hir_block_id, false, rpo_idx);
    let slow_block = asm.new_block(hir_block_id, false, rpo_idx);
    let done_block = asm.new_block(hir_block_id, false, rpo_idx);
    let edge = |target| Target::Block(Box::new(lir::BranchEdge { target, args: vec![] }));
    let done_edge = |val| Target::Block(Box::new(lir::BranchEdge { target: done_block, args: vec![val] }));

    asm_comment!(asm, "Hash#key? ar_table fast path");
    let hash_val = asm.load_mem(hash);
    let key_val = asm.load_mem(key);

    if !hash_key_has_c_hash(key_type) {
        asm.test(key_val, Opnd::UImm(RUBY_IMMEDIATE_MASK as u64));
        asm.jnz(jit, edge(scan_start_block));
        asm.cmp(key_val, Qfalse.into());
        asm.je(jit, edge(scan_start_block));
        asm.jmp(edge(slow_block));
    } else {
        asm.jmp(edge(scan_start_block));
    }

    asm.set_current_block(scan_start_block);
    let label = jit.get_label(asm, scan_start_block, hir_block_id);
    asm.write_label(label);
    let flags = asm.load(Opnd::mem(VALUE_BITS, hash_val, RUBY_OFFSET_RBASIC_FLAGS));
    asm.test(flags, Opnd::UImm(u64::from(RHASH_ST_TABLE_FLAG)));
    asm.jnz(jit, edge(slow_block));

    let bound = asm.and(flags, Opnd::UImm(u64::from(RHASH_AR_TABLE_BOUND_MASK)));
    let bound = asm.rshift(bound, Opnd::UImm(u64::from(RHASH_AR_TABLE_BOUND_SHIFT)));
    asm.cmp(bound, Opnd::UImm(0));
    asm.je(jit, done_edge(Qfalse.into()));

    let ptr_init = asm.lea(Opnd::mem(VALUE_BITS, hash_val, RUBY_OFFSET_RHASH_AR_PAIRS));
    let byte_len = asm.lshift(bound, Opnd::UImm(4));
    let end_ptr = asm.add(ptr_init, byte_len);
    let first_loop = if hash_key_is_non_flonum_imm(key_type) { loop_imm_block } else { loop_any_block };
    asm.jmp(Target::Block(Box::new(lir::BranchEdge { target: first_loop, args: vec![ptr_init] })));

    asm.set_current_block(loop_imm_block);
    let label = jit.get_label(asm, loop_imm_block, hir_block_id);
    asm.write_label(label);
    let ptr_imm = asm.new_block_param(VALUE_BITS);
    asm.current_block().add_parameter(ptr_imm);
    let pair_key_imm = asm.load(Opnd::mem(VALUE_BITS, ptr_imm, 0));
    asm.cmp(pair_key_imm, key_val);
    asm.je(jit, done_edge(Qtrue.into()));
    let next_ptr_imm = asm.add(ptr_imm, Opnd::UImm(16));
    asm.test(pair_key_imm, Opnd::UImm(RUBY_IMMEDIATE_MASK as u64));
    let imm_cont_block = asm.new_block(hir_block_id, false, rpo_idx);
    asm.jnz(jit, edge(imm_cont_block));
    asm.cmp(next_ptr_imm, end_ptr);
    asm.jne(jit, Target::Block(Box::new(lir::BranchEdge { target: loop_any_block, args: vec![next_ptr_imm] })));
    asm.jmp(edge(slow_block));

    asm.set_current_block(imm_cont_block);
    let label = jit.get_label(asm, imm_cont_block, hir_block_id);
    asm.write_label(label);
    asm.cmp(next_ptr_imm, end_ptr);
    asm.jne(jit, Target::Block(Box::new(lir::BranchEdge { target: loop_imm_block, args: vec![next_ptr_imm] })));
    asm.jmp(done_edge(Qfalse.into()));

    asm.set_current_block(loop_any_block);
    let label = jit.get_label(asm, loop_any_block, hir_block_id);
    asm.write_label(label);
    let ptr = asm.new_block_param(VALUE_BITS);
    asm.current_block().add_parameter(ptr);
    let pair_key = asm.load(Opnd::mem(VALUE_BITS, ptr, 0));
    asm.cmp(pair_key, key_val);
    asm.je(jit, done_edge(Qtrue.into()));
    let next_ptr = asm.add(ptr, Opnd::UImm(16));
    asm.cmp(next_ptr, end_ptr);
    asm.jne(jit, Target::Block(Box::new(lir::BranchEdge { target: loop_any_block, args: vec![next_ptr] })));
    asm.jmp(edge(slow_block));

    asm.set_current_block(slow_block);
    let label = jit.get_label(asm, slow_block, hir_block_id);
    asm.write_label(label);
    gen_prepare_non_leaf_call(jit, asm, function, state);
    let slow_val = asm_ccall!(asm, rb_hash_has_key, hash_val, key_val);
    asm.jmp(done_edge(slow_val));

    asm.set_current_block(done_block);
    let label = jit.get_label(asm, done_block, hir_block_id);
    asm.write_label(label);
    let result = asm.new_block_param(VALUE_BITS);
    asm.current_block().add_parameter(result);
    result
}

fn gen_hash_fetch(jit: &mut JITState, asm: &mut Assembler, function: &Function, hash: Opnd, key: Opnd, default: Option<Opnd>, key_type: Type, state: &FrameState) -> lir::Opnd {
    let hir_block_id = asm.current_block().hir_block_id;
    let rpo_idx = asm.current_block().rpo_index;
    let scan_start_block = asm.new_block(hir_block_id, false, rpo_idx);
    let loop_imm_block = asm.new_block(hir_block_id, false, rpo_idx);
    let loop_any_block = asm.new_block(hir_block_id, false, rpo_idx);
    let hit_block = asm.new_block(hir_block_id, false, rpo_idx);
    let slow_block = asm.new_block(hir_block_id, false, rpo_idx);
    let done_block = asm.new_block(hir_block_id, false, rpo_idx);
    let edge = |target| Target::Block(Box::new(lir::BranchEdge { target, args: vec![] }));
    let done_edge = |val| Target::Block(Box::new(lir::BranchEdge { target: done_block, args: vec![val] }));

    asm_comment!(asm, "Hash#fetch ar_table fast path");
    let hash_val = asm.load_mem(hash);
    let key_val = asm.load_mem(key);
    let default_val = default.map(|d| asm.load_mem(d));

    if !hash_key_has_c_hash(key_type) {
        asm.test(key_val, Opnd::UImm(RUBY_IMMEDIATE_MASK as u64));
        asm.jnz(jit, edge(scan_start_block));
        asm.cmp(key_val, Qfalse.into());
        asm.je(jit, edge(scan_start_block));
        asm.jmp(edge(slow_block));
    } else {
        asm.jmp(edge(scan_start_block));
    }

    asm.set_current_block(scan_start_block);
    let label = jit.get_label(asm, scan_start_block, hir_block_id);
    asm.write_label(label);
    let flags = asm.load(Opnd::mem(VALUE_BITS, hash_val, RUBY_OFFSET_RBASIC_FLAGS));
    asm.test(flags, Opnd::UImm(u64::from(RHASH_ST_TABLE_FLAG)));
    asm.jnz(jit, edge(slow_block));

    let bound = asm.and(flags, Opnd::UImm(u64::from(RHASH_AR_TABLE_BOUND_MASK)));
    let bound = asm.rshift(bound, Opnd::UImm(u64::from(RHASH_AR_TABLE_BOUND_SHIFT)));
    asm.cmp(bound, Opnd::UImm(0));
    match default_val {
        Some(d) => asm.je(jit, done_edge(d)),
        None => asm.je(jit, edge(slow_block)),
    }

    let ptr_init = asm.lea(Opnd::mem(VALUE_BITS, hash_val, RUBY_OFFSET_RHASH_AR_PAIRS));
    let byte_len = asm.lshift(bound, Opnd::UImm(4));
    let end_ptr = asm.add(ptr_init, byte_len);
    let use_imm_miss = default_val.is_some() && hash_key_is_non_flonum_imm(key_type);
    let first_loop = if use_imm_miss { loop_imm_block } else { loop_any_block };
    asm.jmp(Target::Block(Box::new(lir::BranchEdge { target: first_loop, args: vec![ptr_init] })));

    asm.set_current_block(loop_imm_block);
    let label = jit.get_label(asm, loop_imm_block, hir_block_id);
    asm.write_label(label);
    let ptr_imm = asm.new_block_param(VALUE_BITS);
    asm.current_block().add_parameter(ptr_imm);
    let pair_key_imm = asm.load(Opnd::mem(VALUE_BITS, ptr_imm, 0));
    asm.cmp(pair_key_imm, key_val);
    asm.je(jit, Target::Block(Box::new(lir::BranchEdge { target: hit_block, args: vec![ptr_imm] })));
    let next_ptr_imm = asm.add(ptr_imm, Opnd::UImm(16));
    asm.test(pair_key_imm, Opnd::UImm(RUBY_IMMEDIATE_MASK as u64));
    let imm_cont_block = asm.new_block(hir_block_id, false, rpo_idx);
    asm.jnz(jit, edge(imm_cont_block));
    asm.cmp(next_ptr_imm, end_ptr);
    asm.jne(jit, Target::Block(Box::new(lir::BranchEdge { target: loop_any_block, args: vec![next_ptr_imm] })));
    asm.jmp(edge(slow_block));

    asm.set_current_block(imm_cont_block);
    let label = jit.get_label(asm, imm_cont_block, hir_block_id);
    asm.write_label(label);
    asm.cmp(next_ptr_imm, end_ptr);
    asm.jne(jit, Target::Block(Box::new(lir::BranchEdge { target: loop_imm_block, args: vec![next_ptr_imm] })));
    if let Some(d) = default_val {
        asm.jmp(done_edge(d));
    } else {
        asm.jmp(edge(slow_block));
    }

    asm.set_current_block(loop_any_block);
    let label = jit.get_label(asm, loop_any_block, hir_block_id);
    asm.write_label(label);
    let ptr = asm.new_block_param(VALUE_BITS);
    asm.current_block().add_parameter(ptr);
    let pair_key = asm.load(Opnd::mem(VALUE_BITS, ptr, 0));
    asm.cmp(pair_key, key_val);
    asm.je(jit, Target::Block(Box::new(lir::BranchEdge { target: hit_block, args: vec![ptr] })));
    let next_ptr = asm.add(ptr, Opnd::UImm(16));
    asm.cmp(next_ptr, end_ptr);
    asm.jne(jit, Target::Block(Box::new(lir::BranchEdge { target: loop_any_block, args: vec![next_ptr] })));
    asm.jmp(edge(slow_block));

    asm.set_current_block(hit_block);
    let label = jit.get_label(asm, hit_block, hir_block_id);
    asm.write_label(label);
    let hit_ptr = asm.new_block_param(VALUE_BITS);
    asm.current_block().add_parameter(hit_ptr);
    let val = asm.load(Opnd::mem(VALUE_BITS, hit_ptr, SIZEOF_VALUE_I32));
    asm.jmp(done_edge(val));

    asm.set_current_block(slow_block);
    let label = jit.get_label(asm, slow_block, hir_block_id);
    asm.write_label(label);
    gen_prepare_non_leaf_call(jit, asm, function, state);
    let slow_val = match default_val {
        Some(d) => asm_ccall!(asm, rb_zjit_hash_fetch_default, hash_val, key_val, d),
        None => asm_ccall!(asm, rb_hash_fetch, hash_val, key_val),
    };
    asm.jmp(done_edge(slow_val));

    asm.set_current_block(done_block);
    let label = jit.get_label(asm, done_block, hir_block_id);
    asm.write_label(label);
    let result = asm.new_block_param(VALUE_BITS);
    asm.current_block().add_parameter(result);
    result
}

fn gen_array_push(jit: &mut JITState, asm: &mut Assembler, array: Opnd, val: Opnd, val_type: Type, state: &FrameState) {
    let hir_block_id = asm.current_block().hir_block_id;
    let rpo_idx = asm.current_block().rpo_index;
    let embed_block = asm.new_block(hir_block_id, false, rpo_idx);
    let wb_block = asm.new_block(hir_block_id, false, rpo_idx);
    let slow_block = asm.new_block(hir_block_id, false, rpo_idx);
    let done_block = asm.new_block(hir_block_id, false, rpo_idx);
    let edge = |target| Target::Block(Box::new(lir::BranchEdge { target, args: vec![] }));

    asm_comment!(asm, "Array#push fast path");
    let array = asm.load_mem(array);
    let flags = asm.load(Opnd::mem(VALUE_BITS, array, RUBY_OFFSET_RBASIC_FLAGS));
    let slow_flags = u64::try_from(RUBY_FL_FREEZE | RUBY_ELTS_SHARED).unwrap() | u64::from(RUBY_RARRAY_SHARED_ROOT_FLAG);
    asm.test(flags, Opnd::UImm(slow_flags));
    asm.jnz(jit, edge(slow_block));
    asm.test(flags, Opnd::UImm(u64::from(RARRAY_EMBED_FLAG)));
    asm.jnz(jit, edge(embed_block));

    // Heap array: store element when len < capa.
    let len = asm.load(Opnd::mem(VALUE_BITS, array, RUBY_OFFSET_RARRAY_AS_HEAP_LEN));
    let capa_offset = i32::try_from(RUBY_OFFSET_RARRAY_AS_HEAP_AUX_CAPA).unwrap();
    let capa = asm.load(Opnd::mem(VALUE_BITS, array, capa_offset));
    asm.cmp(len, capa);
    asm.jge(jit, edge(slow_block));
    let ptr = asm.load(Opnd::mem(VALUE_BITS, array, RUBY_OFFSET_RARRAY_AS_HEAP_PTR));
    let byte_off = asm.lshift(len, Opnd::UImm(u64::from(SIZEOF_VALUE.trailing_zeros())));
    let dst = asm.add(ptr, byte_off);
    asm.store(Opnd::mem(VALUE_BITS, dst, 0), val);
    let new_len = asm.add(len, Opnd::UImm(1));
    asm.store(Opnd::mem(VALUE_BITS, array, RUBY_OFFSET_RARRAY_AS_HEAP_LEN), new_len);
    asm.jmp(edge(wb_block));

    // Embedded array: capacity is encoded in the shape_id bits of flags (lower bound when saturated).
    asm.set_current_block(embed_block);
    let label = jit.get_label(asm, embed_block, hir_block_id);
    asm.write_label(label);
    let embed_len = asm.and(flags, Opnd::UImm(u64::from(RARRAY_EMBED_LEN_MASK)));
    let embed_len = asm.rshift(embed_len, Opnd::UImm(u64::from(RARRAY_EMBED_LEN_SHIFT)));
    let embed_capa = asm.rshift(flags, Opnd::UImm(u64::from(RUBY_RARRAY_EMBED_CAPA_SHIFT)));
    let embed_capa = asm.and(embed_capa, Opnd::UImm(u64::from(RUBY_RARRAY_EMBED_CAPA_MASK)));
    asm.cmp(embed_len, embed_capa);
    asm.jge(jit, edge(slow_block));
    let byte_off = asm.lshift(embed_len, Opnd::UImm(u64::from(SIZEOF_VALUE.trailing_zeros())));
    let dst = asm.add(array, byte_off);
    asm.store(Opnd::mem(VALUE_BITS, dst, RUBY_OFFSET_RARRAY_AS_ARY), val);
    let new_flags = asm.add(flags, Opnd::UImm(1u64 << RARRAY_EMBED_LEN_SHIFT));
    asm.store(Opnd::mem(VALUE_BITS, array, RUBY_OFFSET_RBASIC_FLAGS), new_flags);
    asm.jmp(edge(wb_block));

    asm.set_current_block(wb_block);
    let label = jit.get_label(asm, wb_block, hir_block_id);
    asm.write_label(label);
    gen_write_barrier(jit, asm, array, val, val_type);
    asm.jmp(edge(done_block));

    asm.set_current_block(slow_block);
    let label = jit.get_label(asm, slow_block, hir_block_id);
    asm.write_label(label);
    gen_prepare_leaf_call_with_gc(asm, state);
    asm_ccall!(asm, rb_ary_push, array, val);
    asm.jmp(edge(done_block));

    asm.set_current_block(done_block);
    let label = jit.get_label(asm, done_block, hir_block_id);
    asm.write_label(label);
}

fn gen_to_new_array(jit: &mut JITState, asm: &mut Assembler, function: &Function, val: Opnd, state: &FrameState) -> lir::Opnd {
    gen_prepare_non_leaf_call(jit, asm, function, state);
    asm_ccall!(asm, rb_vm_splat_array, Opnd::Value(Qtrue), val)
}

fn gen_to_array(jit: &mut JITState, asm: &mut Assembler, function: &Function, val: Opnd, state: &FrameState) -> lir::Opnd {
    gen_prepare_non_leaf_call(jit, asm, function, state);
    asm_ccall!(asm, rb_vm_splat_array, Opnd::Value(Qfalse), val)
}

fn gen_defined_ivar(asm: &mut Assembler, self_val: Opnd, id: ID, pushval: VALUE) -> lir::Opnd {
    asm_ccall!(asm, rb_zjit_defined_ivar, self_val, id.0.into(), Opnd::Value(pushval))
}

fn gen_checkmatch(jit: &JITState, asm: &mut Assembler, function: &Function, target: Opnd, pattern: Opnd, flag: u32, state: &FrameState) -> lir::Opnd {
    // rb_vm_check_match is not leaf unless flag is VM_CHECKMATCH_TYPE_WHEN.
    // See also: leafness_of_checkmatch() and check_match()
    if flag != VM_CHECKMATCH_TYPE_WHEN {
        gen_prepare_non_leaf_call(jit, asm, function, state);
    }

    unsafe extern "C" {
        fn rb_vm_check_match(ec: EcPtr, target: VALUE, pattern: VALUE, flag: u32) -> VALUE;
    }

    asm_ccall!(asm, rb_vm_check_match, EC, target, pattern, flag.into())
}

fn gen_array_extend(jit: &mut JITState, asm: &mut Assembler, function: &Function, left: Opnd, right: Opnd, state: &FrameState) {
    gen_prepare_non_leaf_call(jit, asm, function, state);
    asm_ccall!(asm, rb_ary_concat, left, right);
}

fn gen_load_pc(asm: &mut Assembler) -> Opnd {
    asm.load(Opnd::mem(64, CFP, RUBY_OFFSET_CFP_PC))
}

fn gen_load_ec() -> Opnd {
    EC
}

fn gen_load_sp() -> Opnd {
    SP
}

fn gen_load_self(asm: &mut Assembler) -> Opnd {
    asm.load(Opnd::mem(64, CFP, RUBY_OFFSET_CFP_SELF))
}

fn gen_load_field(asm: &mut Assembler, recv: Opnd, id: FieldName, offset: i32, num_bits: u8) -> Opnd {
    gen_incr_counter(asm, Counter::load_field_count);
    asm_comment!(asm, "Load field id={id} offset={offset}");
    let recv = asm.load_mem(recv);
    asm.load(Opnd::mem(num_bits, recv, offset))
}

fn gen_store_field(asm: &mut Assembler, recv: Opnd, id: FieldName, offset: i32, val: Opnd, num_bits: u8) {
    gen_incr_counter(asm, Counter::store_field_count);
    asm_comment!(asm, "Store field id={id} offset={offset}");
    let recv = asm.load_mem(recv);
    asm.store(Opnd::mem(num_bits, recv, offset), val);
}

fn gen_write_barrier(jit: &mut JITState, asm: &mut Assembler, recv: Opnd, val: Opnd, val_type: Type) {
    // See RB_OBJ_WRITE/rb_obj_write: it's just assignment and rb_obj_written().
    // rb_obj_written() does: if (!RB_SPECIAL_CONST_P(val)) { rb_gc_writebarrier(recv, val); }
    if !val_type.is_immediate() {
        asm_comment!(asm, "Write barrier");
        let recv = asm.load_mem(recv);

        // Create a result block that all paths converge to
        let hir_block_id = asm.current_block().hir_block_id;
        let rpo_idx = asm.current_block().rpo_index;
        let result_block = asm.new_block(hir_block_id, false, rpo_idx);
        let result_edge = Target::Block(Box::new(lir::BranchEdge { target: result_block, args: vec![] }));

        // If non-false immediate, don't fire write barrier
        asm.test(val, Opnd::UImm(RUBY_IMMEDIATE_MASK as u64));
        asm.jnz(jit, result_edge.clone());

        // If false, don't fire write barrier
        asm.cmp(val, Qfalse.into());
        asm.je(jit, result_edge.clone());

        unsafe extern "C" {
            fn rb_gc_zjit_writebarrier_required_offset() -> i32;
        }
        // The barrier is a no-op when the receiver is young (not RUBY_FL_PROMOTED),
        // not RUBY_FL_SHAREABLE, and the current Ractor's objspace is not
        // incremental-marking; see rb_gc_impl_writebarrier. A negative offset
        // means the GC has no such fast path. The word is per-objspace: compiled
        // code is shared across Ractors, so find the objspace through EC.
        let wb_offset = unsafe { rb_gc_zjit_writebarrier_required_offset() };
        if wb_offset >= 0 {
            let flags = asm.load(Opnd::mem(64, recv, RUBY_OFFSET_RBASIC_FLAGS));
            let old_or_shareable = asm.and(flags, Opnd::UImm((RUBY_FL_PROMOTED | RUBY_FL_SHAREABLE) as u64));
            let thread = asm.load(Opnd::mem(64, EC, RUBY_OFFSET_EC_THREAD_PTR));
            let ractor = asm.load(Opnd::mem(64, thread, RUBY_OFFSET_THREAD_RACTOR as i32));
            let objspace = asm.load(Opnd::mem(64, ractor, unsafe { rb_zjit_runtime_offsets.ractor_objspace }));
            let marking = asm.load(Opnd::mem(8, objspace, wb_offset));
            let marking = marking.with_num_bits(64);
            let marking = asm.and(marking, 0xFF.into());
            let needs_wb = asm.or(old_or_shareable, marking);
            asm.test(needs_wb, needs_wb);
            asm.jz(jit, result_edge.clone());
        }

        // Heap object; fire the write barrier
        asm_ccall!(asm, rb_gc_writebarrier, recv, val);
        asm.jmp(result_edge);

        // Join block
        asm.set_current_block(result_block);
        let label = jit.get_label(asm, result_block, hir_block_id);
        asm.write_label(label);
    }
}

/// Compile an interpreter entry block to be inserted into an ISEQ
fn gen_entry_prologue(asm: &mut Assembler) {
    asm_comment!(asm, "ZJIT entry trampoline");
    // Save the registers we'll use for CFP, EP, SP
    asm.frame_setup(lir::JIT_PRESERVED_REGS);

    // EC and CFP are passed as arguments
    asm.mov(EC, C_ARG_OPNDS[0]);
    asm.mov(CFP, C_ARG_OPNDS[1]);

    // Load the current SP from the CFP into REG_SP
    asm.mov(SP, Opnd::mem(64, CFP, RUBY_OFFSET_CFP_SP));
}

/// Compile a constant
fn gen_const_value(val: VALUE) -> lir::Opnd {
    // Just propagate the constant value and generate nothing
    Opnd::Value(val)
}

/// Compile Const::CPtr
fn gen_const_cptr(val: *const u8) -> lir::Opnd {
    Opnd::const_ptr(val)
}

fn gen_const_long(val: i64) -> lir::Opnd {
    Opnd::Imm(val)
}

fn gen_const_uint16(val: u16) -> lir::Opnd {
    Opnd::UImm(val as u64)
}

fn gen_const_uint32(val: u32) -> lir::Opnd {
    Opnd::UImm(val as u64)
}

fn gen_const_attr_index_t(val: attr_index_t) -> lir::Opnd {
    Opnd::UImm(val as u64)
}

/// Compile a basic block argument
fn gen_param(asm: &mut Assembler, _idx: usize) -> lir::Opnd {
    let vreg = asm.new_block_param(VALUE_BITS);
    asm.current_block().add_parameter(vreg);
    vreg
}

fn gen_trace_fallback(asm: &mut Assembler, reason: &str) {
    if !get_option!(trace_fallbacks) {
        return;
    }
    let reason_cstr = std::ffi::CString::new(reason.to_string())
        .unwrap_or_else(|_| std::ffi::CString::new("unknown").unwrap());
    let reason_ptr = reason_cstr.into_raw() as *const u8;
    use crate::state::rb_zjit_record_fallback_stack;
    asm_ccall!(asm, rb_zjit_record_fallback_stack, Opnd::const_ptr(reason_ptr));
}

fn gen_trace_send_fallback(asm: &mut Assembler, reason: &SendFallbackReason) {
    if !get_option!(trace_fallbacks) {
        return;
    }
    gen_trace_fallback(asm, &format!("{reason}"));
}

/// Compile a dynamic dispatch with block
fn gen_send(
    jit: &mut JITState,
    asm: &mut Assembler,
    function: &Function,
    cd: *const rb_call_data,
    blockiseq: IseqPtr,
    state: &FrameState,
    reason: SendFallbackReason,
) -> lir::Opnd {
    gen_incr_send_fallback_counter(asm, reason);
    gen_trace_send_fallback(asm, &reason);

    gen_prepare_fallback_call(jit, asm, function, state);
    asm_comment!(asm, "call #{} with dynamic dispatch", ruby_call_method_name(cd));
    unsafe extern "C" {
        fn rb_vm_send(ec: EcPtr, cfp: CfpPtr, cd: VALUE, blockiseq: IseqPtr) -> VALUE;
    }
    asm_ccall!(
        asm,
        rb_vm_send,
        EC, CFP, Opnd::const_ptr(cd), VALUE::from(blockiseq).into()
    )
}

/// Compile a dynamic dispatch with `...`
fn gen_send_forward(
    jit: &mut JITState,
    asm: &mut Assembler,
    function: &Function,
    cd: *const rb_call_data,
    blockiseq: IseqPtr,
    state: &FrameState,
    reason: SendFallbackReason,
) -> lir::Opnd {
    gen_incr_send_fallback_counter(asm, reason);
    gen_trace_send_fallback(asm, &reason);

    gen_prepare_fallback_call(jit, asm, function, state);

    asm_comment!(asm, "call #{} with dynamic dispatch", ruby_call_method_name(cd));
    unsafe extern "C" {
        fn rb_vm_sendforward(ec: EcPtr, cfp: CfpPtr, cd: VALUE, blockiseq: IseqPtr) -> VALUE;
    }
    asm_ccall!(
        asm,
        rb_vm_sendforward,
        EC, CFP, Opnd::const_ptr(cd), VALUE::from(blockiseq).into()
    )
}

/// Compile a dynamic dispatch without block
fn gen_send_without_block(
    jit: &mut JITState,
    asm: &mut Assembler,
    function: &Function,
    cd: *const rb_call_data,
    state: &FrameState,
    reason: SendFallbackReason,
) -> lir::Opnd {
    gen_incr_send_fallback_counter(asm, reason);
    gen_trace_send_fallback(asm, &reason);

    gen_prepare_fallback_call(jit, asm, function, state);
    asm_comment!(asm, "call #{} with dynamic dispatch", ruby_call_method_name(cd));
    unsafe extern "C" {
        fn rb_vm_opt_send_without_block(ec: EcPtr, cfp: CfpPtr, cd: VALUE) -> VALUE;
    }
    asm_ccall!(
        asm,
        rb_vm_opt_send_without_block,
        EC, CFP, Opnd::const_ptr(cd)
    )
}

/// Push an interpreter frame for an inlined callee. This is the same as the frame push
/// portion of gen_send_iseq_direct, but without the native call to the callee. Control
/// falls through to the next instruction (the inlined callee body).
fn gen_push_inline_frame(
    jit: &mut JITState,
    asm: &mut Assembler,
    function: &Function,
    cme: *const rb_callable_method_entry_t,
    iseq: IseqPtr,
    recv: Opnd,
    num_args: u16,
    state: &FrameState,
    exit_state: &FrameState,
    block: Option<lir::BlockHandler>,
    captured: Option<Opnd>,
) {
    gen_stack_overflow_check(jit, asm, function, state, exit_state);
    let local_size = unsafe { get_iseq_body_local_table_size(iseq) }.to_usize();

    // Save cfp->pc and cfp->sp for the caller frame.
    // Cannot use gen_prepare_non_leaf_call because we need special SP math.
    // An inlined block has no receiver on the stack.
    let stack_size = state.stack().len() - num_args.to_usize() - usize::from(captured.is_none());
    gen_write_jit_frame(asm, state);
    gen_save_sp(asm, stack_size);

    let block_handler = block.map(|bh| gen_block_handler_opnd(asm, bh));

    let callee_is_bmethod = !cme.is_null() && VM_METHOD_TYPE_BMETHOD == unsafe { get_cme_def_type(cme) };

    let (frame_type, specval) = if let Some(captured) = captured {
        // An inlined block, like vm_invoke_iseq_block_with_cref(): specval = VM_GUARDED_PREV_EP(captured->ep)
        let captured_ep = asm.load(Opnd::mem(64, captured, SIZEOF_VALUE_I32)); // captured->ep
        (VM_FRAME_MAGIC_BLOCK, asm.or(captured_ep, Opnd::Imm(0x1)))
    } else if callee_is_bmethod {
        // Extract EP from the Proc instance
        let procv = unsafe { rb_get_def_bmethod_proc((*cme).def) };
        let proc = unsafe { rb_jit_get_proc_ptr(procv) };
        let proc_block = unsafe { (*proc).block.as_ref() };
        let capture = unsafe { proc_block.as_.captured.as_ref() };
        let bmethod_frame_type = VM_FRAME_MAGIC_BLOCK | VM_FRAME_FLAG_BMETHOD | VM_FRAME_FLAG_LAMBDA;
        // Tag the captured EP like VM_GUARDED_PREV_EP() in vm_call_iseq_bmethod()
        let bmethod_specval = (capture.ep.addr() | 1).into();
        (bmethod_frame_type, bmethod_specval)
    } else {
        let specval = block_handler.unwrap_or_else(|| VM_BLOCK_HANDLER_NONE.into());
        (VM_FRAME_MAGIC_METHOD | VM_ENV_FLAG_LOCAL, specval)
    };

    gen_push_frame(asm, num_args.to_usize(), state, ControlFrame {
        recv,
        iseq: Some(iseq),
        cme,
        frame_type,
        specval,
        write_block_code: iseq_may_write_block_code(iseq),
        forwarded_argc: None, // `can_inline` rejects forwardable callees
    });

    // Publish the inlined callee's entry JITFrame before the inlined body runs.
    // Frame walking functions such as rb_profile_frames can inspect the new
    // CFP between this frame push and the first inlined gen_write_jit_frame, so
    // cfp->jit_return must already reference a valid JITFrame slot. Leaving it
    // stale or uninitialized is unsafe because CFP_ZJIT_FRAME has no independent
    // way to tell whether it points at a valid JITFrame slot.
    //
    // We install a pre-baked JITFrame for the callee's entry by writing its address into
    // the callee's own JITFrame slot and pointing the callee's cfp->jit_return at that
    // slot, matching the protocol established by gen_entry_point + gen_write_jit_frame.
    // The callee runs one level deeper than the caller, so it uses the slot for
    // `state.depth + 1` (state is the caller's FrameState). Giving each inlining depth a
    // distinct slot keeps the caller's and callee's cfp->jit_return from aliasing the same
    // native stack location, which would otherwise make rb_zjit_materialize_frames copy
    // one frame's PC/ISEQ into every aliased CFP on the chain. CFP_ZJIT_FRAME in zjit.h
    // reads the JITFrame via ((VALUE *)cfp->jit_return)[-1], so the field must be the
    // slot's address, not the JITFrame pointer itself. Once the inlined body runs its
    // first gen_write_jit_frame, that call overwrites the same slot with a JITFrame
    // carrying the current PC, just as the non-inlined path does.
    //
    // cfp->sp is left stale at frame push, matching the non-inlined gen_push_frame, which
    // also skips the cfp->sp write for ISEQ frames. The first gen_save_sp call inside the
    // inlined body (reached via gen_prepare_call_with_gc or gen_prepare_leaf_call_with_gc
    // before any GC-triggering operation) installs the correct value. Side-exits write
    // cfp->sp themselves via compile_exit_save_state in lir.rs before returning Qundef.
    fn cfp_opnd(offset: i32) -> Opnd {
        Opnd::mem(64, CFP, offset - (RUBY_SIZEOF_CONTROL_FRAME as i32))
    }
    let callee_depth = state.depth + 1;
    let callee_entry_pc = unsafe { rb_iseq_pc_at_idx(iseq, 0) };
    let callee_entry_frame = JITFrame::new_iseq(callee_entry_pc, iseq);
    asm_comment!(asm, "install entry JITFrame for inlined callee");
    asm.mov(Opnd::mem(64, NATIVE_BASE_PTR, jit_frame_slot_offset(callee_depth)), Opnd::const_ptr(callee_entry_frame));
    let callee_jit_return = cfp_jit_return_for_depth(asm, callee_depth);
    asm.mov(cfp_opnd(RUBY_OFFSET_CFP_JIT_RETURN), callee_jit_return);

    // The callee's hidden `kw_bits` local does not need a runtime store here:
    // SendDirect passes it as a constant argument. On a side exit out of
    // the inlined body, FrameState materialization writes the local back to
    // the callee frame.

    let sp_offset = (state.stack().len() + local_size - num_args.to_usize() + VM_ENV_DATA_SIZE.to_usize()) * SIZEOF_VALUE;
    asm_comment!(asm, "switch to inlined callee SP");
    asm.add_into(SP, sp_offset.into());
    if jit.needs_base_ptr_anchor {
        asm.mov(Opnd::mem(64, NATIVE_BASE_PTR, jit.base_ptr_slot_native_base_ptr_offset()), SP);
    }

    asm_comment!(asm, "switch to inlined callee CFP");
    asm.sub_into(CFP, RUBY_SIZEOF_CONTROL_FRAME.into());
    asm.store(Opnd::mem(64, EC, RUBY_OFFSET_EC_CFP), CFP);
}

/// Pop the interpreter frame for an inlined callee, restoring the caller's SP and CFP.
fn gen_pop_inline_frame(
    jit: &JITState,
    asm: &mut Assembler,
    iseq: IseqPtr,
    argc: usize,
    state: &FrameState,
) {
    let local_size = unsafe { get_iseq_body_local_table_size(iseq) }.to_usize();
    let sp_offset = (state.stack().len() + local_size - argc + VM_ENV_DATA_SIZE.to_usize()) * SIZEOF_VALUE;

    asm_comment!(asm, "restore caller SP after inline");
    asm.sub_into(SP, sp_offset.into());
    if jit.needs_base_ptr_anchor {
        asm.mov(Opnd::mem(64, NATIVE_BASE_PTR, jit.base_ptr_slot_native_base_ptr_offset()), SP);
    }

    asm_comment!(asm, "restore caller CFP after inline");
    asm.add_into(CFP, RUBY_SIZEOF_CONTROL_FRAME.into());
    asm.store(Opnd::mem(64, EC, RUBY_OFFSET_EC_CFP), CFP);
}

/// Compile a direct call to an ISEQ method.
/// If `block_handler` is provided, it's used as the specval for the new frame (for forwarding blocks).
/// Otherwise, `VM_BLOCK_HANDLER_NONE` is used.
fn gen_send_iseq_direct(
    cb: &mut CodeBlock,
    jit: &mut JITState,
    asm: &mut Assembler,
    function: &Function,
    cd: *const rb_call_data,
    cme: *const rb_callable_method_entry_t,
    iseq: IseqPtr,
    recv: Opnd,
    args: Vec<Opnd>,
    jit_entry_idx: u16,
    state: &FrameState,
    exit_state: &FrameState,
    block: Option<lir::BlockHandler>,
) -> lir::Opnd {
    gen_incr_counter(asm, Counter::iseq_optimized_send_count);

    // The ISEQ of `def foo(...)` takes only 1 parameter for the forwarded callinfo, but the callee
    // frame's local_size is increased by the callinfo's argc (see vm_call_iseq_forwardable()) to
    // keep the caller's arguments as part of the callee's extra locals.
    let forwarding = unsafe { rb_get_iseq_flags_forwardable(iseq) };
    let forwarded_argc = if forwarding { args.len() } else { 0 };
    // Bake the callinfo as a GC offset since a non-packed (`vm_ci_packed_p`) callinfo is a movable imemo_callinfo.
    let forwarded_ci = Opnd::Value(unsafe { (*cd).ci }.into());
    let local_size = unsafe { get_iseq_body_local_table_size(iseq) }.to_usize() + forwarded_argc;
    gen_stack_overflow_check(jit, asm, function, state, exit_state);

    // Save cfp->pc and cfp->sp for the caller frame
    // Can't use gen_prepare_non_leaf_call because we need special SP math.
    let stack_size = state.stack().len() - args.len() - 1; // -1 for receiver
    let stack_map = build_stack_map(jit, function, &state.with_stack_size(stack_size));
    let jit_frame = gen_write_jit_frame(asm, state);
    gen_save_sp(asm, stack_size);

    asm.stack_map(stack_map, jit_frame, state.depth);

    let block_handler = block.map(|bh| gen_block_handler_opnd(asm, bh));

    let callee_is_bmethod = VM_METHOD_TYPE_BMETHOD == unsafe { get_cme_def_type(cme) };

    let (frame_type, specval) = if callee_is_bmethod {
        // Extract EP from the Proc instance
        let procv = unsafe { rb_get_def_bmethod_proc((*cme).def) };
        let proc = unsafe { rb_jit_get_proc_ptr(procv) };
        let proc_block = unsafe { (*proc).block.as_ref() };
        let capture = unsafe { proc_block.as_.captured.as_ref() };
        let bmethod_frame_type = VM_FRAME_MAGIC_BLOCK | VM_FRAME_FLAG_BMETHOD | VM_FRAME_FLAG_LAMBDA;
        // Tag the captured EP like VM_GUARDED_PREV_EP() in vm_call_iseq_bmethod()
        let bmethod_specval = (capture.ep.addr() | 1).into();
        (bmethod_frame_type, bmethod_specval)
    } else {
        let specval = block_handler.unwrap_or_else(|| VM_BLOCK_HANDLER_NONE.into());
        (VM_FRAME_MAGIC_METHOD | VM_ENV_FLAG_LOCAL, specval)
    };

    // Set up the new frame
    // TODO: Lazily materialize caller frames on side exits or when needed
    gen_push_frame(asm, args.len(), state, ControlFrame {
        recv,
        iseq: Some(iseq),
        cme,
        frame_type,
        specval,
        write_block_code: iseq_may_write_block_code(iseq),
        forwarded_argc: Some(forwarded_argc),
    });

    // A forwardable callee reads its arguments out of the VM stack using memcpy on rb_vm_sendforward
    // (see vm_adjust_stack_forwarding()), so we write these stack slots before the call. The callinfo
    // goes into the `...` local, which sits directly above them.
    if forwarding {
        asm_comment!(asm, "copy forwarded arguments to callee frame");
        let locals_base = state.stack().len() - args.len();
        for (idx, &arg) in args.iter().enumerate() {
            asm.store(Opnd::mem(64, SP, ((locals_base + idx) * SIZEOF_VALUE) as i32), arg);
        }
        // The `...` local on top of the above argument is a method parameter of the callee, so
        // the callee will spill the callinfo passed as part of `c_args` into the `...` local.
    }

    asm_comment!(asm, "switch to new SP register");
    let sp_offset = (state.stack().len() + local_size - args.len() + VM_ENV_DATA_SIZE.to_usize()) * SIZEOF_VALUE;
    asm.add_into(SP, sp_offset.into());

    asm_comment!(asm, "switch to new CFP");
    asm.sub_into(CFP, RUBY_SIZEOF_CONTROL_FRAME.into()); // will be published at `ec->cfp` after callee's entrypoint

    let params = unsafe { iseq.params() };

    // For &block, the JIT entrypoint expects the block_handler as an argument
    // This HIR param is not actually used, things read from specval from the VM frame today.
    // TODO: Remove unused param from HIR, or pass specval through c_args.
    // See https://github.com/ruby/ruby/pull/15911#discussion_r2710544982
    let needs_block = params.flags.has_block();

    // Set up arguments
    let mut c_args = Vec::with_capacity({
        // This is a heuristic to avoid re-allocation, not necessary for correctness
        1 /* recv */ + args.len() + if needs_block { 1 } else { 0 }
    });
    c_args.push(recv);
    if forwarding {
        // The JIT entry of a forwardable ISEQ takes exactly one parameter, the `...` local.
        // The forwarded arguments were written to the VM stack slots above.
        c_args.push(forwarded_ci);
    } else {
        c_args.extend(&args);
    }
    if needs_block {
        if callee_is_bmethod {
            // For bmethods, specval is the captured EP, not the block handler.
            // The block param needs nil (no block) or a Proc value.
            assert!(block_handler.is_none(), "at the moment, HIR builder never emits a direct send for a to-bmethod send-with-literal-block");
            c_args.push(Qnil.into());
        } else {
            c_args.push(specval);
        }
    }

    // Make a method call. The target address will be rewritten once compiled.
    let call_argc = if forwarding { 1 } else { args.len() };
    let iseq_call = IseqCall::new(iseq, jit_entry_idx, call_argc.try_into().expect("checked in HIR"));
    let dummy_ptr = cb.get_write_ptr().raw_ptr(cb);
    jit.iseq_calls.push(iseq_call.clone());
    let ret = asm.ccall_with_iseq_call(dummy_ptr, c_args, &iseq_call);

    // If a callee side-exits, i.e. returns Qundef, propagate the return value to the caller.
    // The caller will side-exit the callee into the interpreter.
    // TODO: Let side exit code pop all JIT frames to optimize away this cmp + je.
    asm_comment!(asm, "side-exit if callee side-exits");
    asm.cmp(ret, Qundef.into());
    // Restore the C stack pointer on exit
    asm.je(jit, ZJITState::get_exit_trampoline().into());

    asm_comment!(asm, "restore SP register for the caller");
    asm.sub_into(SP, sp_offset.into());

    ret
}

/// Compile for invokeblock
fn gen_invokeblock(
    jit: &mut JITState,
    asm: &mut Assembler,
    function: &Function,
    cd: *const rb_call_data,
    state: &FrameState,
    reason: SendFallbackReason,
) -> lir::Opnd {
    gen_incr_send_fallback_counter(asm, reason);
    gen_trace_send_fallback(asm, &reason);

    gen_prepare_fallback_call(jit, asm, function, state);

    asm_comment!(asm, "call invokeblock");
    unsafe extern "C" {
        fn rb_vm_invokeblock(ec: EcPtr, cfp: CfpPtr, cd: VALUE) -> VALUE;
    }
    asm_ccall!(
        asm,
        rb_vm_invokeblock,
        EC, CFP, Opnd::const_ptr(cd)
    )
}

/// Compile invokeblock for IFUNC block handlers.
/// Calls rb_vm_yield_with_cfunc directly.
fn gen_invokeblock_ifunc(
    jit: &mut JITState,
    asm: &mut Assembler,
    function: &Function,
    cd: *const rb_call_data,
    block_handler: Opnd,
    args: Vec<Opnd>,
    state: &FrameState,
) -> lir::Opnd {
    let _ = cd; // cd is not needed for the direct call

    gen_prepare_fallback_call(jit, asm, function, state);

    // Push args to memory so we can pass argv pointer
    let argv_ptr = gen_push_opnds(jit, asm, &args);

    // Untag the block handler to get the captured block pointer
    // captured = block_handler & ~0x3
    asm_comment!(asm, "untag block handler to get captured block");
    let captured = asm.and(block_handler, Opnd::Imm(!0x3i64));

    asm_comment!(asm, "call rb_vm_yield_with_cfunc");
    unsafe extern "C" {
        fn rb_vm_yield_with_cfunc(
            ec: EcPtr,
            captured: VALUE,
            argc: i32,
            argv: *const VALUE,
        ) -> VALUE;
    }
    asm_ccall!(asm, rb_vm_yield_with_cfunc, EC, captured, (args.len() as i64).into(), argv_ptr)
}

fn gen_invokeproc(
    jit: &mut JITState,
    asm: &mut Assembler,
    function: &Function,
    recv: Opnd,
    args: Vec<Opnd>,
    state: &FrameState,
) -> lir::Opnd {
    gen_prepare_fallback_call(jit, asm, function, state);

    asm_comment!(asm, "call invokeproc");

    let argv_ptr = gen_push_opnds(jit, asm, &args);
    asm_ccall!(
        asm,
        rb_optimized_call,
        recv,
        EC,
        args.len().into(),
        argv_ptr,
        Opnd::Imm(0), // kw_splat
        VM_BLOCK_HANDLER_NONE.into()
    )
}

/// Compile `yield`. Inlines the block ISEQ frame like `invokeblock` instead of calling vm_yield.
/// The block handler is read from the enclosing frame's LEP (`level` hops up), guarded to be the
/// comptime-known ISEQ block, and its frame is pushed here before jumping to the block's JIT entry.
/// On a guard miss, side-exit and recompile. The HIR gate ensures the block is simple + lead-only
/// + non-throwing.
fn gen_invoke_block_iseq_direct(
    cb: &mut CodeBlock,
    jit: &mut JITState,
    asm: &mut Assembler,
    function: &Function,
    block_iseq: IseqPtr,
    captured: Opnd,
    args: Vec<Opnd>,
    state: &FrameState,
) -> lir::Opnd {
    gen_incr_counter(asm, Counter::block_iseq_direct_optimized_send_count);

    let local_size = unsafe { get_iseq_body_local_table_size(block_iseq) }.to_usize();
    gen_stack_overflow_check(jit, asm, function, state, state);

    // `captured` is the guarded `struct rb_captured_block *` (block handler with the ISEQ tag
    // masked off). The HIR builder loaded it from the LEP and guarded the tag + iseq identity.
    // TODO: During inlining, captured->self can be known. It should be put into HIR.
    let captured_self = asm.load(Opnd::mem(64, captured, 0)); // captured->self
    // TODO: During inlining, captured->ep can sometimes also be known.
    let captured_ep = asm.load(Opnd::mem(64, captured, SIZEOF_VALUE_I32)); // captured->ep
    // specval = VM_GUARDED_PREV_EP(captured->ep) = captured->ep | 0x01
    let specval = asm.or(captured_ep, Opnd::Imm(0x1));

    let stack_size = state.stack().len() - args.len();
    let stack_map = build_stack_map(jit, function, &state.with_stack_size(stack_size));
    let jit_frame = gen_write_jit_frame(asm, state);
    gen_save_sp(asm, stack_size);

    asm.stack_map(stack_map, jit_frame, state.depth);

    gen_push_frame(asm, args.len(), state, ControlFrame {
        recv: captured_self,
        iseq: Some(block_iseq),
        cme: std::ptr::null(),
        frame_type: VM_FRAME_MAGIC_BLOCK,
        specval,
        write_block_code: iseq_may_write_block_code(block_iseq),
        forwarded_argc: None, // `...` is not allowed in block arguments
    });

    asm_comment!(asm, "switch to new SP register");
    let sp_offset = (stack_size + local_size + VM_ENV_DATA_SIZE.to_usize()) * SIZEOF_VALUE;
    asm.add_into(SP, sp_offset.into());

    asm_comment!(asm, "switch to new CFP");
    asm.sub_into(CFP, RUBY_SIZEOF_CONTROL_FRAME.into()); // will be published at `ec->cfp` after callee's entrypoint

    // JIT-to-JIT convention: self as c_args[0], then positional args. The block is
    // gated to simple + lead-only + exact arity, so there are no optionals/kw/block.
    let mut c_args = Vec::with_capacity(1 + args.len());
    c_args.push(captured_self);
    c_args.extend(&args);

    let iseq_call = IseqCall::new(block_iseq, 0, args.len().try_into().expect("checked in HIR"));
    let dummy_ptr = cb.get_write_ptr().raw_ptr(cb);
    jit.iseq_calls.push(iseq_call.clone());
    let ret = asm.ccall_with_iseq_call(dummy_ptr, c_args, &iseq_call);

    // If the callee side-exits (returns Qundef), propagate to the caller.
    asm_comment!(asm, "side-exit if callee side-exits");
    asm.cmp(ret, Qundef.into());
    asm.je(jit, ZJITState::get_exit_trampoline().into());

    asm_comment!(asm, "restore SP register for the caller");
    asm.sub_into(SP, sp_offset.into());

    ret
}

/// Compile a dynamic dispatch for `super`
fn gen_invokesuper(
    jit: &mut JITState,
    asm: &mut Assembler,
    function: &Function,
    cd: *const rb_call_data,
    blockiseq: IseqPtr,
    state: &FrameState,
    reason: SendFallbackReason,
) -> lir::Opnd {
    gen_incr_send_fallback_counter(asm, reason);
    gen_trace_send_fallback(asm, &reason);

    gen_prepare_fallback_call(jit, asm, function, state);
    asm_comment!(asm, "call super with dynamic dispatch");
    unsafe extern "C" {
        fn rb_vm_invokesuper(ec: EcPtr, cfp: CfpPtr, cd: VALUE, blockiseq: IseqPtr) -> VALUE;
    }
    asm_ccall!(
        asm,
        rb_vm_invokesuper,
        EC, CFP, Opnd::const_ptr(cd), VALUE::from(blockiseq).into()
    )
}

/// Compile a dynamic dispatch for `super` with `...`
fn gen_invokesuperforward(
    jit: &mut JITState,
    asm: &mut Assembler,
    function: &Function,
    cd: *const rb_call_data,
    blockiseq: IseqPtr,
    state: &FrameState,
    reason: SendFallbackReason,
) -> lir::Opnd {
    gen_incr_send_fallback_counter(asm, reason);
    gen_trace_send_fallback(asm, &reason);

    gen_prepare_fallback_call(jit, asm, function, state);
    asm_comment!(asm, "call super with dynamic dispatch (forwarding)");
    unsafe extern "C" {
        fn rb_vm_invokesuperforward(ec: EcPtr, cfp: CfpPtr, cd: VALUE, blockiseq: IseqPtr) -> VALUE;
    }
    asm_ccall!(
        asm,
        rb_vm_invokesuperforward,
        EC, CFP, Opnd::const_ptr(cd), VALUE::from(blockiseq).into()
    )
}

const STR_INLINE_STORE_MAX_BYTES: usize = 128;

/// Compile a string resurrection
fn gen_string_copy(jit: &mut JITState, asm: &mut Assembler, function: &Function, val_id: InsnId, recv: Opnd, chilled: bool, state: &FrameState) -> Opnd {
    // TODO: split rb_ec_str_resurrect into separate functions
    gen_prepare_leaf_call_with_gc(asm, state);

    let Some(src) = function.type_of(val_id).ruby_object() else {
        return asm_ccall!(asm, rb_ec_str_resurrect, EC, recv, (chilled as i64).into());
    };

    let slow_path = |asm: &mut Assembler| asm_ccall!(asm, rb_ec_str_resurrect, EC, Opnd::Value(src), (chilled as i64).into());

    let mut alloc_size: usize = 0;
    let mut flags: VALUE = VALUE(0);
    let mut len: c_long = 0;
    let mut byte_size: usize = 0;
    let has_fastpath = unsafe {
        rb_zjit_str_resurrect_fastpath(src, chilled, &mut alloc_size, &mut flags, &mut len, &mut byte_size)
    };
    if !has_fastpath {
        return slow_path(asm);
    }

    let full_flags = flags.as_u64();
    let klass = unsafe { rb_cString };

    // Because inline stores are 8 bytes, storing large embedded strings would
    // generate a large number of stores (!125 for a string in the 1024b size
    // pool). Here we choose an arbitrary threshold (128 bytes, or 16 stores),
    // above which we'll emit a C call to memcpy instead of multiple stores.
    if byte_size > STR_INLINE_STORE_MAX_BYTES {
        return gc_fastpath::gc_fastpath_new_obj(jit, asm, function, state, alloc_size, full_flags, klass,
            |asm, obj| {
                asm.store(Opnd::mem(VALUE_BITS, obj, RUBY_OFFSET_RSTRING_LEN), Opnd::Imm(len));
                let src_obj = asm.load(Opnd::Value(src));
                let src_ptr = asm.lea(Opnd::mem(64, src_obj, RUBY_OFFSET_RSTRING_AS_ARY));
                let dst_ptr = asm.lea(Opnd::mem(64, obj, RUBY_OFFSET_RSTRING_AS_ARY));
                asm.ccall(memcpy as *const u8, vec![dst_ptr, src_ptr, Opnd::UImm(byte_size as u64)]);
            },
            slow_path);
    }

    // Pre-process string data into 8 byte chunks and take care of padding
    // outside the loop, so we can keep the complexity out of the fast path
    // loop.
    let padded_size = byte_size.next_multiple_of(8);
    let Some(src_bytes) = (unsafe { src.as_rstring_byte_slice() }) else {
        return slow_path(asm);
    };
    debug_assert_eq!(src_bytes.len(), len as usize);
    let mut string_bytes = vec![0u8; padded_size];
    string_bytes[..src_bytes.len()].copy_from_slice(src_bytes);

    gc_fastpath::gc_fastpath_new_obj(jit, asm, function, state, alloc_size, full_flags, klass,
        |asm, obj| {
            asm.store(Opnd::mem(VALUE_BITS, obj, RUBY_OFFSET_RSTRING_LEN), Opnd::Imm(len));
            for (i, chunk) in string_bytes.chunks_exact(8).enumerate() {
                let word = u64::from_le_bytes(chunk.try_into().unwrap());
                let offset = RUBY_OFFSET_RSTRING_AS_ARY + (i as i32) * 8;
                asm.store(Opnd::mem(64, obj, offset), Opnd::UImm(word));
            }
        },
        slow_path)
}

unsafe extern "C" {
    fn memcpy(dst: *mut c_void, src: *const c_void, n: usize) -> *mut c_void;
}


/// Codegen for Regexp#match?(str) and String#match?(regexp) without a frame.
fn gen_regexp_match_p(
    jit: &mut JITState,
    asm: &mut Assembler,
    function: &Function,
    regexp: Opnd,
    string: Opnd,
    state: &FrameState,
) -> Opnd {
    gen_prepare_non_leaf_call(jit, asm, function, state);
    asm_ccall!(asm, rb_reg_match_p, regexp, string, Opnd::Imm(0))
}

fn gen_string_equal(jit: &mut JITState, asm: &mut Assembler, left: Opnd, right: Opnd) -> lir::Opnd {
    let hir_block_id = asm.current_block().hir_block_id;
    let rpo_idx = asm.current_block().rpo_index;
    let slow_block = asm.new_block(hir_block_id, false, rpo_idx);
    let done_block = asm.new_block(hir_block_id, false, rpo_idx);
    let done_edge = |val| Target::Block(Box::new(lir::BranchEdge { target: done_block, args: vec![val] }));

    asm_comment!(asm, "String#== identity & length fast path");
    let left_val = asm.load_mem(left);
    let right_val = asm.load_mem(right);
    asm.cmp(left_val, right_val);
    asm.je(jit, done_edge(Qtrue.into()));

    let left_len = asm.load(Opnd::mem(VALUE_BITS, left_val, RUBY_OFFSET_RSTRING_LEN));
    let right_len = asm.load(Opnd::mem(VALUE_BITS, right_val, RUBY_OFFSET_RSTRING_LEN));
    asm.cmp(left_len, right_len);
    asm.jne(jit, done_edge(Qfalse.into()));
    asm.jmp(Target::Block(Box::new(lir::BranchEdge { target: slow_block, args: vec![] })));

    asm.set_current_block(slow_block);
    let label = jit.get_label(asm, slow_block, hir_block_id);
    asm.write_label(label);
    let slow_val = asm_ccall!(asm, rb_yarv_str_eql_internal, left_val, right_val);
    asm.jmp(done_edge(slow_val));

    asm.set_current_block(done_block);
    let label = jit.get_label(asm, done_block, hir_block_id);
    asm.write_label(label);
    let result = asm.new_block_param(VALUE_BITS);
    asm.current_block().add_parameter(result);
    result
}

/// Compile an array duplication instruction
fn gen_array_dup(
    jit: &mut JITState,
    asm: &mut Assembler,
    function: &Function,
    val_id: InsnId,
    val: lir::Opnd,
    state: &FrameState,
) -> lir::Opnd {
    // duparray resurrects a frozen literal array baked into the ISEQ, so its elements are known
    // here. When the resurrected copy would be embedded, bump-allocate it inline and store the
    // elements directly; the fresh object is young and white, so those writes need no write
    // barrier (elements may be heap objects).
    if let Some(src) = function.type_of(val_id).ruby_object() {
        let mut alloc_size: usize = 0;
        let mut flags = VALUE(0);
        let mut len: std::os::raw::c_long = 0;
        if unsafe { rb_zjit_array_dup_can_fastpath(src, &mut alloc_size, &mut flags, &mut len) } {
            let klass = unsafe { rb_cArray };
            return gc_fastpath::gc_fastpath_new_obj(jit, asm, function, state, alloc_size, flags.into(), klass, |asm, obj| {
                for i in 0..len {
                    let elem = unsafe { rb_ary_entry(src, i) };
                    let offset = RUBY_OFFSET_RARRAY_AS_ARY + (i as i32) * SIZEOF_VALUE_I32;
                    asm.store(Opnd::mem(VALUE_BITS, obj, offset), Opnd::Value(elem));
                }
            },
            |asm| {
                gen_prepare_leaf_call_with_gc(asm, state);
                asm_ccall!(asm, rb_ary_resurrect, val)
            });
        }
    }

    gen_prepare_leaf_call_with_gc(asm, state);
    asm_ccall!(asm, rb_ary_resurrect, val)
}

/// Compile a new array instruction
fn gen_new_array(
    jit: &mut JITState,
    asm: &mut Assembler,
    function: &Function,
    elements: Vec<Opnd>,
    state: &FrameState,
) -> lir::Opnd {
    let num: c_long = elements.len().try_into().expect("Unable to fit length of elements into c_long");

    let mut alloc_size: usize = 0;
    let mut flags = VALUE(0);
    let mut argv = Opnd::UImm(0);
    // NOTE: we can't use gen_push_opnds in slow path because jit var can't be borrowed properly
    if elements.len() > 0 {
        argv = asm.alloc_stack(jit, elements.len());
    }
    // When the new array would be embedded, bump-allocate it inline and initialize the elements
    // directly. The fresh object is young and white, so those writes need no write barriers.
    if unsafe { rb_zjit_array_new_can_fastpath(num, &mut alloc_size, &mut flags) } {
        let klass = unsafe { rb_cArray };
        return gc_fastpath::gc_fastpath_new_obj(jit, asm, function, state, alloc_size, flags.into(), klass,
            |asm, ary| {
                for (i, &elem) in elements.iter().enumerate() {
                    let offset = RUBY_OFFSET_RARRAY_AS_ARY + (i as i32) * SIZEOF_VALUE_I32;
                    asm.store(Opnd::mem(VALUE_BITS, ary, offset), elem);
                }
            },
            |asm| {
                gen_prepare_leaf_call_with_gc(asm, state);
                if elements.len() > 0 {
                    gen_write_operands(asm, &elements, argv);
                }
                asm_ccall!(asm, rb_ec_ary_new_from_values, EC, num.into(), argv)
            });
    }

    gen_prepare_leaf_call_with_gc(asm, state);
    if elements.len() > 0 {
        gen_write_operands(asm, &elements, argv);
    }
    asm_ccall!(asm, rb_ec_ary_new_from_values, EC, num.into(), argv)
}

/// Adjust potentially-negative index by the given length, returning the adjusted index. If still negative,
/// return a negative number, which indicates the index is still out-of-bounds.
fn gen_adjust_bounds(asm: &mut Assembler, index: Opnd, length: Opnd) -> lir::Opnd {
    let adjusted = asm.add(index, length);
    asm.test(index, index);
    asm.csel_l(adjusted, index)
}

/// Compile array access (`array[index]`)
fn gen_array_aref(
    asm: &mut Assembler,
    array: Opnd,
    index: Opnd,
) -> lir::Opnd {
    let unboxed_idx = asm.load_mem(index);
    let array = asm.load_mem(array);
    let array_ptr = gen_array_ptr(asm, array);
    let elem_offset = asm.lshift(unboxed_idx, Opnd::UImm(SIZEOF_VALUE.trailing_zeros() as u64));
    let elem_ptr = asm.add(array_ptr, elem_offset);
    asm.load(Opnd::mem(VALUE_BITS, elem_ptr, 0))
}

/// Compile checked array access (`array[index]`). If index is out-of-bounds, return `nil`.
fn gen_array_aref_checked(
    jit: &mut JITState,
    asm: &mut Assembler,
    array: Opnd,
    index: Opnd,
    length: Opnd,
) -> lir::Opnd {
    let hir_block_id = asm.current_block().hir_block_id;
    let rpo_idx = asm.current_block().rpo_index;
    let in_bounds_block = asm.new_block(hir_block_id, false, rpo_idx);
    let result_block = asm.new_block(hir_block_id, false, rpo_idx);
    let in_bounds_edge = Target::Block(Box::new(lir::BranchEdge {
        target: in_bounds_block,
        args: vec![],
    }));
    let result_edge = |value| Target::Block(Box::new(lir::BranchEdge {
        target: result_block,
        args: vec![value],
    }));

    let unboxed_idx = asm.load_mem(index);
    let length = asm.load_mem(length);
    // An unsigned comparison also treats negative indices as out of bounds.
    asm.cmp(unboxed_idx, length);
    asm.jb(in_bounds_edge);
    asm.jmp(result_edge(Qnil.into()));

    asm.set_current_block(in_bounds_block);
    let label = jit.get_label(asm, in_bounds_block, hir_block_id);
    asm.write_label(label);
    let array = asm.load_mem(array);
    let array_ptr = gen_array_ptr(asm, array);
    // Multiply the index by the size of a VALUE.
    let elem_offset = asm.lshift(unboxed_idx, Opnd::UImm(SIZEOF_VALUE.trailing_zeros() as u64));
    let elem_ptr = asm.add(array_ptr, elem_offset);
    let value = asm.load(Opnd::mem(VALUE_BITS, elem_ptr, 0));
    asm.jmp(result_edge(value));

    asm.set_current_block(result_block);
    let label = jit.get_label(asm, result_block, hir_block_id);
    asm.write_label(label);
    let result = asm.new_block_param(VALUE_BITS);
    asm.current_block().add_parameter(result);
    result
}

fn gen_array_aset(
    asm: &mut Assembler,
    array: Opnd,
    index: Opnd,
    val: Opnd,
) {
    let unboxed_idx = asm.load_mem(index);
    let array = asm.load_mem(array);
    let array_ptr = gen_array_ptr(asm, array);
    let elem_offset = asm.lshift(unboxed_idx, Opnd::UImm(SIZEOF_VALUE.trailing_zeros() as u64));
    let elem_ptr = asm.add(array_ptr, elem_offset);
    asm.store(Opnd::mem(VALUE_BITS, elem_ptr, 0), val);
}

fn gen_array_store(jit: &mut JITState, asm: &mut Assembler, function: &Function, array: Opnd, index: Opnd, val: Opnd, val_type: Type, state: &FrameState) {
    let hir_block_id = asm.current_block().hir_block_id;
    let rpo_idx = asm.current_block().rpo_index;
    let slow_block = asm.new_block(hir_block_id, false, rpo_idx);
    let result_block = asm.new_block(hir_block_id, false, rpo_idx);
    let slow_edge = || Target::Block(Box::new(lir::BranchEdge { target: slow_block, args: vec![] }));
    let result_edge = || Target::Block(Box::new(lir::BranchEdge { target: result_block, args: vec![] }));

    // Store in place if the array is neither frozen nor shared and 0 <= index < length.
    let array = asm.load_mem(array);
    let index = asm.load_mem(index);
    let flags = Opnd::mem(VALUE_BITS, array, RUBY_OFFSET_RBASIC_FLAGS);
    asm.test(flags, Opnd::UImm((RUBY_FL_FREEZE | RUBY_ELTS_SHARED) as u64));
    asm.jnz(jit, slow_edge());
    let length = gen_array_length(asm, array);
    // An unsigned comparison also sends negative indices to the slow path.
    asm.cmp(length, index);
    asm.jbe(jit, slow_edge());
    gen_array_aset(asm, array, index, val);
    gen_write_barrier(jit, asm, array, val, val_type);
    asm.jmp(result_edge());

    asm.set_current_block(slow_block);
    let label = jit.get_label(asm, slow_block, hir_block_id);
    asm.write_label(label);
    // rb_ary_store can raise (IndexError, FrozenError) and allocate when growing the array.
    gen_prepare_non_leaf_call(jit, asm, function, state);
    asm_ccall!(asm, rb_ary_store, array, index, val);
    asm.jmp(result_edge());

    asm.set_current_block(result_block);
    let label = jit.get_label(asm, result_block, hir_block_id);
    asm.write_label(label);
}

fn gen_array_pop(asm: &mut Assembler, array: Opnd, state: &FrameState) -> lir::Opnd {
    gen_prepare_leaf_call_with_gc(asm, state);
    asm_ccall!(asm, rb_ary_pop, array)
}

fn gen_array_shift(asm: &mut Assembler, array: Opnd, state: &FrameState) -> lir::Opnd {
    gen_prepare_leaf_call_with_gc(asm, state);
    asm_ccall!(asm, rb_ary_shift, array)
}

fn gen_array_length(asm: &mut Assembler, array: Opnd) -> lir::Opnd {
    let array = asm.load_mem(array);
    let flags = Opnd::mem(VALUE_BITS, array, RUBY_OFFSET_RBASIC_FLAGS);
    let embedded_len = asm.and(flags, (RARRAY_EMBED_LEN_MASK as u64).into());
    let embedded_len = asm.rshift(embedded_len, (RARRAY_EMBED_LEN_SHIFT as u64).into());
    // cmov between the embedded length and heap length depending on the embed flag
    asm.test(flags, (RARRAY_EMBED_FLAG as u64).into());
    let heap_len = Opnd::mem(c_long::BITS as u8, array, RUBY_OFFSET_RARRAY_AS_HEAP_LEN);
    asm.csel_nz(embedded_len, heap_len)
}

fn gen_array_ptr(asm: &mut Assembler, array: Opnd) -> lir::Opnd {
    let flags = Opnd::mem(VALUE_BITS, array, RUBY_OFFSET_RBASIC_FLAGS);
    asm.test(flags, (RARRAY_EMBED_FLAG as u64).into());
    let heap_ptr = Opnd::mem(usize::BITS as u8, array, RUBY_OFFSET_RARRAY_AS_HEAP_PTR);
    let embedded_ptr = asm.lea(Opnd::mem(VALUE_BITS, array, RUBY_OFFSET_RARRAY_AS_ARY));
    asm.csel_nz(embedded_ptr, heap_ptr)
}

/// Compile opt_newarray_hash - create a hash from array elements
fn gen_opt_newarray_hash(
    jit: &JITState,
    asm: &mut Assembler,
    function: &Function,
    elements: Vec<Opnd>,
    state: &FrameState,
) -> lir::Opnd {
    // `Array#hash` will hash the elements of the array.
    gen_prepare_fallback_call(jit, asm, function, state);

    let array_len: c_long = elements.len().try_into().expect("Unable to fit length of elements into c_long");

    // After gen_prepare_non_leaf_call, the elements are spilled to the Ruby stack.
    // Get a pointer to the first element on the Ruby stack.
    let stack_bottom = state.stack().len() - elements.len();
    let elements_ptr = asm.lea(Opnd::mem(64, SP, stack_bottom as i32 * SIZEOF_VALUE_I32));

    unsafe extern "C" {
        fn rb_vm_opt_newarray_hash(ec: EcPtr, array_len: u32, elts: *const VALUE) -> VALUE;
    }

    asm.ccall(
        rb_vm_opt_newarray_hash as *const u8,
        vec![EC, (array_len as u32).into(), elements_ptr],
    )
}

/// Compile ArrayMax - find the maximum element among array elements
fn gen_array_max(
    jit: &JITState,
    asm: &mut Assembler,
    function: &Function,
    elements: Vec<Opnd>,
    state: &FrameState,
) -> lir::Opnd {
    gen_prepare_fallback_call(jit, asm, function, state);

    let array_len: u32 = elements.len().try_into().expect("Unable to fit length of elements into u32");

    // After gen_prepare_non_leaf_call, the elements are spilled to the Ruby stack.
    // Get a pointer to the first element on the Ruby stack.
    let stack_bottom = state.stack().len() - elements.len();
    let elements_ptr = asm.lea(Opnd::mem(VALUE_BITS, SP, stack_bottom as i32 * SIZEOF_VALUE_I32));

    unsafe extern "C" {
        fn rb_vm_opt_newarray_max(ec: EcPtr, num: u32, elts: *const VALUE) -> VALUE;
    }

    asm.ccall(
        rb_vm_opt_newarray_max as *const u8,
        vec![EC, array_len.into(), elements_ptr],
    )
}

/// Find the minimum element among array elements
fn gen_array_min(
    jit: &JITState,
    asm: &mut Assembler,
    function: &Function,
    elements: Vec<Opnd>,
    state: &FrameState,
) -> lir::Opnd {
    gen_prepare_fallback_call(jit, asm, function, state);

    let array_len: u32 = elements.len().try_into().expect("Unable to fit length of elements into u32");

    // After gen_prepare_non_leaf_call, the elements are spilled to the Ruby stack.
    // Get a pointer to the first element on the Ruby stack.
    let stack_bottom = state.stack().len() - elements.len();
    let elements_ptr = asm.lea(Opnd::mem(VALUE_BITS, SP, stack_bottom as i32 * SIZEOF_VALUE_I32));

    unsafe extern "C" {
        fn rb_vm_opt_newarray_min(ec: EcPtr, num: u32, elts: *const VALUE) -> VALUE;
    }

    asm.ccall(
        rb_vm_opt_newarray_min as *const u8,
        vec![EC, array_len.into(), elements_ptr],
    )
}

fn gen_array_include(
    jit: &JITState,
    asm: &mut Assembler,
    function: &Function,
    elements: Vec<Opnd>,
    target: Opnd,
    state: &FrameState,
) -> lir::Opnd {
    gen_prepare_fallback_call(jit, asm, function, state);

    let array_len: c_long = elements.len().try_into().expect("Unable to fit length of elements into c_long");

    // After gen_prepare_non_leaf_call, the elements are spilled to the Ruby stack.
    // The elements are at the bottom of the virtual stack, followed by the target.
    // Get a pointer to the first element on the Ruby stack.
    let stack_bottom = state.stack().len() - elements.len() - 1;
    let elements_ptr = asm.lea(Opnd::mem(64, SP, stack_bottom as i32 * SIZEOF_VALUE_I32));

    unsafe extern "C" {
        fn rb_vm_opt_newarray_include_p(ec: EcPtr, num: c_long, elts: *const VALUE, target: VALUE) -> VALUE;
    }
    asm_ccall!(
        asm,
        rb_vm_opt_newarray_include_p,
        EC, array_len.into(), elements_ptr, target
    )
}

fn gen_array_pack_buffer(
    jit: &JITState,
    asm: &mut Assembler,
    function: &Function,
    elements: Vec<Opnd>,
    fmt: Opnd,
    buffer: Option<Opnd>,
    state: &FrameState,
) -> lir::Opnd {
    gen_prepare_fallback_call(jit, asm, function, state);

    let array_len: c_long = elements.len().try_into().expect("Unable to fit length of elements into c_long");

    // After gen_prepare_non_leaf_call, the elements are spilled to the Ruby stack.
    // The elements are at the bottom of the virtual stack, followed by the fmt, and optionally the buffer.
    // Get a pointer to the first element on the Ruby stack.
    let stack_bottom = if buffer.is_some() {
        state.stack().len() - elements.len() - 2
    } else {
        state.stack().len() - elements.len() - 1
    };
    let elements_ptr = asm.lea(Opnd::mem(64, SP, stack_bottom as i32 * SIZEOF_VALUE_I32));

    unsafe extern "C" {
        fn rb_vm_opt_newarray_pack_buffer(ec: EcPtr, num: c_long, elts: *const VALUE, fmt: VALUE, buffer: VALUE) -> VALUE;
    }
    asm_ccall!(
        asm,
        rb_vm_opt_newarray_pack_buffer,
        EC, array_len.into(), elements_ptr, fmt, buffer.unwrap_or_else(|| Qundef.into())
    )
}

fn gen_dup_array_include(
    jit: &JITState,
    asm: &mut Assembler,
    function: &Function,
    ary: VALUE,
    target: Opnd,
    state: &FrameState,
) -> lir::Opnd {
    gen_prepare_non_leaf_call(jit, asm, function, state);

    unsafe extern "C" {
        fn rb_vm_opt_duparray_include_p(ec: EcPtr, ary: VALUE, target: VALUE) -> VALUE;
    }
    asm_ccall!(
        asm,
        rb_vm_opt_duparray_include_p,
        EC, ary.into(), target
    )
}

fn gen_is_a(jit: &mut JITState, asm: &mut Assembler, obj: Opnd, class: Opnd) -> lir::Opnd {
    // nil, true, and false are the only instances of their classes.
    let special_const = match class {
        Opnd::Value(value) if value == unsafe { rb_cNilClass } => Some((Qnil, "nil")),
        Opnd::Value(value) if value == unsafe { rb_cTrueClass } => Some((Qtrue, "true")),
        Opnd::Value(value) if value == unsafe { rb_cFalseClass } => Some((Qfalse, "false")),
        _ => None
    };
    if let Some((special_const, name)) = special_const {
        asm_comment!(asm, "IsA by matching {name}");
        let val = asm.load_mem(obj);
        asm.cmp(val, special_const.into());
        return asm.csel_e(Qtrue.into(), Qfalse.into());
    }

    // Instances of these classes are the immediates of the type, if any, and heap objects of the builtin type.
    let (immediate, builtin_type) = match class {
        Opnd::Value(value) if value == unsafe { rb_cString } => (None, Some(RUBY_T_STRING)),
        Opnd::Value(value) if value == unsafe { rb_cArray } => (None, Some(RUBY_T_ARRAY)),
        Opnd::Value(value) if value == unsafe { rb_cHash } => (None, Some(RUBY_T_HASH)),
        Opnd::Value(value) if value == unsafe { rb_cInteger } => (Some(types::Fixnum), Some(RUBY_T_BIGNUM)),
        Opnd::Value(value) if value == unsafe { rb_cFloat } => (Some(types::Flonum), Some(RUBY_T_FLOAT)),
        Opnd::Value(value) if value == unsafe { rb_cSymbol } => (Some(types::StaticSymbol), Some(RUBY_T_SYMBOL)),
        _ => (None, None)
    };

    if let Some(builtin_type) = builtin_type {
        asm_comment!(asm, "IsA by matching builtin type");
        let hir_block_id = asm.current_block().hir_block_id;
        let rpo_idx = asm.current_block().rpo_index;

        // Create a result block that all paths converge to
        let result_block = asm.new_block(hir_block_id, false, rpo_idx);
        let result_edge = |v| Target::Block(Box::new(lir::BranchEdge {
            target: result_block,
            args: vec![v],
        }));

        let val = asm.load_mem(obj);

        // Same checks as gen_guard_type
        if let Some(immediate) = immediate {
            if immediate.is_subtype(types::Fixnum) {
                asm.test(val, Opnd::UImm(RUBY_FIXNUM_FLAG as u64));
                asm.jnz(jit, result_edge(Qtrue.into()));
            } else if immediate.is_subtype(types::Flonum) {
                let masked = asm.and(val, Opnd::UImm(RUBY_FLONUM_MASK as u64));
                asm.cmp(masked, Opnd::UImm(RUBY_FLONUM_FLAG as u64));
                asm.je(jit, result_edge(Qtrue.into()));
            } else {
                asm.cmp(val.with_num_bits(8), Opnd::UImm(RUBY_SYMBOL_FLAG as u64));
                asm.je(jit, result_edge(Qtrue.into()));
            }
        }

        // Other immediates -> definitely not the class
        asm.test(val, Opnd::UImm(RUBY_IMMEDIATE_MASK as u64));
        asm.jnz(jit, result_edge(Qfalse.into()));

        // Qfalse -> definitely not the class
        asm.cmp(val, Qfalse.into());
        asm.je(jit, result_edge(Qfalse.into()));

        // Heap object -> check builtin type
        let flags = asm.load(Opnd::mem(VALUE_BITS, val, RUBY_OFFSET_RBASIC_FLAGS));
        let obj_builtin_type = asm.and(flags, Opnd::UImm(RUBY_T_MASK as u64));
        asm.cmp(obj_builtin_type, Opnd::UImm(builtin_type as u64));
        let result = asm.csel_e(Qtrue.into(), Qfalse.into());
        asm.jmp(result_edge(result));

        // Result block -- receives the value via block parameter (phi node)
        asm.set_current_block(result_block);
        let label = jit.get_label(asm, result_block, hir_block_id);
        asm.write_label(label);
        let param = asm.new_block_param(VALUE_BITS);
        asm.current_block().add_parameter(param);
        param
    } else if let Opnd::Value(target_class) = class {
        if !target_class.special_const_p() && target_class.builtin_type() == RUBY_T_CLASS {
            // Any constant T_CLASS can be checked inline using RCLASS_SUPERCLASSES[depth] == target_class.
            // BasicObject matches every Ruby value; Object matches all immediates plus heap objects
            // inheriting from Object; Numeric is left to rb_obj_is_kind_of (Fixnum/Flonum + Bignum/etc.);
            // all other non-immediate classes (Struct, Time, user classes, etc.) never match immediates.
            if target_class == unsafe { rb_cBasicObject } {
                return Qtrue.into();
            }
            let is_object = target_class == unsafe { rb_cObject };
            let is_numeric = target_class == unsafe { rb_cNumeric };
            if !is_numeric {
                asm_comment!(asm, "IsA by superclass table {}", get_class_name(target_class));
                let hir_block_id = asm.current_block().hir_block_id;
                let rpo_idx = asm.current_block().rpo_index;
                let result_block = asm.new_block(hir_block_id, false, rpo_idx);
                let result_edge = |v| Target::Block(Box::new(lir::BranchEdge {
                    target: result_block,
                    args: vec![v],
                }));

                let val = asm.load_mem(obj);
                let imm_result: Opnd = if is_object { Qtrue.into() } else { Qfalse.into() };
                asm.test(val, Opnd::UImm(RUBY_IMMEDIATE_MASK as u64));
                asm.jnz(jit, result_edge(imm_result));
                asm.cmp(val, Qfalse.into());
                asm.je(jit, result_edge(imm_result));

                // Heap object: load CLASS_OF(obj)
                let cl = asm.load(Opnd::mem(VALUE_BITS, val, RUBY_OFFSET_RBASIC_KLASS));
                let target_val = asm.load(Opnd::Value(target_class));
                asm.cmp(cl, target_val);
                asm.je(jit, result_edge(Qtrue.into()));

                // class_search_class_ancestor(cl, target_class)
                let target_depth = unsafe { rb_zjit_class_superclass_depth(target_class) };
                let depth_offset = unsafe { rb_zjit_runtime_offsets.rclass_superclass_depth };
                let superclasses_offset = unsafe { rb_zjit_runtime_offsets.rclass_superclasses };
                let cl_depth = asm.load(Opnd::mem(16, cl, depth_offset));
                asm.cmp(cl_depth, Opnd::UImm(target_depth as u64));
                asm.jbe(jit, result_edge(Qfalse.into()));

                let superclasses = asm.load(Opnd::mem(VALUE_BITS, cl, superclasses_offset));
                let ancestor = asm.load(Opnd::mem(VALUE_BITS, superclasses, (target_depth as i32) * SIZEOF_VALUE_I32));
                asm.cmp(ancestor, target_val);
                let result = asm.csel_e(Qtrue.into(), Qfalse.into());
                asm.jmp(result_edge(result));

                asm.set_current_block(result_block);
                let label = jit.get_label(asm, result_block, hir_block_id);
                asm.write_label(label);
                let param = asm.new_block_param(VALUE_BITS);
                asm.current_block().add_parameter(param);
                return param;
            }
        }
        asm_ccall!(asm, rb_obj_is_kind_of, obj, class)
    } else {
        asm_ccall!(asm, rb_obj_is_kind_of, obj, class)
    }
}

/// Compile `rb_obj_is_instance_of(obj, class)` for a constant Class: `rb_obj_class(obj) == class`.
fn gen_is_instance_of(jit: &mut JITState, asm: &mut Assembler, obj: Opnd, class: VALUE) -> lir::Opnd {
    // rb_obj_class() skips singleton classes, so it never returns one.
    if class.is_singleton_class() {
        return Qfalse.into();
    }

    asm_comment!(asm, "IsInstanceOf {}", get_class_name(class));
    let val = asm.load_mem(obj);

    // These classes have no instances other than the special constant.
    if let Some(special_const) = [(unsafe { rb_cNilClass }, Qnil), (unsafe { rb_cTrueClass }, Qtrue), (unsafe { rb_cFalseClass }, Qfalse)]
        .into_iter().find_map(|(special_class, special_const)| (special_class == class).then_some(special_const)) {
        asm.cmp(val, special_const.into());
        return asm.csel_e(Qtrue.into(), Qfalse.into());
    }

    let hir_block_id = asm.current_block().hir_block_id;
    let rpo_idx = asm.current_block().rpo_index;
    let heap_block = asm.new_block(hir_block_id, false, rpo_idx);
    let singleton_block = asm.new_block(hir_block_id, false, rpo_idx);
    let result_block = asm.new_block(hir_block_id, false, rpo_idx);
    let heap_edge = || Target::Block(Box::new(lir::BranchEdge { target: heap_block, args: vec![] }));
    let result_edge = |v: Opnd| Target::Block(Box::new(lir::BranchEdge { target: result_block, args: vec![v] }));

    // Special constants have no class pointer. Check the ones whose class is `class`, then the
    // rest are instances of other classes.
    if class == unsafe { rb_cInteger } {
        asm.test(val, Opnd::UImm(RUBY_FIXNUM_FLAG as u64));
        asm.jnz(jit, result_edge(Qtrue.into()));
    } else if class == unsafe { rb_cFloat } {
        let masked = asm.and(val, Opnd::UImm(RUBY_FLONUM_MASK as u64));
        asm.cmp(masked, Opnd::UImm(RUBY_FLONUM_FLAG as u64));
        asm.je(jit, result_edge(Qtrue.into()));
    } else if class == unsafe { rb_cSymbol } {
        let val = asm.load_imm(val);
        asm.cmp(val.with_num_bits(8), Opnd::UImm(RUBY_SYMBOL_FLAG as u64));
        asm.je(jit, result_edge(Qtrue.into()));
    }
    asm.test(val, Opnd::UImm(RUBY_IMMEDIATE_MASK as u64));
    asm.jnz(jit, result_edge(Qfalse.into()));
    asm.cmp(val, Qfalse.into());
    asm.je(jit, result_edge(Qfalse.into()));
    asm.jmp(heap_edge());

    // Heap object -> compare the class pointer
    asm.set_current_block(heap_block);
    let label = jit.get_label(asm, heap_block, hir_block_id);
    asm.write_label(label);
    let klass = asm.load(Opnd::mem(VALUE_BITS, val, RUBY_OFFSET_RBASIC_KLASS));
    asm.cmp(klass, Opnd::Value(class));
    asm.je(jit, result_edge(Qtrue.into()));
    // `class` isn't a singleton class, so any other non-singleton class doesn't match.
    let klass_flags = asm.load(Opnd::mem(VALUE_BITS, klass, RUBY_OFFSET_RBASIC_FLAGS));
    asm.test(klass_flags, Opnd::UImm(RUBY_FL_SINGLETON as u64));
    asm.jz(jit, result_edge(Qfalse.into()));
    asm.jmp(Target::Block(Box::new(lir::BranchEdge { target: singleton_block, args: vec![] })));

    // Singleton class -> let rb_obj_class() skip it and included modules
    asm.set_current_block(singleton_block);
    let label = jit.get_label(asm, singleton_block, hir_block_id);
    asm.write_label(label);
    let obj_class = asm_ccall!(asm, rb_obj_class, val);
    asm.cmp(obj_class, Opnd::Value(class));
    let result = asm.csel_e(Qtrue.into(), Qfalse.into());
    asm.jmp(result_edge(result));

    asm.set_current_block(result_block);
    let label = jit.get_label(asm, result_block, hir_block_id);
    asm.write_label(label);
    let param = asm.new_block_param(VALUE_BITS);
    asm.current_block().add_parameter(param);
    param
}

/// Compile a new hash instruction
fn gen_new_hash(
    jit: &mut JITState,
    asm: &mut Assembler,
    function: &Function,
    elements: Vec<Opnd>,
    simple_keys: bool,
    state: &FrameState,
) -> lir::Opnd {
    if elements.is_empty() {
        gen_prepare_leaf_call_with_gc(asm, state);

        let mut flags = VALUE(0);
        let alloc_size = unsafe { rb_zjit_hash_new_size(&mut flags, 0) };
        let klass = unsafe { rb_cHash };

        gc_fastpath::gc_fastpath_new_obj(jit, asm, function, state, alloc_size, flags.into(), klass,
            |asm, hash| {
                asm.store(Opnd::mem(VALUE_BITS, hash, RUBY_OFFSET_RHASH_IFNONE), Qnil.into());
                asm.store(Opnd::mem(VALUE_BITS, hash, RUBY_OFFSET_RHASH_AR_HINT), Opnd::UImm(0));
            },
            |asm| {
                asm_ccall!(asm, rb_hash_new,)
            })
    // TODO: we should use effects_of for this (we would need to add it).
    } else if simple_keys {
        // All keys hash and compare without running Ruby and those operations never raise so
        // the bulk insert is leaf.
        gen_prepare_leaf_call_with_gc(asm, state);

        let num_pairs = elements.len() / 2;
        let hash = if num_pairs <= RUBY_RHASH_AR_TABLE_MAX_SIZE as usize {
            let mut flags = VALUE(0);
            let alloc_size = unsafe { rb_zjit_hash_new_size(&mut flags, num_pairs) };
            let klass = unsafe { rb_cHash };

            gc_fastpath::gc_fastpath_new_obj(jit, asm, function, state, alloc_size, flags.into(), klass,
                |asm, hash| {
                    asm.store(Opnd::mem(VALUE_BITS, hash, RUBY_OFFSET_RHASH_IFNONE), Qnil.into());
                    asm.store(Opnd::mem(VALUE_BITS, hash, RUBY_OFFSET_RHASH_AR_HINT), Opnd::UImm(0));
                },
                |asm| {
                    asm_ccall!(asm, rb_hash_new_capa, num_pairs.into())
                })
        } else {
            asm_ccall!(asm, rb_hash_new_capa, num_pairs.into())
        };

        let argv = gen_push_opnds(jit, asm, &elements);
        asm_ccall!(asm, rb_hash_bulk_insert, elements.len().into(), argv, hash);
        hash
    } else {
        gen_prepare_non_leaf_call(jit, asm, function, state);

        let argv = gen_push_opnds(jit, asm, &elements);
        asm_ccall!(asm, rb_hash_new_with_bulk_insert, elements.len().into(), argv)
    }
}

/// Compile a new range instruction
fn gen_new_range(
    jit: &mut JITState,
    asm: &mut Assembler,
    function: &Function,
    low: lir::Opnd,
    high: lir::Opnd,
    flag: RangeType,
    state: &FrameState,
) -> lir::Opnd {
    let hir_block_id = asm.current_block().hir_block_id;
    let rpo_idx = asm.current_block().rpo_index;
    let fast_block = asm.new_block(hir_block_id, false, rpo_idx);
    let slow_block = asm.new_block(hir_block_id, false, rpo_idx);
    let result_block = asm.new_block(hir_block_id, false, rpo_idx);
    let fast_edge = Target::Block(Box::new(lir::BranchEdge { target: fast_block, args: vec![] }));
    let slow_edge = Target::Block(Box::new(lir::BranchEdge { target: slow_block, args: vec![] }));
    let result_edge = |range| Target::Block(Box::new(lir::BranchEdge {
        target: result_block,
        args: vec![range],
    }));

    // rb_range_new skips the call to <=> when either endpoint is nil or both are fixnums.
    asm.cmp(low, Qnil.into());
    asm.je(jit, fast_edge.clone());
    asm.cmp(high, Qnil.into());
    asm.je(jit, fast_edge.clone());
    asm.test(low, Opnd::UImm(RUBY_FIXNUM_FLAG as u64));
    asm.jz(jit, slow_edge.clone());
    asm.test(high, Opnd::UImm(RUBY_FIXNUM_FLAG as u64));
    asm.jz(jit, slow_edge.clone());
    asm.jmp(fast_edge);

    asm.set_current_block(fast_block);
    let label = jit.get_label(asm, fast_block, hir_block_id);
    asm.write_label(label);
    let range = gen_new_range_fixnum(jit, asm, function, low, high, flag, state);
    asm.jmp(result_edge(range));

    asm.set_current_block(slow_block);
    let label = jit.get_label(asm, slow_block, hir_block_id);
    asm.write_label(label);
    // May call `low.<=>(high)`.
    gen_prepare_non_leaf_call(jit, asm, function, state);
    let range = asm_ccall!(asm, rb_range_new, low, high, (flag as i32).into());
    asm.jmp(result_edge(range));

    asm.set_current_block(result_block);
    let label = jit.get_label(asm, result_block, hir_block_id);
    asm.write_label(label);
    let param = asm.new_block_param(VALUE_BITS);
    asm.current_block().add_parameter(param);
    param
}

fn gen_new_range_fixnum(
    jit: &mut JITState,
    asm: &mut Assembler,
    function:  &Function,
    low: lir::Opnd,
    high: lir::Opnd,
    flag: RangeType,
    state: &FrameState,
) -> lir::Opnd {
    let mut alloc_size = 0;
    let mut flags = VALUE(0);
    let exclude_end = matches!(flag, RangeType::Exclusive);
    unsafe {
        rb_zjit_range_new_fastpath(exclude_end, &mut alloc_size, &mut flags)
    };

    let klass = unsafe { rb_cRange };
    gc_fastpath::gc_fastpath_new_obj(jit, asm, function, state, alloc_size, flags.into(), klass,
        |asm, range| {
            asm.store(Opnd::mem(VALUE_BITS, range, RUBY_OFFSET_RSTRUCT_FIELDS_OBJ), Opnd::UImm(0));
            asm.store(Opnd::mem(VALUE_BITS, range, RUBY_OFFSET_RSTRUCT_AS_ARY), low);
            asm.store(Opnd::mem(VALUE_BITS, range, RUBY_OFFSET_RSTRUCT_AS_ARY + SIZEOF_VALUE_I32), high);
        },
        |asm| {
            gen_prepare_leaf_call_with_gc(asm, state);

            asm_ccall!(asm, rb_range_new, low, high, (flag as i64).into())
        })
}

fn gen_object_alloc(jit: &JITState, asm: &mut Assembler, function: &Function, val: lir::Opnd, state: &FrameState) -> lir::Opnd {
    // Allocating an object from an unknown class is non-leaf; see doc for `ObjectAlloc`.
    gen_prepare_non_leaf_call(jit, asm, function, state);
    asm_ccall!(asm, rb_obj_alloc, val)
}

fn gen_object_alloc_class(jit: &mut JITState, asm: &mut Assembler, function: &Function, class: VALUE, state: &FrameState) -> lir::Opnd {
    // Allocating an object for a known class with default allocator is leaf; see doc for
    // `ObjectAllocClass`.
    gen_prepare_leaf_call_with_gc(asm, state);
    if unsafe { rb_zjit_class_has_default_allocator(class) } {
        let mut alloc_size: usize = 0;
        let mut flags = VALUE(0);
        let has_fastpath = unsafe {
            rb_zjit_class_allocate_instance_fastpath(class, &mut alloc_size, &mut flags)
        };
        if has_fastpath {
            gc_fastpath::gc_fastpath_new_obj(jit, asm, function, state, alloc_size, flags.as_u64(), class, |_asm, _obj| {}, |asm| {
                asm_ccall!(asm, rb_class_allocate_instance, class.into())
            })
        } else {
            asm_ccall!(asm, rb_class_allocate_instance, class.into())
        }
    } else {
        assert!(class_has_leaf_allocator(class), "class passed to ObjectAllocClass must have a leaf allocator");
        let alloc_func = unsafe { rb_zjit_class_get_alloc_func(class) };
        assert!(alloc_func.is_some(), "class {} passed to ObjectAllocClass must have an allocator", get_class_name(class));
        asm_comment!(asm, "call allocator for class {}", get_class_name(class));
        asm.count_call_to_with(|| format!("{}::allocator", get_class_name(class)));
        asm.ccall(alloc_func.unwrap() as *const u8, vec![class.into()])
    }
}

/// Map an entry point to the bytecode PC used by its initial JITFrame.
/// JIT call entries use `opt_table[jit_entry_idx]`; the interpreter entry uses
/// `opt_table.last()` for the fall-through path where all optionals are filled.
fn entry_pc(iseq: IseqPtr, jit_entry_idx: Option<usize>) -> *const VALUE {
    let opt_table = unsafe { iseq.opt_table_slice() };
    let entry_idx = jit_entry_idx.unwrap_or_else(|| opt_table.len() - 1);
    let entry_insn_idx = opt_table.get(entry_idx)
        .unwrap_or_else(|| panic!("entry_pc: opt_table out of bounds. {opt_table:?}, entry_idx={entry_idx}"))
        .as_u32();
    unsafe { rb_iseq_pc_at_idx(iseq, entry_insn_idx) }
}

/// Compile a frame setup. If jit_entry_idx is Some, remember the address of it as a JIT entry.
fn gen_entry_point(jit: &mut JITState, asm: &mut Assembler, jit_entry_idx: Option<usize>) {
    if let Some(jit_entry_idx) = jit_entry_idx {
        let jit_entry = JITEntry::new(jit_entry_idx);
        jit.jit_entries.push(jit_entry.clone());
        asm.pos_marker(move |code_ptr, _| {
            jit_entry.borrow_mut().start_addr.set(Some(code_ptr));
        });
    }
    gen_frame_entry_point(jit, asm, entry_pc(jit.iseq(), jit_entry_idx));
}

/// Compile a frame setup for resuming a frame at `insn_idx` with `stack_size` values on its stack.
fn gen_resume_entry_point(jit: &JITState, asm: &mut Assembler, insn_idx: u16, stack_size: u8) {
    gen_frame_entry_point(jit, asm, unsafe { rb_iseq_pc_at_idx(jit.iseq(), insn_idx.into()) });

    // ZJIT keeps the SP register at the bottom of the operand stack while it tracks
    // stack values in FrameState. The entry block loads them relative to it.
    if stack_size > 0 {
        asm.sub_into(SP, (u32::from(stack_size) * SIZEOF_VALUE as u32).into());
    }
}

fn gen_frame_entry_point(jit: &JITState, asm: &mut Assembler, pc: *const VALUE) {
    asm.frame_setup(&[]);

    // Publish a valid entry JITFrame before setting cfp->jit_return. The entry point is
    // always the top-level frame (depth 0). Inlined frames get their own deeper
    // slots in gen_push_inline_frame().
    let jit_frame = JITFrame::new_iseq(pc, jit.iseq());
    asm.mov(Opnd::mem(64, NATIVE_BASE_PTR, -SIZEOF_VALUE_I32), Opnd::const_ptr(jit_frame));
    asm.mov(Opnd::mem(64, CFP, RUBY_OFFSET_CFP_JIT_RETURN), NATIVE_BASE_PTR);

    // Direct JIT-to-JIT callers switch the CFP register before calling this entry
    // point, but they leave ec->cfp pointing at the caller until cfp->jit_return
    // is valid so signal-based frame walkers never observe a half-published callee.
    asm.mov(Opnd::mem(64, EC, RUBY_OFFSET_EC_CFP), CFP);
    if jit.needs_base_ptr_anchor {
        asm_comment!(asm, "save SP as the stack map anchor");
        asm.mov(Opnd::mem(64, NATIVE_BASE_PTR, jit.base_ptr_slot_native_base_ptr_offset()), SP);
    }
}

/// Compile code that exits from JIT code with a return value
fn gen_return(asm: &mut Assembler, val: lir::Opnd) {
    // Pop the current frame (ec->cfp++)
    // Note: the return PC is already in the previous CFP
    asm_comment!(asm, "pop stack frame");
    asm.add_into(CFP, RUBY_SIZEOF_CONTROL_FRAME.into());
    asm.mov(Opnd::mem(64, EC, RUBY_OFFSET_EC_CFP), CFP);

    // Order here is important. Because we're about to tear down the frame,
    // we need to load the return value, which might be part of the frame.
    asm.load_into(C_RET_OPND, val);

    // Return from the function
    asm.frame_teardown(&[]); // matching the setup in gen_entry_point()
    asm.cret(C_RET_OPND);
}

fn gen_throw(jit: &mut JITState, asm: &mut Assembler, function: &Function, throw_state: u32, val: lir::Opnd, state: &FrameState) {
    gen_incr_counter(asm, Counter::throw_count);

    // The interpreter pops the thrown value before calling vm_throw(), so keep it out of the cfp->sp we publish.
    let state = state.with_stack_size(state.stack_size() - 1); // -1 for popped throw value
    // rb_vm_throw() allocates with THROW_DATA_NEW() and may raise LocalJumpError, and the interpreter reads this
    // frame's locals and stack while unwinding, so publish them in the same way as any other non-leaf fallback call.
    gen_prepare_fallback_call(jit, asm, function, &state);

    asm_comment!(asm, "throw");
    unsafe extern "C" {
        fn rb_zjit_throw(ec: EcPtr, cfp: CfpPtr, throw_state: usize, throwobj: VALUE) -> VALUE;
    }
    asm_ccall!(asm, rb_zjit_throw, EC, CFP, Opnd::UImm(throw_state.into()), val);

    // rb_zjit_throw() never returns. Trap in case it somehow does.
    asm.abort();
}

/// Compile Fixnum + Fixnum
fn gen_fixnum_add(jit: &mut JITState, asm: &mut Assembler, function: &Function, left: lir::Opnd, right: lir::Opnd, state: &FrameState) -> lir::Opnd {
    // Add left + right and test for overflow
    let left_untag = asm.sub(left, Opnd::Imm(1));
    let out_val = asm.add(left_untag, right);
    asm.jo(jit, side_exit(jit, function, state, FixnumAddOverflow));

    out_val
}

/// Compile Fixnum - Fixnum
fn gen_fixnum_sub(jit: &mut JITState, asm: &mut Assembler, function: &Function, left: lir::Opnd, right: lir::Opnd, state: &FrameState) -> lir::Opnd {
    // Subtract left - right and test for overflow
    let val_untag = asm.sub(left, right);
    asm.jo(jit, side_exit(jit, function, state, FixnumSubOverflow));
    asm.add(val_untag, Opnd::Imm(1))
}

/// Compile Fixnum * Fixnum
fn gen_fixnum_mult(jit: &mut JITState, asm: &mut Assembler, function: &Function, left: lir::Opnd, right: lir::Opnd, state: &FrameState) -> lir::Opnd {
    // Do some bitwise gymnastics to handle tag bits
    // x * y is translated to (x >> 1) * (y - 1) + 1
    let left_untag = asm.rshift(left, Opnd::UImm(1));
    let right_untag = asm.sub(right, Opnd::UImm(1));
    let out_val = asm.mul(left_untag, right_untag);

    // Test for overflow
    asm.jo_mul(jit, side_exit(jit, function, state, FixnumMultOverflow));
    asm.add(out_val, Opnd::UImm(1))
}

/// Compile Fixnum / Fixnum
fn gen_fixnum_div(jit: &mut JITState, asm: &mut Assembler, function: &Function, left: lir::Opnd, right: lir::Opnd, state: &FrameState) -> lir::Opnd {
    gen_prepare_leaf_call_with_gc(asm, state);

    // Side exit if rhs is 0
    asm.cmp(right, Opnd::from(VALUE::fixnum_from_usize(0)));
    asm.je(jit, side_exit(jit, function, state, FixnumDivByZero));
    asm_ccall!(asm, rb_jit_fix_div_fix, left, right)
}

/// Whether both operands of a Float binary operation are Flonums, so it can be done inline
fn is_flonum_pair(function: &Function, recv: InsnId, other: InsnId) -> bool {
    function.type_of(recv).is_subtype(types::Flonum)
        && (function.type_of(other).is_subtype(types::Flonum) || function.type_of(other).is_subtype(types::Fixnum))
}

/// Convert a Fixnum into raw f64 bits
fn gen_fixnum_to_double(asm: &mut Assembler, val: lir::Opnd) -> lir::Opnd {
    if let Opnd::Value(value) = val {
        if value.fixnum_p() {
            return Opnd::UImm((value.as_fixnum() as f64).to_bits());
        }
    }
    let int = asm.rshift(val, Opnd::UImm(1));
    asm.float_op(FloatOpKind::FromInt, int, int)
}

/// Decode a Flonum into raw f64 bits (rb_float_flonum_value()). The Flonum tag bits are
/// 0b10, so `(2 - b63) | (v & ~3)` in the C version is `v - b63`, which is then rotated right
/// by 3. The only Flonum outside that encoding is 0.0.
fn gen_unbox_flonum(asm: &mut Assembler, val: lir::Opnd) -> lir::Opnd {
    if let Opnd::Value(value) = val {
        if value.flonum_p() {
            let v = value.as_u64();
            return Opnd::UImm(if v == 0x8000_0000_0000_0002 { 0 } else { (v - (v >> 63)).rotate_right(3) });
        }
    }
    let b63 = asm.urshift(val, Opnd::UImm(63));
    let bits = asm.sub(val, b63);
    let hi = asm.urshift(bits, Opnd::UImm(3));
    let lo = asm.lshift(bits, Opnd::UImm(61));
    let bits = asm.or(hi, lo);
    asm.cmp(val, Opnd::UImm(0x8000_0000_0000_0002));
    asm.csel_e(Opnd::UImm(0), bits)
}

/// Encode raw f64 bits as a Float (rb_float_new_inline()). Doubles whose exponent fits
/// the Flonum range are encoded inline, and the rest (including 0.0) are boxed in C.
fn gen_box_float(jit: &mut JITState, asm: &mut Assembler, bits: lir::Opnd, state: &FrameState) -> lir::Opnd {
    let hir_block_id = asm.current_block().hir_block_id;
    let rpo_idx = asm.current_block().rpo_index;
    let slow_block = asm.new_block(hir_block_id, false, rpo_idx);
    let result_block = asm.new_block(hir_block_id, false, rpo_idx);
    let slow_edge = || Target::Block(Box::new(lir::BranchEdge { target: slow_block, args: vec![] }));
    let result_edge = |v: Opnd| Target::Block(Box::new(lir::BranchEdge { target: result_block, args: vec![v] }));

    // Flonum iff bits 62..60 are 0b011 or 0b100, except 0x3000000000000000.
    let exp = asm.urshift(bits, Opnd::UImm(60));
    let exp = asm.and(exp, Opnd::UImm(0x7));
    let exp = asm.sub(exp, Opnd::UImm(3));
    asm.test(exp, Opnd::Imm(!1));
    asm.jnz(jit, slow_edge());
    asm.cmp(bits, Opnd::UImm(0x3000_0000_0000_0000));
    asm.je(jit, slow_edge());
    // (RUBY_BIT_ROTL(bits, 3) & ~1) | 2
    let hi = asm.lshift(bits, Opnd::UImm(3));
    let lo = asm.urshift(bits, Opnd::UImm(61));
    let rotated = asm.or(hi, lo);
    let flonum = asm.and(rotated, Opnd::Imm(!1));
    let flonum = asm.or(flonum, Opnd::UImm(RUBY_FLONUM_FLAG as u64));
    asm.jmp(result_edge(flonum));

    asm.set_current_block(slow_block);
    let label = jit.get_label(asm, slow_block, hir_block_id);
    asm.write_label(label);
    gen_prepare_leaf_call_with_gc(asm, state);
    let boxed = asm_ccall!(asm, rb_zjit_float_new_bits, bits);
    asm.jmp(result_edge(boxed));

    asm.set_current_block(result_block);
    let label = jit.get_label(asm, result_block, hir_block_id);
    asm.write_label(label);
    let param = asm.new_block_param(VALUE_BITS);
    asm.current_block().add_parameter(param);
    param
}

/// Compile Flonum op Flonum with SSE2/FP instructions instead of calling rb_float_plus() etc.
fn gen_flonum_op(jit: &mut JITState, asm: &mut Assembler, function: &Function, insn_id: InsnId, op: FloatOpKind, recv: InsnId, other: InsnId, state: &FrameState) -> lir::Opnd {
    asm_comment!(asm, "Flonum {op:?}");
    let left = gen_raw_double(jit, asm, function, recv);
    let right = if function.type_of(other).is_subtype(types::Fixnum) {
        gen_fixnum_to_double(asm, jit.get_opnd(other))
    } else {
        gen_raw_double(jit, asm, function, other)
    };
    let result = asm.float_op(op, left, right);
    let hir_block_id = asm.current_block().hir_block_id;
    jit.raw_doubles.insert(insn_id, (hir_block_id, result));
    gen_box_float(jit, asm, result, state)
}

/// Compile Math.sqrt(Flonum)
fn gen_float_sqrt(jit: &mut JITState, asm: &mut Assembler, function: &Function, insn_id: InsnId, val: InsnId, state: &FrameState) -> lir::Opnd {
    asm_comment!(asm, "Math.sqrt(Flonum)");
    let bits = gen_raw_double(jit, asm, function, val);
    let bits = if let Opnd::UImm(_) = bits { asm.load(bits) } else { bits };
    // A Flonum is never NaN or -0.0, so a set sign bit means a negative number, for which
    // Math.sqrt raises Math::DomainError.
    asm.cmp(bits, Opnd::UImm(0));
    asm.jl(jit, side_exit(jit, function, state, FloatSqrtNegative));
    let result = asm.float_op(FloatOpKind::Sqrt, bits, bits);
    let hir_block_id = asm.current_block().hir_block_id;
    jit.raw_doubles.insert(insn_id, (hir_block_id, result));
    gen_box_float(jit, asm, result, state)
}

/// Get the raw f64 bits of a Flonum `val`. Reuse the bits if they have been computed in the
/// same HIR block, looking through Flonum guards: a Float that passed a Flonum guard decodes
/// to exactly the bits it was encoded from, so this skips a box-unbox round trip.
fn gen_raw_double(jit: &mut JITState, asm: &mut Assembler, function: &Function, val: InsnId) -> lir::Opnd {
    let hir_block_id = asm.current_block().hir_block_id;
    let mut insn_id = val;
    loop {
        if let Some(&(block, bits)) = jit.raw_doubles.get(&insn_id) {
            if block == hir_block_id {
                return bits;
            }
        }
        match function.find(insn_id) {
            Insn::GuardType { val, guard_type, .. } if guard_type.is_subtype(types::Float) => insn_id = val,
            _ => break,
        }
    }
    let bits = gen_unbox_flonum(asm, jit.get_opnd(val));
    if !matches!(bits, Opnd::UImm(_)) {
        jit.raw_doubles.insert(val, (hir_block_id, bits));
    }
    bits
}

/// Compile Float + Float
fn gen_float_add(asm: &mut Assembler, recv: lir::Opnd, other: lir::Opnd, state: &FrameState) -> lir::Opnd {
    gen_prepare_leaf_call_with_gc(asm, state);
    asm_ccall!(asm, rb_float_plus, recv, other)
}

/// Compile Float - Float
fn gen_float_sub(asm: &mut Assembler, recv: lir::Opnd, other: lir::Opnd, state: &FrameState) -> lir::Opnd {
    gen_prepare_leaf_call_with_gc(asm, state);
    asm_ccall!(asm, rb_float_minus, recv, other)
}

/// Compile Float * Float
fn gen_float_mul(asm: &mut Assembler, recv: lir::Opnd, other: lir::Opnd, state: &FrameState) -> lir::Opnd {
    gen_prepare_leaf_call_with_gc(asm, state);
    asm_ccall!(asm, rb_float_mul, recv, other)
}

/// Compile Float / Float
fn gen_float_div(asm: &mut Assembler, recv: lir::Opnd, other: lir::Opnd, state: &FrameState) -> lir::Opnd {
    gen_prepare_leaf_call_with_gc(asm, state);
    asm_ccall!(asm, rb_float_div, recv, other)
}

/// Compile Float#to_i (truncate to integer)
fn gen_float_to_int(asm: &mut Assembler, recv: lir::Opnd, state: &FrameState) -> lir::Opnd {
    gen_prepare_leaf_call_with_gc(asm, state);
    asm_ccall!(asm, rb_flo_to_i, recv)
}

/// Compile Fixnum == Fixnum
fn gen_fixnum_eq(asm: &mut Assembler, left: lir::Opnd, right: lir::Opnd) -> lir::Opnd {
    asm.cmp(left, right);
    asm.csel_e(Qtrue.into(), Qfalse.into())
}

/// Compile Fixnum < Fixnum
fn gen_fixnum_lt(asm: &mut Assembler, left: lir::Opnd, right: lir::Opnd) -> lir::Opnd {
    asm.cmp(left, right);
    asm.csel_l(Qtrue.into(), Qfalse.into())
}

/// Compile Fixnum <= Fixnum
fn gen_fixnum_le(asm: &mut Assembler, left: lir::Opnd, right: lir::Opnd) -> lir::Opnd {
    asm.cmp(left, right);
    asm.csel_le(Qtrue.into(), Qfalse.into())
}

/// Compile Fixnum > Fixnum
fn gen_fixnum_gt(asm: &mut Assembler, left: lir::Opnd, right: lir::Opnd) -> lir::Opnd {
    asm.cmp(left, right);
    asm.csel_g(Qtrue.into(), Qfalse.into())
}

/// Compile Fixnum >= Fixnum
fn gen_fixnum_ge(asm: &mut Assembler, left: lir::Opnd, right: lir::Opnd) -> lir::Opnd {
    asm.cmp(left, right);
    asm.csel_ge(Qtrue.into(), Qfalse.into())
}

/// Compile Fixnum & Fixnum
fn gen_fixnum_and(asm: &mut Assembler, left: lir::Opnd, right: lir::Opnd) -> lir::Opnd {
    asm.and(left, right)
}

/// Compile Fixnum | Fixnum
fn gen_fixnum_or(asm: &mut Assembler, left: lir::Opnd, right: lir::Opnd) -> lir::Opnd {
    asm.or(left, right)
}

/// Compile C integer | C integer.
fn gen_int_or(asm: &mut Assembler, left: lir::Opnd, right: lir::Opnd) -> lir::Opnd {
    asm.or(left, right)
}

/// Compile Fixnum ^ Fixnum
fn gen_fixnum_xor(asm: &mut Assembler, left: lir::Opnd, right: lir::Opnd) -> lir::Opnd {
    // XOR and then re-tag the resulting fixnum
    let out_val = asm.xor(left, right);
    asm.add(out_val, Opnd::UImm(1))
}

/// Compile Fixnum << Fixnum
fn gen_fixnum_lshift(jit: &mut JITState, asm: &mut Assembler, function: &Function, left: lir::Opnd, shift_amount: u64, state: &FrameState) -> lir::Opnd {
    // Shift amount is known statically to be in the range [0, 63]
    assert!(shift_amount < 64);
    let in_val = asm.sub(left, Opnd::UImm(1));  // Drop tag bit
    let out_val = asm.lshift(in_val, shift_amount.into());
    let unshifted = asm.rshift(out_val, shift_amount.into());
    asm.cmp(in_val, unshifted);
    asm.jne(jit, side_exit(jit, function, state, FixnumLShiftOverflow));
    // Re-tag the output value
    let out_val = asm.add(out_val, 1.into());
    out_val
}

/// Compile Fixnum >> Fixnum
fn gen_fixnum_rshift(asm: &mut Assembler, left: lir::Opnd, shift_amount: u64) -> lir::Opnd {
    // Shift amount is known statically to be in the range [0, 63]
    assert!(shift_amount < 64);
    let result = asm.rshift(left, shift_amount.into());
    // Re-tag the output value
    asm.or(result, 1.into())
}

fn gen_fixnum_mod(jit: &mut JITState, asm: &mut Assembler, function: &Function, left: lir::Opnd, right: lir::Opnd, state: &FrameState) -> lir::Opnd {
    // Check for left % 0, which raises ZeroDivisionError
    asm.cmp(right, Opnd::from(VALUE::fixnum_from_usize(0)));
    asm.je(jit, side_exit(jit, function, state, FixnumModByZero));
    asm_ccall!(asm, rb_fix_mod_fix, left, right)
}

fn gen_fixnum_aref(asm: &mut Assembler, recv: lir::Opnd, index: lir::Opnd) -> lir::Opnd {
    asm_ccall!(asm, rb_fix_aref, recv, index)
}

fn gen_is_method_cfunc(asm: &mut Assembler, val: lir::Opnd, cd: *const rb_call_data, cfunc: *const u8, state: &FrameState) -> lir::Opnd {
    unsafe extern "C" {
        fn rb_vm_method_cfunc_is(iseq: IseqPtr, cd: *const rb_call_data, recv: VALUE, cfunc: *const u8) -> VALUE;
    }
    asm_ccall!(asm, rb_vm_method_cfunc_is, VALUE::from(state.iseq).into(), Opnd::const_ptr(cd), val, Opnd::const_ptr(cfunc))
}

fn gen_is_bit_equal(asm: &mut Assembler, left: lir::Opnd, right: lir::Opnd) -> lir::Opnd {
    asm.cmp(left, right);
    asm.csel_e(Opnd::Imm(1), Opnd::Imm(0))
}

fn gen_is_bit_not_equal(asm: &mut Assembler, left: lir::Opnd, right: lir::Opnd) -> lir::Opnd {
    asm.cmp(left, right);
    asm.csel_ne(Opnd::Imm(1), Opnd::Imm(0))
}

fn gen_box_bool(asm: &mut Assembler, val: lir::Opnd) -> lir::Opnd {
    asm.test(val, val);
    asm.csel_nz(Opnd::Value(Qtrue), Opnd::Value(Qfalse))
}

fn gen_box_fixnum(jit: &mut JITState, asm: &mut Assembler, function: &Function, val: lir::Opnd, state: &FrameState) -> lir::Opnd {
    // Load the value, then test for overflow and tag it
    let val = asm.load_mem(val);
    let shifted = asm.lshift(val, Opnd::UImm(1));
    asm.jo(jit, side_exit(jit, function, state, BoxFixnumOverflow));
    asm.or(shifted, Opnd::UImm(RUBY_FIXNUM_FLAG as u64))
}

fn gen_anytostring(asm: &mut Assembler, val: lir::Opnd, state: &FrameState) -> lir::Opnd {
    gen_prepare_leaf_call_with_gc(asm, state);

    asm_ccall!(asm, rb_any_to_s, val)
}

fn gen_fixnum_to_string(asm: &mut Assembler, val: lir::Opnd, state: &FrameState) -> lir::Opnd {
    gen_prepare_leaf_call_with_gc(asm, state);

    asm_ccall!(asm, rb_fix_to_s, val)
}

/// Evaluate if a value is truthy
/// Produces a CBool type (0 or 1)
/// In Ruby, only nil and false are falsy
/// Everything else evaluates to true
fn gen_test(asm: &mut Assembler, val: lir::Opnd) -> lir::Opnd {
    // Test if any bit (outside of the Qnil bit) is on
    // See RB_TEST(), include/ruby/internal/special_consts.h
    asm.test(val, Opnd::Imm(!Qnil.as_i64()));
    asm.csel_e(0.into(), 1.into())
}

fn gen_bool_negate(asm: &mut Assembler, val: lir::Opnd, val_type: Type) -> lir::Opnd {
    if val_type.is_subtype(types::BoolExact) {
        asm.xor(val, Qtrue.into())
    } else {
        asm.test(val, Opnd::Imm(!Qnil.as_i64()));
        asm.csel_e(Qtrue.into(), Qfalse.into())
    }
}

/// Branch to `if_true` if `val` is truthy (neither nil nor false) and to `if_false` otherwise,
/// using only the condition flags like gen_test does, without materializing 0/1 and testing it again.
fn gen_cond_branch_test(asm: &mut Assembler, val: lir::Opnd, if_true: lir::BranchEdge, if_false: lir::BranchEdge) {
    // Test if any bit (outside of the Qnil bit) is on. See RB_TEST().
    asm.test(val, Opnd::Imm(!Qnil.as_i64()));
    asm.push_insn(lir::Insn::Jnz(Target::Block(Box::new(if_true))));
    asm.jmp(Target::Block(Box::new(if_false)));
}

/// Branch to `if_true` if `left op right` holds for two fixnums and to `if_false` otherwise.
/// Comparing the boxed operands preserves the fixnum order because tagging is monotonic, so
/// this is a single `cmp` + conditional jump with no Qtrue/Qfalse materialization. Terminates
/// the current block.
fn gen_cond_branch_fixnum_cmp(asm: &mut Assembler, op: FixnumCmpOp, left: lir::Opnd, right: lir::Opnd, if_true: lir::BranchEdge, if_false: lir::BranchEdge) {
    let true_target = Target::Block(Box::new(if_true));
    asm.cmp(left, right);
    asm.push_insn(match op {
        FixnumCmpOp::Lt => lir::Insn::Jl(true_target),
        FixnumCmpOp::Le => lir::Insn::Jle(true_target),
        FixnumCmpOp::Gt => lir::Insn::Jg(true_target),
        FixnumCmpOp::Ge => lir::Insn::Jge(true_target),
        FixnumCmpOp::Eq => lir::Insn::Je(true_target),
    });
    asm.jmp(Target::Block(Box::new(if_false)));
}

/// Branch to `if_true` if `val` has type `ty` and to `if_false` otherwise, using only the
/// condition flags -- the test result is never materialized as a boolean. Terminates the
/// current block.
fn gen_cond_branch_has_type(jit: &mut JITState, asm: &mut Assembler, val: lir::Opnd, val_type: Type, ty: Type, if_true: lir::BranchEdge, if_false: lir::BranchEdge) {
    let true_target = Target::Block(Box::new(if_true));
    let false_target = Target::Block(Box::new(if_false));

    // Each arm sets the flags and picks the conditional jump taken when `val` has type `ty`;
    // the not-taken path falls to the unconditional jmp to `false_target` below.
    let jcc: fn(Target) -> lir::Insn = if ty.is_subtype(types::Fixnum) {
        asm.test(val, Opnd::UImm(RUBY_FIXNUM_FLAG as u64));
        lir::Insn::Jnz
    } else if ty.is_subtype(types::Flonum) {
        // Flonum: (val & RUBY_FLONUM_MASK) == RUBY_FLONUM_FLAG
        let masked = asm.and(val, Opnd::UImm(RUBY_FLONUM_MASK as u64));
        asm.cmp(masked, Opnd::UImm(RUBY_FLONUM_FLAG as u64));
        lir::Insn::Je
    } else if ty.is_subtype(types::StaticSymbol) {
        // Static symbols have (val & 0xff) == RUBY_SYMBOL_FLAG
        // Use 8-bit comparison like YJIT does.
        // If `val` is a constant (rare but possible), put it in a register to allow masking.
        let val = asm.load_imm(val);
        asm.cmp(val.with_num_bits(8), Opnd::UImm(RUBY_SYMBOL_FLAG as u64));
        lir::Insn::Je
    } else if ty.is_subtype(types::NilClass) {
        asm.cmp(val, Qnil.into());
        lir::Insn::Je
    } else if ty.is_subtype(types::TrueClass) {
        asm.cmp(val, Qtrue.into());
        lir::Insn::Je
    } else if ty.is_subtype(types::FalseClass) {
        asm.cmp(val, Qfalse.into());
        lir::Insn::Je
    } else if ty.is_immediate() {
        // All immediate types' guard should have been handled above
        panic!("unexpected immediate guard type: {ty}");
    } else if ty.bit_equal(types::HeapBasicObject) {
        if val_type.is_subtype(types::HeapBasicObject) {
            asm.jmp(true_target);
            return;
        }
        let val = asm.load_mem(val);
        asm.test(val, Opnd::UImm(u64::from(RUBY_IMMEDIATE_MASK)));
        asm.jnz(jit, false_target.clone());
        asm.cmp(val, Qfalse.into());
        lir::Insn::Jne
    } else if let Some(expected_class) = ty.runtime_exact_ruby_class() {
        // If val isn't in a register, load it to use it as the base of Opnd::mem later.
        // TODO: Max thinks codegen should not care about the shapes of the operands except to create them. (Shopify/ruby#685)
        let val = asm.load_mem(val);

        let is_known_heap_basic_object = val_type.is_subtype(types::HeapBasicObject);
        if !is_known_heap_basic_object {
            // Immediate -> definitely not the class
            asm.test(val, (RUBY_IMMEDIATE_MASK as u64).into());
            asm.jnz(jit, false_target.clone());

            // Qfalse -> definitely not the class
            asm.cmp(val, Qfalse.into());
            asm.je(jit, false_target.clone());
        }

        // Heap object -> check klass field
        if cfg!(target_arch = "x86_64") {
            let expected = asm.load(Opnd::Value(expected_class));
            asm.cmp(Opnd::mem(64, val, RUBY_OFFSET_RBASIC_KLASS), expected);
        } else {
            let klass = asm.load(Opnd::mem(64, val, RUBY_OFFSET_RBASIC_KLASS));
            asm.cmp(klass, Opnd::Value(expected_class));
        }
        lir::Insn::Je
    } else if let Some(builtin_type) = ty.builtin_type_equivalent() {
        // If val isn't in a register, load it to use it as the base of Opnd::mem later.
        let val = asm.load_mem(val);

        let is_known_heap_basic_object = val_type.is_subtype(types::HeapBasicObject);
        if !is_known_heap_basic_object {
            // Immediate -> definitely not the type
            asm.test(val, (RUBY_IMMEDIATE_MASK as u64).into());
            asm.jnz(jit, false_target.clone());

            // Qfalse -> definitely not the type
            asm.cmp(val, Qfalse.into());
            asm.je(jit, false_target.clone());
        }

        // Heap object
        // Mask and check the builtin type
        let flags = asm.load(Opnd::mem(VALUE_BITS, val, RUBY_OFFSET_RBASIC_FLAGS));
        let tag   = asm.and(flags, Opnd::UImm(RUBY_T_MASK as u64));
        asm.cmp(tag, Opnd::UImm(builtin_type as u64));
        lir::Insn::Je
    } else {
        unimplemented!("unsupported type: {ty}");
    };

    asm.push_insn(jcc(true_target));
    asm.jmp(false_target);
}

/// Compile a type check with a side exit
fn gen_guard_type(jit: &mut JITState, asm: &mut Assembler, function: &Function, val: lir::Opnd, val_type: Type, guard_type: Type, recompile: Option<Recompile>, state: &FrameState) -> lir::Opnd {
    let is_known_heap_basic_object = val_type.is_subtype(types::HeapBasicObject);
    gen_incr_counter(asm, Counter::guard_type_count);
    if guard_type.is_subtype(types::Fixnum) {
        asm.test(val, Opnd::UImm(RUBY_FIXNUM_FLAG as u64));
        asm.jz(jit, side_exit_with_recompile(jit, function, state, GuardType(guard_type), recompile));
    } else if guard_type.is_subtype(types::Flonum) {
        // Flonum: (val & RUBY_FLONUM_MASK) == RUBY_FLONUM_FLAG
        let masked = asm.and(val, Opnd::UImm(RUBY_FLONUM_MASK as u64));
        asm.cmp(masked, Opnd::UImm(RUBY_FLONUM_FLAG as u64));
        asm.jne(jit, side_exit_with_recompile(jit, function, state, GuardType(guard_type), recompile));
    } else if guard_type.is_subtype(types::StaticSymbol) {
        // Static symbols have (val & 0xff) == RUBY_SYMBOL_FLAG
        // Use 8-bit comparison like YJIT does.
        // If `val` is a constant (rare but possible), put it in a register to allow masking.
        let val = asm.load_imm(val);
        asm.cmp(val.with_num_bits(8), Opnd::UImm(RUBY_SYMBOL_FLAG as u64));
        asm.jne(jit, side_exit_with_recompile(jit, function, state, GuardType(guard_type), recompile));
    } else if guard_type.is_subtype(types::NilClass) {
        asm.cmp(val, Qnil.into());
        asm.jne(jit, side_exit_with_recompile(jit, function, state, GuardType(guard_type), recompile));
    } else if guard_type.is_subtype(types::TrueClass) {
        asm.cmp(val, Qtrue.into());
        asm.jne(jit, side_exit_with_recompile(jit, function, state, GuardType(guard_type), recompile));
    } else if guard_type.is_subtype(types::FalseClass) {
        asm.cmp(val, Qfalse.into());
        asm.jne(jit, side_exit_with_recompile(jit, function, state, GuardType(guard_type), recompile));
    } else if guard_type.is_immediate() {
        // All immediate types' guard should have been handled above
        panic!("unexpected immediate guard type: {guard_type}");
    } else if let Some(expected_class) = guard_type.runtime_exact_ruby_class() {
        asm_comment!(asm, "guard exact class for non-immediate types");

        // If val isn't in a register, load it to use it as the base of Opnd::mem later.
        // TODO: Max thinks codegen should not care about the shapes of the operands except to create them. (Shopify/ruby#685)
        let val = asm.load_mem(val);

        let side_exit = side_exit_with_recompile(jit, function, state, GuardType(guard_type), recompile);
        if !is_known_heap_basic_object {
            // Check if it's a special constant
            asm.test(val, (RUBY_IMMEDIATE_MASK as u64).into());
            asm.jnz(jit, side_exit.clone());

            // Check if it's false
            asm.cmp(val, Qfalse.into());
            asm.je(jit, side_exit.clone());
        }

        // Load the class from the object's klass field
        if cfg!(target_arch = "x86_64") {
            let expected = asm.load(Opnd::Value(expected_class));
            asm.cmp(Opnd::mem(64, val, RUBY_OFFSET_RBASIC_KLASS), expected);
        } else {
            let klass = asm.load(Opnd::mem(64, val, RUBY_OFFSET_RBASIC_KLASS));
            asm.cmp(klass, Opnd::Value(expected_class));
        }
        asm.jne(jit, side_exit);
    } else if let Some(builtin_type) = guard_type.builtin_type_equivalent() {
        let side = side_exit_with_recompile(jit, function, state, GuardType(guard_type), recompile);

        if !is_known_heap_basic_object {
            // Check special constant
            asm.test(val, Opnd::UImm(RUBY_IMMEDIATE_MASK as u64));
            asm.jnz(jit, side.clone());

            // Check false
            asm.cmp(val, Qfalse.into());
            asm.je(jit, side.clone());
        }

        // Mask and check the builtin type
        let val = asm.load_mem(val);
        let flags = asm.load(Opnd::mem(VALUE_BITS, val, RUBY_OFFSET_RBASIC_FLAGS));
        let tag   = asm.and(flags, Opnd::UImm(RUBY_T_MASK as u64));
        asm.cmp(tag, Opnd::UImm(builtin_type as u64));
        asm.jne(jit, side);
    } else if guard_type.bit_equal(types::HeapBasicObject) {
        let side_exit = side_exit_with_recompile(jit, function, state, GuardType(guard_type), recompile);
        asm.cmp(val, Opnd::Value(Qfalse));
        asm.je(jit, side_exit.clone());
        asm.test(val, (RUBY_IMMEDIATE_MASK as u64).into());
        asm.jnz(jit, side_exit);
    } else {
        unimplemented!("unsupported type: {guard_type}");
    }
    val
}

/// Compile an identity check with a side exit
fn gen_guard_bit_equals(jit: &mut JITState, asm: &mut Assembler, function: &Function, val: lir::Opnd, expected: hir::Const, reason: SideExitReason, recompile: Option<Recompile>, state: &FrameState) -> lir::Opnd {
    if matches!(reason, SideExitReason::GuardShape(_) ) {
        gen_incr_counter(asm, Counter::guard_shape_count);
    }
    let expected_opnd: Opnd = match expected {
        hir::Const::Value(v) => { Opnd::Value(v) }
        hir::Const::CInt64(v) => { v.into() }
        hir::Const::CPtr(v) => { Opnd::const_ptr(v) }
        hir::Const::CShape(v) => { Opnd::UImm(v.0 as u64) }
        _ => panic!("gen_guard_bit_equals: unexpected hir::Const {expected:?}"),
    };
    asm.cmp(val, expected_opnd);
    asm.jnz(jit, side_exit_with_recompile(jit, function, state, reason, recompile));
    val
}

fn mask_to_opnd(mask: hir::Const) -> Option<Opnd> {
    match mask {
        hir::Const::CUInt8(v) => Some(Opnd::UImm(v as u64)),
        hir::Const::CUInt16(v) => Some(Opnd::UImm(v as u64)),
        hir::Const::CUInt32(v) => Some(Opnd::UImm(v as u64)),
        hir::Const::CUInt64(v) => Some(Opnd::UImm(v)),
        _ => None
    }
}

/// Compile a bitmask check with a side exit if none of the masked bits are not set
fn gen_guard_any_bit_set(jit: &mut JITState, asm: &mut Assembler, function: &Function, val: lir::Opnd, mask: hir::Const, reason: SideExitReason, recompile: Option<Recompile>, state: &FrameState) -> lir::Opnd {
    let mask_opnd = mask_to_opnd(mask).unwrap_or_else(|| panic!("gen_guard_any_bit_set: unexpected hir::Const {mask:?}"));
    asm.test(val, mask_opnd);
    asm.jz(jit, side_exit_with_recompile(jit, function, state, reason, recompile));
    val
}

/// Compile a bitmask check with a side exit if any of the masked bits are set
fn gen_guard_no_bits_set(jit: &mut JITState, asm: &mut Assembler, function: &Function, val: lir::Opnd, mask: hir::Const, reason: SideExitReason, state: &FrameState) -> lir::Opnd {
    let mask_opnd = mask_to_opnd(mask).unwrap_or_else(|| panic!("gen_guard_no_bits_set: unexpected hir::Const {mask:?}"));
    asm.test(val, mask_opnd);
    asm.jnz(jit, side_exit(jit, function, state, reason));
    val
}

fn gen_guard_not_null(jit: &mut JITState, asm: &mut Assembler, function: &Function, ptr: lir::Opnd, reason: SideExitReason, state: &FrameState) -> lir::Opnd {
    asm.cmp(ptr, 0.into());
    asm.jz(jit, side_exit(jit, function, state, reason));
    ptr
}

/// Generate code that records unoptimized C functions if --zjit-stats is enabled
fn gen_incr_counter_ptr(asm: &mut Assembler, counter_ptr: *mut u64) {
    if get_option!(stats) {
        asm.incr_counter(Opnd::const_ptr(counter_ptr as *const u8), Opnd::UImm(1));
    }
}

/// Generate code that increments a counter if --zjit-stats
fn gen_incr_counter(asm: &mut Assembler, counter: Counter) {
    if get_option!(stats) {
        let ptr = counter_ptr(counter);
        gen_incr_counter_ptr(asm, ptr);
    }
}

/// Generate code to increment an exit counter when `--zjit-stats` or testing for a breakdown of
/// exit reasons.
fn gen_incr_exit_counter(asm: &mut Assembler, counter: Counter) {
    if get_option!(stats) || cfg!(test) {
        asm.incr_counter(Opnd::const_ptr(counter_ptr(counter)), 1.into());
    }
}

/// Increment an exit counter when `--zjit-stats` or testing for a breakdown of exit reasons.
fn incr_exit_counter(counter: Counter) {
    if get_option!(stats) || cfg!(test) {
        unsafe { *(counter_ptr(counter)) += 1 }
    }
}

/// Generate code to increment [`Counter::side_exit_count`].
fn gen_count_side_exit(asm: &mut Assembler) {
    if get_option!(stats) || !get_option!(no_exit_counting) {
        asm.incr_counter(Opnd::const_ptr(counter_ptr(Counter::side_exit_count)), 1.into());
    }
}

/// Increment a counter for each DynamicSendReason. If the variant has
/// a counter prefix to break down the details, increment that as well.
fn gen_incr_send_fallback_counter(asm: &mut Assembler, reason: SendFallbackReason) {
    gen_incr_counter(asm, send_fallback_counter(reason));

    use SendFallbackReason::*;
    match reason {
        Uncategorized(opcode) => {
            gen_incr_counter_ptr(asm, send_fallback_counter_ptr_for_opcode(opcode));
        }
        SendNotOptimizedMethodTypeOptimized(method_type) => {
            gen_incr_counter(asm, send_fallback_counter_for_optimized_method_type(method_type));
        }
        SendNotOptimizedMethodType(method_type) => {
            gen_incr_counter(asm, send_fallback_counter_for_method_type(method_type));
        }
        SuperNotOptimizedMethodType(method_type) => {
            gen_incr_counter(asm, send_fallback_counter_for_super_method_type(method_type));
        }
        _ => {}
    }
}

/// Check if an ISEQ contains instructions that may write to block_code
/// (send, sendforward, invokesuper, invokesuperforward, invokeblock).
/// These instructions call vm_caller_setup_arg_block which writes to cfp->block_code.
pub(crate) fn iseq_may_write_block_code(iseq: IseqPtr) -> bool {
    let payload = get_iseq_payload_ptr(iseq);
    if payload.is_null() {
        return scan_may_write_block_code(iseq);
    }
    // Borrow only this field: gen_iseq() holds a &mut to the payload while it compiles.
    let cached = unsafe { &mut *std::ptr::addr_of_mut!((*payload).may_write_block_code) };
    *cached.get_or_insert_with(|| scan_may_write_block_code(iseq))
}

#[allow(non_upper_case_globals)]
fn scan_may_write_block_code(iseq: IseqPtr) -> bool {
    let encoded_size = unsafe { rb_iseq_encoded_size(iseq) };
    let mut insn_idx: u32 = 0;

    while insn_idx < encoded_size {
        let pc = unsafe { rb_iseq_pc_at_idx(iseq, insn_idx) };
        let opcode = unsafe { rb_iseq_bare_opcode_at_pc(iseq, pc) } as u32;

        match opcode {
            YARVINSN_send | YARVINSN_sendforward |
            YARVINSN_invokesuper | YARVINSN_invokesuperforward |
            YARVINSN_invokeblock => {
                return true;
            }
            _ => {}
        }

        insn_idx = insn_idx.saturating_add(unsafe { rb_insn_len(VALUE(opcode as usize)) }.try_into().unwrap());
    }

    false
}

/// True if the block ISEQ contains a `throw` opcode (break, non-local return). Only a literal block
/// of an inlined method is directly invoked when it may throw, so that its `break` can become a jump
/// and its non-local `return` a Return. Other such blocks fall back to `vm_yield`, which handles the
/// non-local exit in C. (`next`/`redo` lower to `leave`/`jump`, not `throw`, so they stay inlinable.)
pub(crate) fn block_iseq_may_throw(iseq: IseqPtr) -> bool {
    iseq_any_insn(iseq, |_pc, opcode| opcode == YARVINSN_throw)
}

/// True if `f(pc, opcode)` is true for any instruction in the ISEQ
pub(crate) fn iseq_any_insn(iseq: IseqPtr, f: impl Fn(*const VALUE, u32) -> bool) -> bool {
    let encoded_size = unsafe { rb_iseq_encoded_size(iseq) };
    let mut insn_idx: u32 = 0;

    while insn_idx < encoded_size {
        let pc = unsafe { rb_iseq_pc_at_idx(iseq, insn_idx) };
        let opcode = unsafe { rb_iseq_bare_opcode_at_pc(iseq, pc) } as u32;

        if f(pc, opcode) {
            return true;
        }

        insn_idx = insn_idx.saturating_add(unsafe { rb_insn_len(VALUE(opcode as usize)) }.try_into().unwrap());
    }

    false
}

/// Byte offset from NATIVE_BASE_PTR of the JITFrame storage slot for a frame at
/// the given inlining depth. Depth 0 (the top-level frame) lives at
/// `[NATIVE_BASE_PTR - 8]`; each deeper inlined frame gets the next slot below.
/// gen_function() reserves `inlining_depth() + 1` slots, so every live frame's
/// depth maps to a distinct slot inside that reserved region.
fn jit_frame_slot_offset(depth: InlineDepth) -> i32 {
    -(SIZEOF_VALUE_I32 * (depth as i32 + 1))
}

/// Compute the value to store in a frame's `cfp->jit_return` for the given
/// inlining depth. CFP_ZJIT_FRAME(cfp) reads the JITFrame pointer from
/// `((VALUE *)cfp->jit_return)[-1]`, so jit_return must point one VALUE above
/// the frame's storage slot (see jit_frame_slot_offset()). Depth 0 lands exactly
/// on NATIVE_BASE_PTR, matching the non-inlined protocol; deeper frames need an
/// address computed relative to it.
fn cfp_jit_return_for_depth(asm: &mut Assembler, depth: InlineDepth) -> Opnd {
    if depth == 0 {
        NATIVE_BASE_PTR
    } else {
        asm.lea(Opnd::mem(64, NATIVE_BASE_PTR, -(SIZEOF_VALUE_I32 * depth as i32)))
    }
}

/// Change to a different [zjit_jit_frame].
fn gen_write_jit_frame(asm: &mut Assembler, state: &FrameState) -> *const zjit_jit_frame {
    // The JIT frame describes the frame in the middle of a VM instruction, and VM opcode handler
    // bumps PC first thing on entry. So we put an advanced PC in the JIT frame.
    fn jit_frame_next_pc(state: &FrameState) -> *const VALUE {
        let opcode: usize = state.get_opcode().try_into().unwrap();
        unsafe { state.pc.add(insn_len(opcode).to_usize()) }
    }

    gen_incr_counter(asm, Counter::vm_write_jit_frame_count);
    asm_comment!(asm, "change JITFrame");
    let jit_frame = JITFrame::new_iseq(jit_frame_next_pc(state), state.iseq);
    asm.mov(Opnd::mem(64, NATIVE_BASE_PTR, jit_frame_slot_offset(state.depth)), Opnd::const_ptr(jit_frame));

    jit_frame
}

/// Save the current PC on the CFP as a preparation for calling a C function
/// that may allocate objects and trigger GC. Use gen_prepare_non_leaf_call()
/// if it may raise exceptions or call arbitrary methods.
///
/// Unlike YJIT, we don't need to save the stack slots to protect them from GC
/// because the backend spills all live registers onto the C stack on CCall.
/// However, to avoid marking uninitialized stack slots, this also updates SP,
/// which may have cfp->sp for a past frame or a past non-leaf call.
fn gen_prepare_call_with_gc(asm: &mut Assembler, state: &FrameState, leaf: bool) -> *const zjit_jit_frame {
    let jit_frame = gen_write_jit_frame(asm, state);
    gen_save_sp(asm, state.stack_size());
    if leaf {
        asm.expect_leaf_ccall(state.stack_size());
    }
    jit_frame
}

fn gen_prepare_leaf_call_with_gc(asm: &mut Assembler, state: &FrameState) {
    // In gen_prepare_call_with_gc(), we update cfp->sp for leaf calls too.
    //
    // Here, cfp->sp may be pointing to either of the following:
    //   1. cfp->sp for a past frame, which gen_push_frame() skips to initialize
    //   2. cfp->sp set by gen_prepare_non_leaf_call() for the current frame
    //
    // When (1), to avoid marking dead objects, we need to set cfp->sp for the current frame.
    // When (2), setting cfp->sp at gen_push_frame() and not updating cfp->sp here could lead to
    // keeping objects longer than it should, so we set cfp->sp at every call of this function.
    //
    // We use state.without_stack() to pass stack_size=0 to gen_save_sp() because we don't write
    // VM stack slots on leaf calls, which leaves those stack slots uninitialized. ZJIT keeps
    // live objects on the C stack, so they are protected from GC properly.
    gen_prepare_call_with_gc(asm, &state.without_stack(), true);
}

/// Save the current SP on the CFP
fn gen_save_sp(asm: &mut Assembler, stack_size: usize) {
    // Update cfp->sp which will be read by the interpreter. We also have the SP register in JIT
    // code, and ZJIT's codegen currently assumes the SP register doesn't move, e.g. gen_param().
    // So we don't update the SP register here. We could update the SP register to avoid using
    // an extra register for asm.lea(), but you'll need to manage the SP offset like YJIT does.
    gen_incr_counter(asm, Counter::vm_write_sp_count);
    asm_comment!(asm, "save SP to CFP: {}", stack_size);
    let cfp_sp = Opnd::mem(64, CFP, RUBY_OFFSET_CFP_SP);
    if stack_size == 0 {
        asm.mov(cfp_sp, SP);
    } else {
        let sp_addr = asm.lea(Opnd::mem(64, SP, stack_size as i32 * SIZEOF_VALUE_I32));
        asm.mov(cfp_sp, sp_addr);
    }
}

/// Spill the operand stack to `cfp->sp` memory.
fn gen_spill_stack(jit: &JITState, asm: &mut Assembler, function: &Function, state: &FrameState) {
    // This function does not call gen_save_sp() at the moment because
    // gen_send_without_block_direct() spills stack slots above SP for arguments.
    gen_incr_counter(asm, Counter::vm_write_stack_count);
    asm_comment!(asm, "spill stack");

    let mut offset = state.stack_size() as i32;
    // Whether the cursor is in a frame's locals area; see StackMapEntry::SkipVmEnvData.
    let mut locals_area = false;
    for entry in build_stack_map(jit, function, state) {
        match entry {
            // Skip over locals in stack memory
            StackMapEntry::Opnd(_) if locals_area => {
                offset -= 1;
            }
            StackMapEntry::Opnd(opnd) => {
                offset -= 1;
                asm.mov(Opnd::mem(64, SP, offset * SIZEOF_VALUE_I32), opnd);
            }
            StackMapEntry::Skip(skip) => {
                offset -= skip as i32;
            }
            StackMapEntry::SkipVmEnvData => {
                offset -= VM_ENV_DATA_SIZE as i32;
                locals_area = true;
            }
            StackMapEntry::PrevFrame { receiver } => {
                // The inlined callee's receiver slot, if any. Like Skip(receiver as usize),
                // but it also switches frames on the decoder side.
                offset -= i32::from(receiver);
                locals_area = false;
            }
            // Only gen_prepare_non_leaf_call() prepends this, and it doesn't spill.
            StackMapEntry::BasePtr { .. } => unreachable!("build_stack_map() does not emit BasePtr"),
        }
    }
}

/// Prepare for VM fallback helpers that read arguments from the VM stack.
fn gen_prepare_fallback_call(jit: &JITState, asm: &mut Assembler, function: &Function, state: &FrameState) {
    // Put the stack to memory as the interpreter opcode handler we'll call expects, then put a
    // JITFrame to match.
    gen_spill_stack(jit, asm, function, state);
    gen_prepare_non_leaf_call_with_operand_stack(jit, asm, function, state, OperandStack::AlreadySpilled);
}

/// Build entries for Ruby stack values that need materialization. The actual
/// JITFrame entries are encoded by the register allocator, where VReg locations
/// on the native stack are known.
fn build_stack_map(jit: &JITState, function: &Function, state: &FrameState) -> Vec<StackMapEntry> {
    let mut stack = Vec::new();
    let mut current_state = state.clone();
    loop {
        let to_entry = |insn_id| {
            let opnd = jit.get_opnd(insn_id);
            assert!(
                matches!(opnd, Opnd::Value(_) | Opnd::VReg { .. }),
                "FrameState should only reference Opnd::Value or Opnd::VReg, but got: {opnd:?}",
            );
            StackMapEntry::Opnd(opnd)
        };

        // Operand stack, top-down.
        stack.extend(current_state.stack().rev().copied().map(to_entry));
        // Frame environment data (me/cref, specval, flags) already lives in memory.
        // This entry also marks the start of the locals area.
        stack.push(StackMapEntry::SkipVmEnvData);
        // Locals, top-down (local[L-1] .. local[0]).
        let spilled_locals = current_state.spilled_locals();
        let mut run_of_spilled_locals = 0;
        for (idx, &insn_id) in current_state.locals().enumerate().rev() {
            // Skip spilled slots which are already initialized on entry.
            if spilled_locals.get(idx) {
                run_of_spilled_locals += 1;
            } else {
                if run_of_spilled_locals > 0 {
                    stack.push(StackMapEntry::Skip(run_of_spilled_locals));
                    run_of_spilled_locals = 0;
                }
                stack.push(to_entry(insn_id));
            }
        }
        if run_of_spilled_locals > 0 {
            stack.push(StackMapEntry::Skip(run_of_spilled_locals));
        }

        let Some(caller) = current_state.caller() else {
            break;
        };
        let caller_state = function.frame_state(caller);
        stack.push(StackMapEntry::PrevFrame { receiver: inlined_frame_has_receiver(&caller_state) });
        current_state = caller_state;
    }
    stack
}

/// Whether the stack map should carry this frame's own operand stack values.
#[derive(Clone, Copy, PartialEq)]
enum OperandStack {
    /// The operand stack lives in registers and native stack slots, so the stack
    /// map describes it and materialization writes it back.
    Describe,
    /// The operand stack is already spilled to VM stack memory by the caller of
    /// this routine, so the stack map only moves the cursor past it. See
    /// [gen_prepare_fallback_call()].
    AlreadySpilled,
}

/// Whether an inlined frame called from `caller_state` has its receiver in the VM stack slot below
/// its local table. A method call does, but an inlined block called by `invokeblock` doesn't.
fn inlined_frame_has_receiver(caller_state: &FrameState) -> bool {
    let caller_opcode = unsafe { rb_iseq_bare_opcode_at_pc(caller_state.iseq, caller_state.pc) } as u32;
    caller_opcode != YARVINSN_invokeblock
}

/// Prepare for calling a C function that may call an arbitrary method.
/// Use gen_prepare_leaf_call_with_gc() if the method is leaf but allocates objects.
fn gen_prepare_non_leaf_call(jit: &JITState, asm: &mut Assembler, function: &Function, state: &FrameState) {
    gen_prepare_non_leaf_call_with_operand_stack(jit, asm, function, state, OperandStack::Describe);
}

fn gen_prepare_non_leaf_call_with_operand_stack(
    jit: &JITState,
    asm: &mut Assembler,
    function: &Function,
    state: &FrameState,
    operand_stack: OperandStack,
) {
    // Anchor the stack map on a private copy of SP rather than on cfp->sp. The callee is free to
    // use the stack map after pushing through and moving cfp->sp (e.g. rb_funcall() + a raise in
    // vm_callee_setup_arg()).
    let stack_size = state.stack_size();
    let mut stack_map = vec![StackMapEntry::BasePtr {
        slot_index: jit.base_ptr_slot_index(state.depth),
        stack_size: stack_size.try_into().expect("stack size overflow"),
    }];
    let frame_entries = build_stack_map(jit, function, state);
    match operand_stack {
        OperandStack::Describe => stack_map.extend(frame_entries),
        OperandStack::AlreadySpilled => {
            // build_stack_map() emits this frame's operand stack first, top-down,
            // one entry per slot. Replace those entries with a cursor skip.
            if stack_size > 0 {
                stack_map.push(StackMapEntry::Skip(stack_size));
            }
            stack_map.extend(frame_entries.into_iter().skip(stack_size));
        }
    }
    let jit_frame = gen_prepare_call_with_gc(asm, state, false);

    // Remember the stack map in case it raises an exception
    // and the interpreter uses the stack for handling the exception
    asm.stack_map(stack_map, jit_frame, state.depth);
}

/// Frame metadata written by gen_push_frame()
struct ControlFrame {
    recv: Opnd,
    iseq: Option<IseqPtr>,
    cme: *const rb_callable_method_entry_t,
    frame_type: u32,
    /// The [`VM_ENV_DATA_INDEX_SPECVAL`] slot of the frame.
    /// For the type of frames we push, block handler or the parent EP.
    specval: lir::Opnd,
    /// Whether to write block_code = 0 at frame push time.
    /// True when the callee ISEQ may write to block_code (has send/invokesuper/invokeblock).
    write_block_code: bool,
    /// Number of caller arguments a forwardable callee (`def foo(...)`) keeps below
    /// the `...` local. `None` for non-forwardable callees.
    forwarded_argc: Option<usize>,
}

/// Compile an interpreter frame
fn gen_push_frame(asm: &mut Assembler, argc: usize, state: &FrameState, frame: ControlFrame) {
    // Locals are written by the callee frame on side-exits or non-leaf calls

    // See vm_push_frame() for details
    asm_comment!(asm, "push cme, specval, frame type");
    // ep[-2]: cref of cme
    let local_size = if let Some(iseq) = frame.iseq {
        (unsafe { get_iseq_body_local_table_size(iseq) }) as i32 + frame.forwarded_argc.unwrap_or(0) as i32
    } else {
        0
    };
    let ep_offset = state.stack().len() as i32 + local_size - argc as i32 + VM_ENV_DATA_SIZE as i32 - 1;
    // ep[-2]: CME
    asm.store(Opnd::mem(64, SP, (ep_offset - 2) * SIZEOF_VALUE_I32), VALUE::from(frame.cme).into());
    // ep[-1]: specval
    asm.store(Opnd::mem(64, SP, (ep_offset - 1) * SIZEOF_VALUE_I32), frame.specval);
    // ep[0]: ENV_FLAGS
    asm.store(Opnd::mem(64, SP, ep_offset * SIZEOF_VALUE_I32), frame.frame_type.into());

    // Write to the callee CFP
    fn cfp_opnd(offset: i32) -> Opnd {
        Opnd::mem(64, CFP, offset - (RUBY_SIZEOF_CONTROL_FRAME as i32))
    }

    asm_comment!(asm, "push callee control frame");

    if frame.iseq.is_some() {
        // PC, SP, and ISEQ are written lazily by the callee on side-exits, non-leaf calls, or GC.
        // cfp->jit_return will be written by gen_entry_point() on the callee after this frame push.
        if frame.write_block_code {
            asm_comment!(asm, "write block_code for iseq that may use it");
            asm.mov(cfp_opnd(RUBY_OFFSET_CFP_BLOCK_CODE), 0.into());
        }
    } else {
        // C frames don't have a PC and ISEQ in normal operation. ISEQ frames set PC on gen_write_jit_frame().
        // When runtime checks are enabled we poison the PC for C frames so accidental reads stand out.
        if let (None, Some(pc)) = (frame.iseq, PC_POISON) {
            asm.mov(Opnd::mem(64, CFP, RUBY_OFFSET_CFP_PC), Opnd::const_ptr(pc));
        }
        let new_sp = asm.lea(Opnd::mem(64, SP, (ep_offset + 1) * SIZEOF_VALUE_I32));
        asm.mov(cfp_opnd(RUBY_OFFSET_CFP_SP), new_sp);
        // block_code must be written explicitly because the interpreter reads
        // captured->code.ifunc directly from cfp->block_code (not through JITFrame).
        // Without this, stale data from a previous frame occupying this CFP slot
        // can be used as an ifunc pointer, causing a segfault.
        asm.mov(cfp_opnd(RUBY_OFFSET_CFP_BLOCK_CODE), 0.into());
        // C frames share a single static JITFrame (rb_zjit_c_frame). Setting
        // cfp->jit_return to the ZJIT_JIT_RETURN_C_FRAME sentinel tells
        // CFP_ZJIT_FRAME() to use that shared frame, so we don't need to
        // allocate a per-call JITFrame for C method pushes.
        asm.mov(cfp_opnd(RUBY_OFFSET_CFP_JIT_RETURN), (ZJIT_JIT_RETURN_C_FRAME as usize).into());
    }

    asm.mov(cfp_opnd(RUBY_OFFSET_CFP_SELF), frame.recv);
    let ep = asm.lea(Opnd::mem(64, SP, ep_offset * SIZEOF_VALUE_I32));
    asm.mov(cfp_opnd(RUBY_OFFSET_CFP_EP), ep);
}

/// Stack overflow check: skips the check when an enclosing depth-0 inline frame push or a
/// dominating depth-0 block already checked `function_stack_peak`.
fn gen_stack_overflow_check(jit: &mut JITState, asm: &mut Assembler, function: &Function, state: &FrameState, exit_state: &FrameState) {
    if state.depth > 0 {
        return;
    }
    let hir_block = asm.current_block().hir_block_id;
    if jit.stack_overflow_checked_at(hir_block) {
        return;
    }
    gen_stack_overflow_check_at(jit, asm, function, exit_state, jit.function_stack_peak);
    jit.stack_checked_blocks[hir_block.0 as usize] = true;
}

/// The offset from SP that gen_stack_overflow_check() compares CFP with.
fn stack_overflow_check_peak(stack_growth: usize) -> usize {
    // vm_push_frame() checks it against a decremented cfp, and CHECK_VM_STACK_OVERFLOW0
    // adds to the margin another control frame with `&bounds[1]`.
    const { assert!(RUBY_SIZEOF_CONTROL_FRAME % SIZEOF_VALUE == 0, "sizeof(rb_control_frame_t) is a multiple of sizeof(VALUE)"); }
    let cfp_growth = 2 * (RUBY_SIZEOF_CONTROL_FRAME / SIZEOF_VALUE);
    (cfp_growth + stack_growth) * SIZEOF_VALUE
}

/// Side-exit if CFP <= SP + peak_offset.
fn gen_stack_overflow_check_at(jit: &mut JITState, asm: &mut Assembler, function: &Function, state: &FrameState, peak_offset: usize) {
    asm_comment!(asm, "stack overflow check");
    let stack_limit = asm.lea(Opnd::mem(64, SP, peak_offset as i32));
    asm.cmp(CFP, stack_limit);
    asm.jbe(jit, side_exit(jit, function, state, StackOverflow));
}

/// The largest offset from the function's own SP that any frame push in the function needs.
/// A push from a frame at depth `d` compares CFP - d frames with SP + the sizes of the d
/// frames below it + its own peak.
fn function_stack_peak(function: &Function) -> usize {
    let mut max_peak = 0;
    for block_id in function.reverse_post_order() {
        for &insn_id in function.block(block_id).insns() {
            let (stack_growth, state) = match function.find_ref(insn_id) {
                &Insn::PushInlineFrame { iseq, state, .. } => {
                    let local_size = unsafe { get_iseq_body_local_table_size(iseq) }.to_usize();
                    (function.frame_state_ref(state).stack_size() + local_size + unsafe { get_iseq_body_stack_max(iseq) }.to_usize(), state)
                }
                Insn::CCallWithFrame(data) => (function.frame_state_ref(data.state).stack_size(), data.state),
                Insn::CCallVariadic(data) => (function.frame_state_ref(data.state).stack_size(), data.state),
                Insn::SendDirect(data) => {
                    let forwarded_argc = if unsafe { data.iseq.params().flags.forwardable() } { data.args.len() } else { 0 };
                    let local_size = unsafe { get_iseq_body_local_table_size(data.iseq) }.to_usize() + forwarded_argc;
                    (function.frame_state_ref(data.state).stack_size() + local_size + unsafe { get_iseq_body_stack_max(data.iseq) }.to_usize(), data.state)
                }
                &Insn::InvokeBlockIseqDirect { iseq, state, .. } => {
                    let local_size = unsafe { get_iseq_body_local_table_size(iseq) }.to_usize();
                    (function.frame_state_ref(state).stack_size() + local_size + unsafe { get_iseq_body_stack_max(iseq) }.to_usize(), state)
                }
                _ => continue,
            };
            let mut state = function.frame_state_ref(state);
            let mut peak = stack_overflow_check_peak(stack_growth) + state.depth * RUBY_SIZEOF_CONTROL_FRAME;
            // Add the SP offset of each inlined frame below, like gen_push_inline_frame() does.
            while let Some(caller) = state.caller() {
                let caller_state = function.frame_state_ref(caller);
                let local_size = unsafe { get_iseq_body_local_table_size(state.iseq) }.to_usize();
                peak += (caller_state.stack_size() + usize::from(inlined_frame_has_receiver(caller_state)) + local_size + VM_ENV_DATA_SIZE.to_usize()) * SIZEOF_VALUE;
                state = caller_state;
            }
            max_peak = max_peak.max(peak);
        }
    }
    max_peak
}

/// Convert ISEQ into High-level IR
fn compile_iseq(iseq: IseqPtr) -> Result<Function, CompileError> {
    compile_iseq_with_resume(iseq, None)
}

/// Convert ISEQ into High-level IR. With `resume: Some((insn_idx, stack_size))`, the only
/// entry resumes a frame at `insn_idx`. See [rb_zjit_resume_entry].
fn compile_iseq_with_resume(iseq: IseqPtr, resume: Option<(u16, u8)>) -> Result<Function, CompileError> {
    // Convert ZJIT instructions back to bare instructions
    unsafe { crate::cruby::rb_zjit_profile_disable(iseq) };

    // Reject ISEQs with very large temp stacks.
    // We cannot encode too large offsets to access locals in arm64.
    let stack_max = unsafe { rb_get_iseq_body_stack_max(iseq) };
    if stack_max >= i8::MAX as u32 {
        debug!("ISEQ stack too large: {stack_max}");
        return Err(CompileError::IseqStackTooLarge);
    }

    let function = trace_compile_phase("build_hir", ||
        crate::stats::with_time_stat(Counter::compile_hir_build_time_ns, || match resume {
            Some((insn_idx, stack_size)) => iseq_to_hir_resume(iseq, insn_idx, stack_size),
            None => iseq_to_hir(iseq),
        })
    );
    let mut function = match function {
        Ok(function) => function,
        Err(err) => {
            debug!("ZJIT: iseq_to_hir: {err:?}: {}", iseq_get_location(iseq, 0));
            return Err(CompileError::ParseError(err));
        }
    };
    if !get_option!(disable_hir_opt) {
        trace_compile_phase("optimize", || function.optimize());
    }
    function.dump_hir();
    // Compiling a resume entry leaves the profiles for the next version of the ISEQ alone.
    if resume.is_none() {
        let non_final_version = get_or_create_iseq_payload(iseq).versions.len() + 1 < max_iseq_versions();
        if non_final_version {
            reset_profiles_remaining(iseq);
        }
    }
    Ok(function)
}

/// Build a Target::SideExit
fn side_exit(jit: &JITState, function: &Function, state: &FrameState, reason: SideExitReason) -> Target {
    let exit = build_side_exit(jit, function, state);
    Target::SideExit(Box::new(SideExitTarget { exit, reason }))
}

/// Build a Target::SideExit that optionally triggers exit_recompile on the exit path.
fn side_exit_with_recompile(jit: &JITState, function: &Function, state: &FrameState, reason: SideExitReason, recompile: Option<Recompile>) -> Target {
    // Recompiling invalidates the ISEQ's current version, which a resume entry's version is not.
    let recompile = recompile.filter(|_| !unsafe { jit.version.as_ref() }.is_resume);
    let mut exit = build_side_exit(jit, function, state);
    exit.recompile = recompile.map(|_| SideExitRecompile {
        compiled_iseq: Opnd::Value(VALUE::from(jit.iseq())),
    });
    Target::SideExit(Box::new(SideExitTarget { exit, reason }))
}

/// Build a side-exit context
fn build_side_exit(jit: &JITState, function: &Function, state: &FrameState) -> SideExit {
    let stack_map = SideExitStackMap {
        stack: build_stack_map(jit, function, state),
        frame_depth: state.depth,
        jit_frame: PendingJITFrame::new_iseq(state.pc, state.iseq),
    };
    SideExit {
        pc: Opnd::const_ptr(state.pc),
        vm_stack_size: state.stack().len(),
        iseq: state.iseq,
        stack_map,
        recompile: None,
    }
}

#[cfg(target_arch = "x86_64")]
macro_rules! c_callable {
    ($(#[$outer:meta])*
    $vis:vis fn $f:ident $args:tt $(-> $ret:ty)? $body:block) => {
        $(#[$outer])*
        $vis extern "sysv64" fn $f $args $(-> $ret)? $body
    };
}
#[cfg(target_arch = "aarch64")]
macro_rules! c_callable {
    ($(#[$outer:meta])*
    $vis:vis fn $f:ident $args:tt $(-> $ret:ty)? $body:block) => {
        $(#[$outer])*
        $vis extern "C" fn $f $args $(-> $ret)? $body
    };
}
#[cfg(test)]
pub(crate) use c_callable;

c_callable! {
    /// Called from JIT side-exit code to invalidate an [`IseqVersion`] for recompilation.
    ///
    /// `compiled_iseq_raw` is the ISEQ that was actually compiled. For an exit out
    /// of inlined code, the inliner folds the callee's body into the outer ISEQ, so
    /// the outer ISEQ's version holds the failing guard and must be invalidated to
    /// force a recompile. For non-inlined code, it is the same as the frame ISEQ.
    ///
    /// The version gets invalidated after `--zjit-num-exits-until-invalidate` recompile exits.
    /// Invalidation resets the ISEQ's call counter and re-stubs incoming JIT-to-JIT calls,
    /// so every entry runs the profiling window in the interpreter before the next compile.
    pub(crate) fn exit_recompile(compiled_iseq_raw: VALUE) {
        // Fast check before taking the VM lock: skip if compiled_iseq's latest version is
        // invalidated, at the version limit, or kept because the code region is full.
        {
            let compiled_iseq: IseqPtr = compiled_iseq_raw.as_iseq();
            let payload = get_or_create_iseq_payload(compiled_iseq);
            let already_done = payload.versions.last()
                .map_or(false, |v| unsafe { v.as_ref() }.is_invalidated())
                || payload.versions.len() >= max_iseq_versions()
                || ZJITState::get_code_block().has_dropped_bytes();
            if already_done {
                return;
            }

            // Wait for the configured number of recompile exits before invalidation.
            payload.num_exits_until_invalidate = payload.num_exits_until_invalidate.saturating_sub(1);
            if payload.num_exits_until_invalidate > 0 {
                return;
            }
        }

        with_vm_lock_no_gc_disable(src_loc!(), || {
            let compiled_iseq: IseqPtr = compiled_iseq_raw.as_iseq();
            let payload = get_or_create_iseq_payload(compiled_iseq);
            if let Some(version) = payload.versions.last_mut() {
                let cb = ZJITState::get_code_block();
                invalidate_iseq_version(cb, compiled_iseq, version);
                cb.mark_all_executable();
            }
        });
    }
}

c_callable! {
    /// Generated code calls this function with the SysV calling convention. See [gen_function_stub].
    /// This function is expected to be called repeatedly when ZJIT fails to compile the stub.
    /// We should be able to compile most (if not all) function stubs by side-exiting at unsupported
    /// instructions, so this should be used primarily for cb.has_dropped_bytes() situations.
    fn function_stub_hit(iseq_call_ptr: *const c_void, cfp: CfpPtr, sp: *mut VALUE, ec: EcPtr) -> *const u8 {
        // Make sure cfp is ready to be scanned by other Ractors and GC before taking the barrier
        {
            // Borrow the IseqCall without touching its reference count: Rc counts aren't atomic, and
            // other Ractors may run this block for the same stub before we take the VM lock.
            let iseq_call = unsafe { &*(iseq_call_ptr as *const IseqCall) };
            let iseq = iseq_call.iseq.get();
            let opt_table = unsafe { iseq.opt_table_slice() };
            let entry_idx = iseq_call.jit_entry_idx.to_usize();
            let entry_insn_idx = opt_table.get(entry_idx)
                .unwrap_or_else(|| panic!("function_stub: opt_table out of bounds. {opt_table:?}, entry_idx={entry_idx}"))
                .as_u32();
            // gen_push_frame() doesn't set PC, ISEQ, or block_code, so we need to set them before exit.
            // function_stub_hit_body() may allocate and call gc_validate_pc(), so we always set PC and ISEQ.
            // Clear jit_return so the interpreter reads cfp->pc and cfp->iseq directly.
            // cfp->sp is set to the base pointer, so it needs to be fixed before exit.
            let pc = unsafe { rb_iseq_pc_at_idx(iseq, entry_insn_idx) };
            unsafe { rb_set_cfp_pc(cfp, pc) };
            unsafe { (*cfp)._iseq = iseq };
            unsafe { (*cfp).jit_return = std::ptr::null_mut() };
            unsafe { (*cfp).block_code = std::ptr::null() };
            let ec_cfp = unsafe { ec.byte_add(RUBY_OFFSET_EC_CFP as usize) as *mut CfpPtr };
            unsafe { *ec_cfp = cfp };
            unsafe { rb_set_cfp_sp(cfp, sp) };
        }

        let stub_hit = || {
            // Re-create the Rc inside the VM lock because IseqCall's interior
            // mutability (Cell<IseqPtr>) requires exclusive access.
            let iseq_call = unsafe { Rc::from_raw(iseq_call_ptr as *const IseqCall) };
            let iseq = iseq_call.iseq.get();
            let argc = iseq_call.argc;
            let num_opts_filled = iseq_call.jit_entry_idx;

            // JIT-to-JIT calls don't eagerly fill nils to non-parameter locals.
            // If we side-exit from function_stub_hit (before JIT code runs), we need to set them here.
            fn prepare_for_exit(iseq: IseqPtr, cfp: CfpPtr, sp: *mut VALUE, argc: u16, num_opts_filled: u16, compile_error: Option<&CompileError>) {
                unsafe {
                    // Caller frames are materialized by the materialize_exit trampoline before unwinding native frames.
                    // The current frame's pc and iseq are already set by function_stub_hit before this point.

                    // Set SP which gen_push_frame() doesn't set
                    rb_set_cfp_sp(cfp, sp);

                    let local_size = get_iseq_body_local_table_size(iseq).to_usize();
                    let params = iseq.params();
                    let params_size = params.size.to_usize();
                    let frame_base = sp.offset(-local_size_and_idx_to_bp_offset(local_size, 0) as isize);
                    let locals = slice::from_raw_parts_mut(frame_base, local_size);
                    // Fill nils to uninitialized (non-parameter) locals
                    locals.get_mut(params_size..).unwrap_or_default().fill(Qnil);

                    // SendDirect packs args without gaps for unfilled optionals.
                    // When we exit to the interpreter, we need to shift args right
                    // to create the gap and nil-fill the unfilled optional slots.
                    //
                    // Example: def target(req, a = a, b = b, kw:); target(1, kw: 2)
                    //   lead_num=1, opt_num=2, opts_filled=0, argc=2
                    //
                    //   locals[] as placed by SendDirect (argc=2, no gaps):
                    //     [req, kw_val, ?, ?, ?, ...]
                    //      0    1
                    //      ^----caller's args----^
                    //
                    //   locals[] expected by interpreter (params_size=4):
                    //     [req,  a,   b,  kw_val, ?, ...]
                    //      0     1    2   3
                    //            ^nil ^nil^--moved--^
                    //
                    //   gap_start = lead_num + opts_filled = 1
                    //   gap_end   = lead_num + opt_num     = 3
                    //   We move locals[gap_start..argc] to locals[gap_end..], then
                    //   nil-fill locals[gap_start..gap_end].
                    let opt_num: usize = params.opt_num.try_into().expect("ISEQ opt_num should be non-negative");
                    let opts_filled = num_opts_filled.to_usize();
                    let opts_unfilled = opt_num.saturating_sub(opts_filled);
                    if opts_unfilled > 0 {
                        // gen_function_stub spills the **kwrest argument to its own local, outside the packed args.
                        let argc = argc.to_usize() - usize::from(params.flags.has_kwrest());
                        let lead_num: usize = params.lead_num.try_into().expect("ISEQ lead_num should be non-negative");
                        let param_locals = &mut locals[..params_size];
                        // Gap of unspecified optional parameters
                        let gap_start = lead_num + opts_filled;
                        let gap_end = lead_num + opt_num;
                        // When there are arguments in the gap, shift them past the gap
                        let args_overlapping_gap = gap_start..argc;
                        if !args_overlapping_gap.is_empty() {
                            assert!(
                                gap_end.checked_add(args_overlapping_gap.len())
                                    .is_some_and(|new_end| new_end <= param_locals.len()) ,
                                "shift past gap out-of-bounds. params={params:#?} args_overlapping_gap={args_overlapping_gap:?}"
                            );
                            param_locals.copy_within(args_overlapping_gap, gap_end);
                        }
                        // Nil-fill the now-vacant optional parameter slots
                        param_locals[gap_start..gap_end].fill(Qnil);
                    }
                }

                // Increment a compile error counter for --zjit-stats
                if let Some(compile_error) = compile_error {
                    if get_option!(stats) {
                        incr_counter_by(exit_counter_for_compile_error(compile_error), 1);
                    }
                }
            }

            // If we already know we can't compile the ISEQ, or there is insufficient native
            // stack space, fail early without cb.mark_all_executable() or disabling GC.
            let cb = ZJITState::get_code_block();
            let native_stack_full = unsafe { rb_ec_stack_check(ec as _) } != 0;
            // A call from JIT code compiles the callee here, not in rb_zjit_iseq_gen_entry_point(), so
            // record the lexical scope of the callee frame here as well for its folded constant paths.
            update_cref(iseq, unsafe { rb_zjit_frame_cref(cfp) });
            let payload = get_or_create_iseq_payload(iseq);
            // cfp is the callee's (this ISEQ's) frame here, so its method entry gives
            // the owning class and thus whether `self` is always a heap object.
            let cme = unsafe { rb_vm_frame_method_entry(cfp) };
            payload.self_is_heap_object = !cme.is_null()
                && iseq_self_is_heap_object(iseq, unsafe { (*cme).owner });
            let last_status = payload.versions.last().map(|version| &unsafe { version.as_ref() }.status);

            // If the callee is already compiled, patch this stub to jump to it directly without
            // disabling GC (which would finish lazy sweeping) and even if the code region is full
            // (regenerating an existing stub overwrites it in place).
            if !native_stack_full {
                if let Some(IseqStatus::Compiled(code_ptrs)) = last_status {
                    let start_ptr = code_ptrs.start_ptr;
                    let jit_entry_ptr = code_ptrs.jit_entry_ptrs[iseq_call.jit_entry_idx.to_usize()];
                    unsafe { rb_zjit_iseq_set_jit_entry(iseq, start_ptr.raw_ptr(cb) as *mut c_void); }
                    let code_addr = jit_entry_ptr.raw_ptr(cb);
                    trace_compile_phase("compile_stub", || {
                        iseq_call.regenerate(cb, |asm| {
                            asm_comment!(asm, "call compiled function: {}", iseq_get_location(iseq, 0));
                            asm.ccall_into(C_RET_OPND, code_addr, vec![]);
                        });
                    });
                    if let Some(version) = payload.versions.last_mut() {
                        unsafe { version.as_mut() }.incoming.push(iseq_call);
                    }
                    cb.mark_all_executable();
                    return jit_entry_ptr.raw_ptr(cb);
                }
            }

            let compile_error = match last_status {
                // Checked first: running the callee in the interpreter needs the native stack too
                _ if native_stack_full => {
                    incr_counter!(skipped_native_stack_full);
                    Some(&CompileError::NativeStackTooLarge)
                },
                Some(IseqStatus::CantCompile(err)) => Some(err),
                _ if !can_start_compile() => Some(&CompileError::OutOfMemory),
                _ if payload.versions.len() >= max_iseq_versions() => Some(&CompileError::IseqVersionLimitReached),
                _ => None,
            };
            if let Some(compile_error) = compile_error {
                // We'll use this Rc again, so increment the ref count decremented by from_raw.
                unsafe { Rc::increment_strong_count(iseq_call_ptr as *const IseqCall); }

                prepare_for_exit(iseq, cfp, sp, argc, num_opts_filled, Some(compile_error));
                return stub_fallback_for_compile_error(compile_error).raw_ptr(cb);
            }

            // Run the callee in the interpreter until it collects enough profiles. Return its
            // result to the caller instead of exiting the caller to the interpreter as well,
            // which would leave the rest of the caller, e.g. a long loop, to the interpreter.
            if !unsafe { rb_zjit_iseq_has_profiled_enough(iseq) } {
                // Preserve the reference owned by the stub when iseq_call is dropped.
                unsafe { Rc::increment_strong_count(iseq_call_ptr as *const IseqCall); }
                prepare_for_exit(iseq, cfp, sp, argc, num_opts_filled, None);
                return ZJITState::get_exec_callee_trampoline().raw_ptr(cb);
            }

            // Otherwise, attempt to compile the ISEQ. A compile needs the GC disabled (see with_vm_lock()),
            // so only disable GC right here once we know we are actually compiling.
            let gc_disabled = unsafe { rb_gc_disable() }.test();
            let code_ptr = with_compile_time_stat(compile_time_ns, || function_stub_hit_body(cb, &iseq_call));
            if !gc_disabled {
                unsafe { rb_gc_enable(); }
            }
            if code_ptr.is_ok() {
                if let Some(version) = payload.versions.last_mut() {
                    unsafe { version.as_mut() }.incoming.push(iseq_call);
                }
            }
            let code_ptr = code_ptr.unwrap_or_else(|compile_error| {
                // We'll use this Rc again, so increment the ref count decremented by from_raw.
                unsafe { Rc::increment_strong_count(iseq_call_ptr as *const IseqCall); }

                prepare_for_exit(iseq, cfp, sp, argc, num_opts_filled, Some(&compile_error));
                stub_fallback_for_compile_error(&compile_error)
            });
            cb.mark_all_executable();
            code_ptr.raw_ptr(cb)
        };

        // Keep GC enabled across the fast paths above (already compiled, unprofiled, can't compile,
        // region full) so stub hits don't finish lazy sweeping via rb_gc_disable().
        with_vm_lock_no_gc_disable(src_loc!(), stub_hit)
    }
}

/// Where a function stub sends a call whose callee can't be compiled. The frame has been prepared
/// for the interpreter by prepare_for_exit().
///
/// Most compile errors don't go away by retrying: the ISEQ is CantCompile, or the code region is
/// full. Exiting the caller for them would make every later call from the caller's JIT code hit the
/// stub and exit the caller again, so run just the callee in the interpreter and return its result
/// to the caller. A full native stack is transient, so that one still exits the caller, letting the
/// interpreter unwind or raise SystemStackError.
fn stub_fallback_for_compile_error(compile_error: &CompileError) -> CodePtr {
    if matches!(compile_error, CompileError::NativeStackTooLarge) {
        ZJITState::get_materialize_exit_trampoline_with_counter()
    } else {
        incr_counter!(function_stub_interp_after_compile_error);
        ZJITState::get_exec_callee_trampoline()
    }
}

/// Compile an ISEQ for a function stub
fn function_stub_hit_body(cb: &mut CodeBlock, iseq_call: &IseqCallRef) -> Result<CodePtr, CompileError> {
    // Compile the stubbed ISEQ
    let IseqCodePtrs { start_ptr, jit_entry_ptrs } = gen_iseq(cb, iseq_call.iseq.get(), None).inspect_err(|err| {
        debug!("{err:?}: gen_iseq failed: {}", iseq_get_location(iseq_call.iseq.get(), 0));
    })?;

    // The compile above generated the interpreter entry along with the JIT-to-JIT entries, so install it now.
    unsafe { rb_zjit_iseq_set_jit_entry(iseq_call.iseq.get(), start_ptr.raw_ptr(cb) as *mut c_void); }

    // Update the stub to call the code pointer
    let jit_entry_ptr = jit_entry_ptrs[iseq_call.jit_entry_idx.to_usize()];
    let code_addr = jit_entry_ptr.raw_ptr(cb);
    let iseq = iseq_call.iseq.get();
    trace_compile_phase("compile_stub", || {
        iseq_call.regenerate(cb, |asm| {
            asm_comment!(asm, "call compiled function: {}", iseq_get_location(iseq, 0));
            asm.ccall_into(C_RET_OPND, code_addr, vec![]);
        });
    });

    Ok(jit_entry_ptr)
}

/// Compile a stub for an ISEQ called by SendDirect
fn gen_function_stub(cb: &mut CodeBlock, iseq_call: IseqCallRef) -> Result<CodePtr, CompileError> {
    let (mut asm, scratch_reg) = Assembler::new_with_scratch_reg();
    asm.new_block_without_id("gen_function_stub");
    asm_comment!(asm, "Stub: {}", iseq_get_location(iseq_call.iseq.get(), 0));

    // If the stubbed ISEQ fails to compile, function_stub_hit exits to the
    // interpreter with this callee frame. Direct JIT-to-JIT calls pass arguments
    // in C argument registers and the rest on the native stack, so spill the
    // packed argument locals first. prepare_for_exit() will reshape these around
    // any optional positional gaps.
    let argc = iseq_call.argc.to_usize();
    let local_size = unsafe { get_iseq_body_local_table_size(iseq_call.iseq.get()) }.to_usize();

    // Mirror the argument layout of gen_send_direct: self, then the packed
    // positional and keyword arguments, the **kwrest Hash, and the block handler if they exist.
    // TODO: Unify the argument order to avoid having to manually keep in sync
    let params = unsafe { iseq_call.iseq.get().params() };
    let block_spill = params.flags.has_block().then(|| {
        let block_local_idx: usize = params.block_start.try_into()
            .expect("ISEQ block_start should be non-negative");
        (argc + 1, block_local_idx) // +1 for self
    });
    // The **kwrest argument comes last, but its local sits past the hidden kw_bits local.
    let kwrest_spill = params.flags.has_kwrest().then(|| {
        let kwrest_local_idx: usize = unsafe { rb_get_iseq_body_param_kw_rest_start(iseq_call.iseq.get()) }.try_into()
            .expect("ISEQ keyword rest_start should be non-negative");
        (argc, kwrest_local_idx) // +1 for self, -1 for the last argument
    });
    let packed_argc = argc - usize::from(kwrest_spill.is_some());

    let spills = (0..packed_argc).map(|arg_idx| (arg_idx + 1, arg_idx)) // +1 for self
        .chain(kwrest_spill)
        .chain(block_spill);
    for (c_arg_idx, local_idx) in spills {
        let src = match lir::c_arg_location(c_arg_idx) {
            CArgLocation::Reg(reg) => reg,
            CArgLocation::StackSlot(slot) => {
                // The stub runs before any frame setup, so stack-passed arguments
                // sit right above the return address (x86_64) or right at the
                // native SP (arm64, where the return address is in a register).
                let ret_addr_bytes = if cfg!(target_arch = "x86_64") { SIZEOF_VALUE_I32 } else { 0 };
                asm.load_into(scratch_reg, Opnd::mem(64, NATIVE_STACK_PTR, ret_addr_bytes + slot as i32 * SIZEOF_VALUE_I32));
                scratch_reg
            }
        };
        asm.store(
            Opnd::mem(64, SP, -local_size_and_idx_to_bp_offset(local_size, local_idx) * SIZEOF_VALUE_I32),
            src,
        );
    }

    // Call function_stub_hit using the shared trampoline. See `gen_function_stub_hit_trampoline`.
    // Use load_into instead of mov, which is split on arm64, to avoid clobbering ALLOC_REGS.
    asm.load_into(scratch_reg, Opnd::const_ptr(Rc::into_raw(iseq_call)));
    asm.cpush(scratch_reg);
    asm.jmp(ZJITState::get_function_stub_hit_trampoline().into());

    asm.compile(cb).map(|(code_ptr, gc_offsets)| {
        assert_eq!(gc_offsets.len(), 0);
        code_ptr
    })
}

/// Generate a trampoline that is used when a function stub is called.
/// See [gen_function_stub] for how it's used.
pub fn gen_function_stub_hit_trampoline(cb: &mut CodeBlock) -> Result<CodePtr, CompileError> {
    let (mut asm, scratch_reg) = Assembler::new_with_scratch_reg();
    asm.new_block_without_id("function_stub_hit_trampoline");
    asm_comment!(asm, "function_stub_hit trampoline");

    asm.cpop_into(scratch_reg);

    // Maintain alignment for x86_64, and set up a frame for arm64 properly
    asm.frame_setup(&[]);

    asm_comment!(asm, "preserve argument registers");

    for pair in ALLOC_REGS.chunks(2) {
        match *pair {
            [reg0, reg1] => {
                asm.cpush_pair(Opnd::Reg(reg0), Opnd::Reg(reg1));
            }
            [reg] => {
                asm.cpush(Opnd::Reg(reg));
            }
            _ => unreachable!("chunks(2)")
        }
    }
    if cfg!(target_arch = "x86_64") && ALLOC_REGS.len() % 2 == 1 {
        asm.cpush(Opnd::Reg(ALLOC_REGS[0])); // maintain alignment for x86_64
    }

    // We can't directly pass the scratch register in to the ccall because
    // we're going to have parallel move automatically handle coping registers
    // in to the C calling convention and the parallel move algorithm needs
    // a scratch register to break any cycles.  If we use the scratch register
    // as a C call parameter, then parallel move wouldn't be able to break
    // cycles without clobbering something
    asm.mov(C_ARG_OPNDS[0], scratch_reg);
    // Compile the stubbed ISEQ
    let jump_addr = asm_ccall!(asm, function_stub_hit, C_ARG_OPNDS[0], CFP, SP, EC);
    asm.mov(scratch_reg, jump_addr);

    asm_comment!(asm, "restore argument registers");
    if cfg!(target_arch = "x86_64") && ALLOC_REGS.len() % 2 == 1 {
        asm.cpop_into(Opnd::Reg(ALLOC_REGS[0]));
    }

    for pair in ALLOC_REGS.chunks(2).rev() {
        match *pair {
            [reg] => {
                asm.cpop_into(Opnd::Reg(reg));
            }
            [reg0, reg1] => {
                asm.cpop_pair_into(Opnd::Reg(reg1), Opnd::Reg(reg0));
            }
            _ => unreachable!("chunks(2)")
        }
    }

    // Discard the current frame since the JIT function will set it up again
    asm.frame_teardown(&[]);

    // Jump to scratch_reg so that cpop_into() doesn't clobber it
    asm.jmp_opnd(scratch_reg);

    asm.compile(cb).map(|(code_ptr, gc_offsets)| {
        assert_eq!(gc_offsets.len(), 0);
        perf::register_current_code_range(cb, "function_stub_hit trampoline", code_ptr);
        code_ptr
    })
}

/// Generate a trampoline that is used when a function exits without restoring PC and the stack
pub fn gen_exit_trampoline(cb: &mut CodeBlock) -> Result<CodePtr, CompileError> {
    let mut asm = Assembler::new();
    asm.new_block_without_id("exit_trampoline");

    asm_comment!(asm, "side-exit trampoline");
    asm.frame_teardown(&[]); // matching the setup in gen_entry_point()
    asm.cret(Qundef.into());

    asm.compile(cb).map(|(code_ptr, gc_offsets)| {
        assert_eq!(gc_offsets.len(), 0);
        perf::register_current_code_range(cb, "exit trampoline", code_ptr);
        code_ptr
    })
}

/// Generate the trampoline that a function stub jumps to in order to run the callee in the
/// interpreter. Like the compiled callee would, it returns the callee's result to the JIT-to-JIT
/// call, with the callee frame popped, so that the caller keeps running its JIT code.
pub fn gen_exec_callee_trampoline(cb: &mut CodeBlock) -> Result<CodePtr, CompileError> {
    unsafe extern "C" {
        fn rb_zjit_exec_callee_frame(ec: EcPtr) -> VALUE;
    }

    let mut asm = Assembler::new();
    asm.new_block_without_id("exec_callee_trampoline");
    asm.frame_setup(&[]); // like the entry of a compiled callee

    asm_comment!(asm, "run the callee frame in the interpreter");
    let ret = asm_ccall!(asm, rb_zjit_exec_callee_frame, EC);

    // The interpreter has popped the callee frame and set ec->cfp. Pop it from CFP like gen_return().
    asm_comment!(asm, "pop stack frame");
    let incr_cfp = asm.add(CFP, RUBY_SIZEOF_CONTROL_FRAME.into());
    asm.mov(CFP, incr_cfp);

    asm.load_into(C_RET_OPND, ret);
    asm.frame_teardown(&[]);
    asm.cret(C_RET_OPND);

    asm.compile(cb).map(|(code_ptr, gc_offsets)| {
        assert_eq!(gc_offsets.len(), 0);
        perf::register_current_code_range(cb, "exec_callee trampoline", code_ptr);
        code_ptr
    })
}

/// Generate a trampoline that materializes ZJIT frames before unwinding native frames.
pub fn gen_materialize_exit_trampoline(cb: &mut CodeBlock, exit_trampoline: CodePtr) -> Result<CodePtr, CompileError> {
    unsafe extern "C" {
        fn rb_zjit_materialize_frames(ec: EcPtr, cfp: CfpPtr);
    }

    let mut asm = Assembler::new();
    asm.new_block_without_id("materialize_exit_trampoline");
    gen_count_side_exit(&mut asm);

    asm_comment!(asm, "materialize ZJIT frames");
    asm_ccall!(asm, rb_zjit_materialize_frames, EC, CFP);
    asm.jmp(Target::CodePtr(exit_trampoline));

    asm.compile(cb).map(|(code_ptr, gc_offsets)| {
        assert_eq!(gc_offsets.len(), 0);
        perf::register_current_code_range(cb, "materialize_exit trampoline", code_ptr);
        code_ptr
    })
}

/// Generate a trampoline for function stub exits on compile errors. It increments
/// exit_compile_error with --zjit-stats and jumps to materialize_exit_trampoline.
pub fn gen_materialize_exit_trampoline_with_counter(cb: &mut CodeBlock, materialize_exit_trampoline: CodePtr) -> Result<CodePtr, CompileError> {
    let mut asm = Assembler::new();
    asm.new_block_without_id("materialize_exit_trampoline_with_counter");

    asm_comment!(asm, "function stub exit trampoline");
    gen_incr_exit_counter(&mut asm, exit_compile_error);
    asm.jmp(Target::CodePtr(materialize_exit_trampoline));

    asm.compile(cb).map(|(code_ptr, gc_offsets)| {
        assert_eq!(gc_offsets.len(), 0);
        perf::register_current_code_range(cb, "materialize_exit_with_counter trampoline", code_ptr);
        code_ptr
    })
}

/// Reserve native stack space and write operands into it.
fn gen_push_opnds(jit: &JITState, asm: &mut Assembler, opnds: &[Opnd]) -> lir::Opnd {
    let argv = if opnds.len() > 0 {
        // Make sure the Assembler will reserve a sufficient stack size for given opnds
        asm_comment!(asm, "allocate space on C stack for {} values", opnds.len());
        asm.alloc_stack(jit, opnds.len())
    } else {
        asm_comment!(asm, "no opnds to allocate");
        Opnd::UImm(0)
    };

    gen_write_operands(asm, opnds, argv);

    argv
}

/// Write operands into stack slots previously reserved by asm.alloc_stack().
fn gen_write_operands(asm: &mut Assembler, opnds: &[Opnd], stack: lir::Opnd) {
    for (idx, &opnd) in opnds.iter().enumerate() {
        asm.mov(Opnd::mem(VALUE_BITS, stack, idx as i32 * SIZEOF_VALUE_I32), opnd);
    }
}

fn gen_toregexp(jit: &mut JITState, asm: &mut Assembler, function: &Function, opt: usize, values: Vec<Opnd>, state: &FrameState) -> Opnd {
    gen_prepare_non_leaf_call(jit, asm, function, state);

    let first_opnd_ptr = gen_push_opnds(jit, asm, &values);
    asm_ccall!(asm, rb_reg_new_from_values, values.len().into(), first_opnd_ptr, opt.into())
}

fn gen_string_concat(jit: &mut JITState, asm: &mut Assembler, function: &Function, strings: Vec<Opnd>, state: &FrameState) -> Opnd {
    gen_prepare_non_leaf_call(jit, asm, function, state);

    let first_string_ptr = gen_push_opnds(jit, asm, &strings);
    asm_ccall!(asm, rb_str_concat_literals, strings.len().into(), first_string_ptr)
}

// Generate RSTRING_PTR
fn get_string_ptr(asm: &mut Assembler, string: Opnd) -> Opnd {
    asm_comment!(asm, "get string pointer for embedded or heap");
    let string = asm.load_mem(string);
    let flags = Opnd::mem(VALUE_BITS, string, RUBY_OFFSET_RBASIC_FLAGS);
    asm.test(flags, (RSTRING_NOEMBED as u64).into());
    let heap_ptr = asm.load(Opnd::mem(
        usize::BITS as u8,
        string,
        RUBY_OFFSET_RSTRING_AS_HEAP_PTR,
    ));
    // Load the address of the embedded array
    // (struct RString *)(obj)->as.ary
    let ary = asm.lea(Opnd::mem(VALUE_BITS, string, RUBY_OFFSET_RSTRING_AS_ARY));
    asm.csel_nz(heap_ptr, ary)
}

fn gen_string_coderange(jit: &mut JITState, asm: &mut Assembler, string: Opnd, cached: Opnd) -> Opnd {
    let hir_block_id = asm.current_block().hir_block_id;
    let rpo_idx = asm.current_block().rpo_index;
    let result_block = asm.new_block(hir_block_id, false, rpo_idx);
    let result_edge = |coderange| Target::Block(Box::new(lir::BranchEdge {
        target: result_block,
        args: vec![coderange],
    }));

    // If the code range is unknown, we need to scan the string to compute it.
    asm.cmp(cached, RUBY_ENC_CODERANGE_UNKNOWN.into());
    asm.jne(jit, result_edge(cached));

    // Scan the string for the code range. The string's flag bits will update with the code range value.
    let scanned = asm_ccall!(asm, rbimpl_enc_str_coderange_scan, string);
    let scanned = asm.and(scanned, RUBY_ENC_CODERANGE_MASK.to_usize().into());
    asm.jmp(result_edge(scanned));

    asm.set_current_block(result_block);
    let label = jit.get_label(asm, result_block, hir_block_id);
    asm.write_label(label);
    let param = asm.new_block_param(VALUE_BITS);
    asm.current_block().add_parameter(param);
    param
}

fn gen_string_getbyte(asm: &mut Assembler, string: Opnd, index: Opnd) -> Opnd {
    let string_ptr = get_string_ptr(asm, string);
    // TODO(max): Use SIB indexing here once the backend supports it
    let string_ptr = asm.add(string_ptr, index);
    let byte = asm.load(Opnd::mem(8, string_ptr, 0));
    // Zero-extend the byte to 64 bits
    let byte = byte.with_num_bits(64);
    let byte = asm.and(byte, 0xFF.into());
    // Tag the byte
    let byte = asm.lshift(byte, Opnd::UImm(1));
    asm.or(byte, Opnd::UImm(1))
}

fn gen_string_byteslice(asm: &mut Assembler, string: Opnd, beg: Opnd, len: Opnd, state: &FrameState) -> Opnd {
    gen_prepare_leaf_call_with_gc(asm, state);
    asm_ccall!(asm, rb_str_byte_substr, string, beg, len)
}

fn gen_string_setbyte_fixnum(asm: &mut Assembler, string: Opnd, index: Opnd, value: Opnd) -> Opnd {
    // rb_str_setbyte is not leaf, but we guard types, index ranges, and string flags in HIR
    asm_ccall!(asm, rb_str_setbyte, string, index, value)
}

fn gen_string_append(jit: &mut JITState, asm: &mut Assembler, function: &Function, string: Opnd, val: Opnd, state: &FrameState) -> Opnd {
    // STR_DEPENDANT_MASK in string.c (FL_FREEZE | STR_TMPLOCK | STR_CHILLED | STR_SHARED | STR_NOFREE): the
    // receiver must be made independent or is not modifiable.
    const STR_DEPENDANT_MASK: u64 = (RUBY_FL_FREEZE | RUBY_FL_USER7 | RUBY_FL_USER2 | RUBY_FL_USER0 | RUBY_FL_USER18) as u64;
    // Encodings that rb_str_enc_fastpath() accepts. They are ASCII-compatible and terminated by one byte.
    const FASTPATH_ENCODING_LIMIT: u64 = ((RUBY_ENCINDEX_US_ASCII as u64) + 1) << RUBY_ENCODING_SHIFT;
    const _: () = assert!(RUBY_ENCINDEX_ASCII_8BIT < RUBY_ENCINDEX_US_ASCII && RUBY_ENCINDEX_UTF_8 < RUBY_ENCINDEX_US_ASCII);

    let hir_block_id = asm.current_block().hir_block_id;
    let rpo_idx = asm.current_block().rpo_index;
    let check_capa_block = asm.new_block(hir_block_id, false, rpo_idx);
    let not_7bit_block = asm.new_block(hir_block_id, false, rpo_idx);
    let fast_block = asm.new_block(hir_block_id, false, rpo_idx);
    let slow_block = asm.new_block(hir_block_id, false, rpo_idx);
    let result_block = asm.new_block(hir_block_id, false, rpo_idx);
    let edge = |target| Target::Block(Box::new(lir::BranchEdge { target, args: vec![] }));

    // Copy the bytes in JIT code when the receiver has room and keeps its coderange, i.e. a 7-bit
    // argument to a non-broken receiver, or same encodings with an unknown or both-valid coderange.
    asm_comment!(asm, "<< on strings");
    let string = asm.load_mem(string);
    let val = asm.load_mem(val);
    let recv_flags = asm.load(Opnd::mem(VALUE_BITS, string, RUBY_OFFSET_RBASIC_FLAGS));
    let other_flags = asm.load(Opnd::mem(VALUE_BITS, val, RUBY_OFFSET_RBASIC_FLAGS));
    let recv_kind = asm.and(recv_flags, Opnd::UImm(STR_DEPENDANT_MASK | RSTRING_NOEMBED as u64));
    asm.cmp(recv_kind, Opnd::UImm(RSTRING_NOEMBED as u64));
    asm.jne(jit, edge(slow_block));
    let recv_encoding = asm.and(recv_flags, Opnd::UImm(RUBY_ENCODING_MASK as u64));
    asm.cmp(recv_encoding, Opnd::UImm(FASTPATH_ENCODING_LIMIT));
    asm.jge(jit, edge(slow_block));
    let recv_cr = asm.and(recv_flags, Opnd::UImm(RUBY_ENC_CODERANGE_MASK as u64));
    let other_cr = asm.and(other_flags, Opnd::UImm(RUBY_ENC_CODERANGE_MASK as u64));
    asm.cmp(other_cr, Opnd::UImm(RUBY_ENC_CODERANGE_7BIT as u64));
    asm.jne(jit, edge(not_7bit_block));
    // A 7-bit argument keeps the receiver's encoding only if it's ASCII-compatible as well
    let other_encoding = asm.and(other_flags, Opnd::UImm(RUBY_ENCODING_MASK as u64));
    asm.cmp(other_encoding, Opnd::UImm(FASTPATH_ENCODING_LIMIT));
    asm.jge(jit, edge(slow_block));
    asm.cmp(recv_cr, Opnd::UImm(RUBY_ENC_CODERANGE_BROKEN as u64));
    asm.je(jit, edge(slow_block));
    asm.jmp(edge(check_capa_block));

    asm.set_current_block(not_7bit_block);
    let label = jit.get_label(asm, not_7bit_block, hir_block_id);
    asm.write_label(label);
    let flags_xor = asm.xor(recv_flags, other_flags);
    asm.test(flags_xor, Opnd::UImm(RUBY_ENCODING_MASK as u64));
    asm.jnz(jit, edge(slow_block));
    asm.test(recv_cr, recv_cr);
    asm.jz(jit, edge(check_capa_block));
    asm.cmp(recv_cr, Opnd::UImm(RUBY_ENC_CODERANGE_VALID as u64));
    asm.jne(jit, edge(slow_block));
    asm.cmp(other_cr, Opnd::UImm(RUBY_ENC_CODERANGE_VALID as u64));
    asm.jne(jit, edge(slow_block));
    asm.jmp(edge(check_capa_block));

    asm.set_current_block(check_capa_block);
    let label = jit.get_label(asm, check_capa_block, hir_block_id);
    asm.write_label(label);
    let recv_len = asm.load(Opnd::mem(VALUE_BITS, string, RUBY_OFFSET_RSTRING_LEN));
    let other_len = asm.load(Opnd::mem(VALUE_BITS, val, RUBY_OFFSET_RSTRING_LEN));
    let new_len = asm.add(recv_len, other_len);
    let capa = asm.load(Opnd::mem(VALUE_BITS, string, RUBY_OFFSET_RSTRING_AS_HEAP_AUX_CAPA));
    asm.cmp(capa, new_len);
    asm.jl(jit, edge(slow_block));
    asm.jmp(edge(fast_block));

    asm.set_current_block(fast_block);
    let label = jit.get_label(asm, fast_block, hir_block_id);
    asm.write_label(label);
    let recv_ptr = asm.load(Opnd::mem(VALUE_BITS, string, RUBY_OFFSET_RSTRING_AS_HEAP_PTR));
    let dst = asm.add(recv_ptr, recv_len);
    // The heap pointer field overlaps the embedded bytes, so it's fine to load either way
    let other_heap_ptr = asm.load(Opnd::mem(VALUE_BITS, val, RUBY_OFFSET_RSTRING_AS_HEAP_PTR));
    let other_embed_ptr = asm.lea(Opnd::mem(VALUE_BITS, val, RUBY_OFFSET_RSTRING_AS_ARY));
    asm.test(other_flags, Opnd::UImm(RSTRING_NOEMBED as u64));
    let src = asm.csel_nz(other_heap_ptr, other_embed_ptr);
    // Copying the receiver into itself is fine: the source ends where the destination starts.
    asm_ccall!(asm, memcpy, dst, src, other_len);
    asm.store(Opnd::mem(VALUE_BITS, string, RUBY_OFFSET_RSTRING_LEN), new_len);
    let term_ptr = asm.add(recv_ptr, new_len);
    asm.store(Opnd::mem(8, term_ptr, 0), Opnd::UImm(0));
    asm.jmp(edge(result_block));

    // Otherwise, call rb_str_buf_append(), which rb_str_concat() is with a string argument
    asm.set_current_block(slow_block);
    let label = jit.get_label(asm, slow_block, hir_block_id);
    asm.write_label(label);
    gen_prepare_non_leaf_call(jit, asm, function, state);
    asm_ccall!(asm, rb_str_buf_append, string, val);
    asm.jmp(edge(result_block));

    asm.set_current_block(result_block);
    let label = jit.get_label(asm, result_block, hir_block_id);
    asm.write_label(label);

    // Every path appends to the receiver, which is the return value
    string
}

fn gen_string_append_codepoint(jit: &mut JITState, asm: &mut Assembler, function: &Function, string: Opnd, val: Opnd, state: &FrameState) -> Opnd {
    gen_prepare_non_leaf_call(jit, asm, function, state);
    asm_ccall!(asm, rb_jit_str_concat_codepoint, string, val)
}

fn gen_load_fixnum(asm: &mut Assembler, ptr: Opnd, num_bytes: usize, byteswap: bool) -> Opnd {
    let num_bits = (num_bytes * 8) as u8;
    let value = asm.load(Opnd::mem(num_bits, ptr, 0));

    let value = if byteswap {
        asm.byteswap(value.with_num_bits(num_bits))
    } else {
        value
    };

    // x86 loads and swaps narrower than 32 bits leave the rest of the register
    // alone, so mask before tagging.
    let value = value.with_num_bits(64);
    let value = match num_bits {
        8 => asm.and(value, 0xFF.into()),
        16 => asm.and(value, 0xFFFF.into()),
        32 => value,
        bits => unreachable!("Invalid number of bits. {}", bits)
    };

    // Tag the value
    let value = asm.lshift(value, Opnd::UImm(1));
    asm.or(value, Opnd::UImm(RUBY_FIXNUM_FLAG as u64))
}

/// Generate a JIT entry that just increments exit_compilation_failure and exits
fn gen_compile_error_counter(cb: &mut CodeBlock, compile_error: &CompileError) -> Result<CodePtr, CompileError> {
    let mut asm = Assembler::new();
    asm.new_block_without_id("compile_error_counter");
    // This entry returns to the interpreter without materialize_exit_trampoline
    gen_count_side_exit(&mut asm);
    gen_incr_exit_counter(&mut asm, exit_compile_error);
    gen_incr_exit_counter(&mut asm, exit_counter_for_compile_error(compile_error));
    asm.cret(Qundef.into());

    asm.compile(cb).map(|(code_ptr, gc_offsets)| {
        assert_eq!(0, gc_offsets.len());
        code_ptr
    })
}

/// Given the number of spill slots needed for a function, return the number of bytes
/// the function needs to allocate on the stack for the stack frame.
fn aligned_stack_bytes(num_slots: usize) -> usize {
    // Both x86_64 and arm64 require the stack to be aligned to 16 bytes.
    // Since SIZEOF_VALUE is 8 bytes, we need to round up the size to the nearest even number.
    let num_slots = num_slots + (num_slots % 2);
    num_slots * SIZEOF_VALUE
}

impl Assembler {
    /// Allocate stack space on top of the stack slots reserved for JITFrame,
    /// and return a pointer to the allocated space.
    fn alloc_stack(&mut self, jit: &JITState, stack_size: usize) -> Opnd {
        let total_stack_size = self.stack_state.reserve_stack_slots(jit.jit_frame_size, stack_size);
        self.lea(Opnd::mem(64, NATIVE_BASE_PTR, -((SIZEOF_VALUE * total_stack_size) as i32)))
    }

    /// Emits a load for memory based operands and returns a vreg,
    /// otherwise returns recv.
    fn load_mem(&mut self, recv: Opnd) -> Opnd {
        match recv {
            Opnd::VReg { .. } | Opnd::Reg(_) => recv,
            _ => self.load(recv),
        }
    }

    /// Emits a load for constant based operands and returns a vreg,
    /// otherwise returns recv.
    fn load_imm(&mut self, recv: Opnd) -> Opnd {
        match recv {
            Opnd::Value { .. } | Opnd::UImm(_) | Opnd::Imm(_) => self.load(recv),
            _ => recv,
        }
    }

    /// Make a C call while marking the start and end positions for IseqCall
    fn ccall_with_iseq_call(&mut self, fptr: *const u8, opnds: Vec<Opnd>, iseq_call: &IseqCallRef) -> Opnd {
        // We need to create our own branch rc objects so that we can move the closure below
        let start_iseq_call = iseq_call.clone();
        let end_iseq_call = iseq_call.clone();

        self.ccall_with_pos_markers(
            fptr,
            opnds,
            move |code_ptr, _| {
                start_iseq_call.start_addr.set(Some(code_ptr));
            },
            move |code_ptr, _| {
                end_iseq_call.end_addr.set(Some(code_ptr));
            },
        )
    }
}

/// Store info about a JIT entry point
pub struct JITEntry {
    /// Index that corresponds to an entry in [crate::cruby::IseqAccess::opt_table_slice]
    jit_entry_idx: usize,
    /// Position where the entry point starts
    start_addr: Cell<Option<CodePtr>>,
}

impl JITEntry {
    /// Allocate a new JITEntry
    fn new(jit_entry_idx: usize) -> Rc<RefCell<Self>> {
        let jit_entry = JITEntry {
            jit_entry_idx,
            start_addr: Cell::new(None),
        };
        Rc::new(RefCell::new(jit_entry))
    }
}

/// Store info about a JIT-to-JIT call
#[derive(Debug)]
pub struct IseqCall {
    /// Callee ISEQ that start_addr jumps to
    pub iseq: Cell<IseqPtr>,

    /// Index that corresponds to an entry in [crate::cruby::IseqAccess::opt_table_slice]
    jit_entry_idx: u16,

    /// Argument count passing to the HIR function
    argc: u16,

    /// Position where the call instruction starts
    start_addr: Cell<Option<CodePtr>>,

    /// Position where the call instruction ends (exclusive)
    end_addr: Cell<Option<CodePtr>>,

    /// Address of the function stub generated for this call, if already compiled.
    // TODO(alan): Remove after removal of without_locals(), as this caching means `IseqCall` is never freed.
    stub_addr: Cell<Option<CodePtr>>,
}

pub type IseqCallRef = Rc<IseqCall>;

impl IseqCall {
    /// Allocate a new IseqCall
    fn new(iseq: IseqPtr, jit_entry_idx: u16, argc: u16) -> IseqCallRef {
        let iseq_call = IseqCall {
            iseq: Cell::new(iseq),
            start_addr: Cell::new(None),
            end_addr: Cell::new(None),
            stub_addr: Cell::new(None),
            jit_entry_idx,
            argc,
        };
        Rc::new(iseq_call)
    }

    /// Regenerate a IseqCall with a given callback
    fn regenerate(&self, cb: &mut CodeBlock, callback: impl Fn(&mut Assembler)) {
        cb.with_write_ptr(self.start_addr.get().expect("expected a start address"), |cb| {
            let mut asm = Assembler::new();
            asm.new_block_without_id("regenerate");
            callback(&mut asm);
            asm.compile(cb).unwrap();
            assert_eq!(self.end_addr.get().unwrap(), cb.get_write_ptr());
        });
    }
}


#[cfg(test)]
#[path = "codegen_tests.rs"]
mod tests;
