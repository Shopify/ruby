//! High-level intermediary representation (IR) in static single-assignment (SSA) form.

// We use the YARV bytecode constants which have a CRuby-style name
#![allow(non_upper_case_globals)]

#![allow(clippy::if_same_then_else)]
#![allow(clippy::match_like_matches_macro)]
use crate::fxhash::{HashMap, HashSet};
use crate::{
    cast::IntoUsize, cruby::*, invariants::{self, iseq_seen_ep_escape}, json::Json, options::{DumpHIR, InlineDepth, debug, get_option}, payload::get_or_create_iseq_payload, profile::reset_profiles_remaining, state::{self, ZJITState},
};
use std::{
    cell::RefCell, collections::VecDeque, ffi::{c_void, c_uint, c_int, CStr}, fmt::Display, ptr, slice::Iter,
    sync::atomic::Ordering,
};
use crate::hir_type::{Type, types};
use crate::hir_effect::{Effect, abstract_heaps, effects};
use crate::bitset::BitSet;
use crate::profile::{ProfiledType, SplatLength, TypeDistributionSummary};
use crate::stats::{Counter, incr_counter};
use SendFallbackReason::*;

pub(crate) mod tests;
mod opt_tests;

#[allow(unused_macros)]
macro_rules! hir_comment {
    ($func:expr, $block:expr, $($arg:tt)*) => {
        // If a diagnostic dump is requested, enrich it with HIR comments. Otherwise, avoid
        // allocating comment strings or adding comment instructions that nobody can observe.
        let enable_comment = $crate::options::get_option_ref!(dump_hir_init).is_some() ||
            $crate::options::get_option_ref!(dump_hir_opt).is_some() ||
            $crate::options::get_option_ref!(dump_hir_graphviz).is_some() ||
            $crate::options::get_option!(dump_hir_iongraph) ||
            $crate::options::get_option_ref!(dump_lir).is_some() ||
            $crate::options::get_option_ref!(dump_disasm).is_some();
        if enable_comment {
            $func.push_comment($block, format!($($arg)*));
        }
    };
}

#[allow(unused_imports)]
pub(crate) use hir_comment;
use crate::options::INLINE_BUDGET_UNLIMITED;

/// An index of an [`Insn`] in a [`Function`]. This is a popular
/// type since this effectively acts as a pointer to an [`Insn`].
/// See also: [`Function::find`].
#[derive(Copy, Clone, Ord, PartialOrd, Eq, PartialEq, Hash, Debug)]
pub struct InsnId(pub u32);

impl From<InsnId> for usize {
    fn from(val: InsnId) -> Self {
        val.0.to_usize()
    }
}

impl From<usize> for InsnId {
    fn from(val: usize) -> Self {
        InsnId(val.try_into().expect("InsnId should fit in u32"))
    }
}

impl<T> std::ops::Index<InsnId> for [T] {
    type Output = T;
    #[inline]
    fn index(&self, i: InsnId) -> &T { &self[usize::from(i)] }
}

impl<T> std::ops::IndexMut<InsnId> for [T] {
    #[inline]
    fn index_mut(&mut self, i: InsnId) -> &mut T { &mut self[usize::from(i)] }
}

impl<T> std::ops::Index<InsnId> for Vec<T> {
    type Output = T;
    #[inline]
    fn index(&self, i: InsnId) -> &T { &self[usize::from(i)] }
}

impl<T> std::ops::IndexMut<InsnId> for Vec<T> {
    #[inline]
    fn index_mut(&mut self, i: InsnId) -> &mut T { &mut self[usize::from(i)] }
}

impl std::fmt::Display for InsnId {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        write!(f, "v{}", self.0)
    }
}

/// The index of a [`Block`], which effectively acts like a pointer.
#[derive(Copy, Clone, Eq, PartialEq, Hash, Debug, PartialOrd, Ord)]
pub struct BlockId(pub u32);

impl From<BlockId> for usize {
    fn from(val: BlockId) -> Self {
        val.0.to_usize()
    }
}

impl From<usize> for BlockId {
    fn from(val: usize) -> Self {
        BlockId(val.try_into().expect("BlockId should fit in u32"))
    }
}

impl<T> std::ops::Index<BlockId> for [T] {
    type Output = T;
    #[inline]
    fn index(&self, i: BlockId) -> &T { &self[usize::from(i)] }
}

impl<T> std::ops::IndexMut<BlockId> for [T] {
    #[inline]
    fn index_mut(&mut self, i: BlockId) -> &mut T { &mut self[usize::from(i)] }
}

impl<T> std::ops::Index<BlockId> for Vec<T> {
    type Output = T;
    #[inline]
    fn index(&self, i: BlockId) -> &T { &self[usize::from(i)] }
}

impl<T> std::ops::IndexMut<BlockId> for Vec<T> {
    #[inline]
    fn index_mut(&mut self, i: BlockId) -> &mut T { &mut self[usize::from(i)] }
}

impl std::fmt::Display for BlockId {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        write!(f, "bb{}", self.0)
    }
}

type InsnSet = BitSet<InsnId>;
type BlockSet = BitSet<BlockId>;
/// A bit for each local in a frame, matched by local table index.
pub type LocalSet = BitSet<usize>;

fn write_vec<T: std::fmt::Display>(f: &mut std::fmt::Formatter, objs: &Vec<T>) -> std::fmt::Result {
    write!(f, "[")?;
    let mut prefix = "";
    for obj in objs {
        write!(f, "{prefix}{obj}")?;
        prefix = ", ";
    }
    write!(f, "]")
}

impl std::fmt::Display for VALUE {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        self.print(&PtrPrintMap::identity()).fmt(f)
    }
}

impl VALUE {
    pub fn print(self, ptr_map: &PtrPrintMap) -> VALUEPrinter<'_> {
        VALUEPrinter { inner: self, ptr_map }
    }
}

/// Print adaptor for [`VALUE`]. See [`PtrPrintMap`].
pub struct VALUEPrinter<'a> {
    inner: VALUE,
    ptr_map: &'a PtrPrintMap,
}

impl<'a> std::fmt::Display for VALUEPrinter<'a> {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        match self.inner {
            val if val.fixnum_p() => write!(f, "{}", val.as_fixnum()),
            Qnil => write!(f, "nil"),
            Qtrue => write!(f, "true"),
            Qfalse => write!(f, "false"),
            val => write!(f, "VALUE({:p})", self.ptr_map.map_ptr(val.as_ptr::<VALUE>())),
        }
    }
}

#[derive(Debug, PartialEq, Clone)]
pub struct BranchEdge {
    pub target: BlockId,
    pub args: Vec<InsnId>,
}

impl std::fmt::Display for BranchEdge {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        write!(f, "{}(", self.target)?;
        let mut prefix = "";
        for arg in &self.args {
            write!(f, "{prefix}{arg}")?;
            prefix = ", ";
        }
        write!(f, ")")
    }
}

/// Invalidation reasons
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Invariant {
    /// Basic operation is redefined
    BOPRedefined {
        /// {klass}_REDEFINED_OP_FLAG
        klass: RedefinitionFlag,
        /// BOP_{bop}
        bop: ruby_basic_operators,
    },
    MethodRedefined {
        /// The class object whose method we want to assume unchanged
        klass: VALUE,
        /// The method ID of the method we want to assume unchanged
        method: ID,
        /// The callable method entry that we want to track
        cme: *const rb_callable_method_entry_t,
    },
    /// A constant path whose segments must have not been written to for the
    /// following code to be valid.
    StableConstantNames {
        const_path: rb_const_path_t,
        /// The lexical scope (`rb_cref_t`) of the path, if known. A constant defined in a class
        /// that this scope doesn't search can't change what the first segment resolves to.
        /// `const_path` is interned, so this also keeps optimize_patch_points() from
        /// merging the same path in different lexical scopes, e.g. `Base` in an inlined method.
        cref: Option<ptr::NonNull<rb_cref_t>>,
    },
    /// TracePoint is not enabled. If TracePoint is enabled, this is invalidated.
    NoTracePoint,
    /// No NEWOBJ internal event hook is active. The inline allocation fast path
    /// bypasses rb_newobj, so it can't fire NEWOBJ; this is invalidated when such
    /// a hook is enabled.
    NoNewObjHook,
    /// cfp->ep is not escaped to the heap on the ISEQ
    NoEPEscape(IseqPtr),
    /// There is one ractor running. If a non-root ractor gets spawned, this is invalidated.
    SingleRactorMode,
    /// Objects of this class have no singleton class.
    /// When a singleton class is created for an object of this class, this is invalidated.
    NoSingletonClass {
        klass: VALUE,
    },
    /// Only the root box is active, so we can safely read from the prime classext.
    /// Invalidated if a non-root box duplicates any classext.
    RootBoxOnly,
}

impl Invariant {
    pub fn print(self, ptr_map: &PtrPrintMap) -> InvariantPrinter<'_> {
        InvariantPrinter { inner: self, ptr_map }
    }
}

impl Display for Invariant {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.print(&PtrPrintMap::identity()).fmt(f)
    }
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum SpecialObjectType {
    VMCore = 1,
    CBase = 2,
    ConstBase = 3,
    Unset = 4,
}

impl From<u32> for SpecialObjectType {
    fn from(value: u32) -> Self {
        match value {
            VM_SPECIAL_OBJECT_VMCORE => SpecialObjectType::VMCore,
            VM_SPECIAL_OBJECT_CBASE => SpecialObjectType::CBase,
            VM_SPECIAL_OBJECT_CONST_BASE => SpecialObjectType::ConstBase,
            VM_SPECIAL_OBJECT_UNSET => SpecialObjectType::Unset,
            _ => panic!("Invalid special object type: {value}"),
        }
    }
}

impl From<SpecialObjectType> for u64 {
    fn from(special_type: SpecialObjectType) -> Self {
        special_type as u64
    }
}

impl std::fmt::Display for SpecialObjectType {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        match self {
            SpecialObjectType::VMCore => write!(f, "VMCore"),
            SpecialObjectType::CBase => write!(f, "CBase"),
            SpecialObjectType::ConstBase => write!(f, "ConstBase"),
            SpecialObjectType::Unset => write!(f, "Unset"),
        }
    }
}

/// Print adaptor for [`Invariant`]. See [`PtrPrintMap`].
pub struct InvariantPrinter<'a> {
    inner: Invariant,
    ptr_map: &'a PtrPrintMap,
}

impl<'a> std::fmt::Display for InvariantPrinter<'a> {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        match self.inner {
            Invariant::BOPRedefined { klass, bop } => {
                write!(f, "BOPRedefined(")?;
                match klass {
                    INTEGER_REDEFINED_OP_FLAG => write!(f, "INTEGER_REDEFINED_OP_FLAG")?,
                    FLOAT_REDEFINED_OP_FLAG => write!(f, "FLOAT_REDEFINED_OP_FLAG")?,
                    STRING_REDEFINED_OP_FLAG => write!(f, "STRING_REDEFINED_OP_FLAG")?,
                    ARRAY_REDEFINED_OP_FLAG => write!(f, "ARRAY_REDEFINED_OP_FLAG")?,
                    HASH_REDEFINED_OP_FLAG => write!(f, "HASH_REDEFINED_OP_FLAG")?,
                    _ => write!(f, "{klass}")?,
                }
                write!(f, ", ")?;
                match bop {
                    BOP_PLUS     => write!(f, "BOP_PLUS")?,
                    BOP_MINUS    => write!(f, "BOP_MINUS")?,
                    BOP_MULT     => write!(f, "BOP_MULT")?,
                    BOP_DIV      => write!(f, "BOP_DIV")?,
                    BOP_MOD      => write!(f, "BOP_MOD")?,
                    BOP_EQ       => write!(f, "BOP_EQ")?,
                    BOP_EQQ      => write!(f, "BOP_EQQ")?,
                    BOP_LT       => write!(f, "BOP_LT")?,
                    BOP_LE       => write!(f, "BOP_LE")?,
                    BOP_LTLT     => write!(f, "BOP_LTLT")?,
                    BOP_AREF     => write!(f, "BOP_AREF")?,
                    BOP_ASET     => write!(f, "BOP_ASET")?,
                    BOP_LENGTH   => write!(f, "BOP_LENGTH")?,
                    BOP_SIZE     => write!(f, "BOP_SIZE")?,
                    BOP_EMPTY_P  => write!(f, "BOP_EMPTY_P")?,
                    BOP_NIL_P    => write!(f, "BOP_NIL_P")?,
                    BOP_SUCC     => write!(f, "BOP_SUCC")?,
                    BOP_GT       => write!(f, "BOP_GT")?,
                    BOP_GE       => write!(f, "BOP_GE")?,
                    BOP_NOT      => write!(f, "BOP_NOT")?,
                    BOP_NEQ      => write!(f, "BOP_NEQ")?,
                    BOP_MATCH    => write!(f, "BOP_MATCH")?,
                    BOP_FREEZE   => write!(f, "BOP_FREEZE")?,
                    BOP_UMINUS   => write!(f, "BOP_UMINUS")?,
                    BOP_MAX      => write!(f, "BOP_MAX")?,
                    BOP_MIN      => write!(f, "BOP_MIN")?,
                    BOP_HASH     => write!(f, "BOP_HASH")?,
                    BOP_CALL     => write!(f, "BOP_CALL")?,
                    BOP_AND      => write!(f, "BOP_AND")?,
                    BOP_OR       => write!(f, "BOP_OR")?,
                    BOP_CMP      => write!(f, "BOP_CMP")?,
                    BOP_DEFAULT  => write!(f, "BOP_DEFAULT")?,
                    BOP_PACK     => write!(f, "BOP_PACK")?,
                    BOP_INCLUDE_P => write!(f, "BOP_INCLUDE_P")?,
                    _ => write!(f, "{bop}")?,
                }
                write!(f, ")")
            }
            Invariant::MethodRedefined { klass, method, cme } => {
                let class_name = get_class_name(klass);
                write!(f, "MethodRedefined({class_name}@{:p}, {}@{:p}, cme:{:p})",
                    self.ptr_map.map_ptr(klass.as_ptr::<VALUE>()),
                    method.contents_lossy(),
                    self.ptr_map.map_id(method.0),
                    self.ptr_map.map_ptr(cme)
                )
            }
            Invariant::StableConstantNames { const_path, .. } => {
                let word = ptr::without_provenance::<u64>(const_path);
                write!(f, "StableConstantNames({:p}, ", self.ptr_map.map_ptr(word))?;
                let mut sep = if const_path_absolute_p(const_path) { "::" } else { "" };
                for id in const_path_ids(const_path) {
                    write!(f, "{sep}{}", id.contents_lossy())?;
                    sep = "::";
                }
                write!(f, ")")
            }
            Invariant::NoTracePoint => write!(f, "NoTracePoint"),
            Invariant::NoNewObjHook => write!(f, "NoNewObjHook"),
            Invariant::NoEPEscape(iseq) => write!(f, "NoEPEscape({})", &iseq_name(iseq)),
            Invariant::SingleRactorMode => write!(f, "SingleRactorMode"),
            Invariant::NoSingletonClass { klass } => {
                let class_name = get_class_name(klass);
                write!(f, "NoSingletonClass({}@{:p})",
                    class_name,
                    self.ptr_map.map_ptr(klass.as_ptr::<VALUE>()))
            }
            Invariant::RootBoxOnly => write!(f, "RootBoxOnly"),
        }
    }
}

#[derive(Debug, Clone, PartialEq, Copy)]
pub enum Const {
    Value(VALUE),
    CBool(bool),
    CInt8(i8),
    CInt16(i16),
    CInt32(i32),
    CInt64(i64),
    CUInt8(u8),
    CUInt16(u16),
    CUInt32(u32),
    CAttrIndex(attr_index_t),
    CShape(ShapeId),
    CUInt64(u64),
    CPtr(*const u8),
    CDouble(f64),
}

impl std::fmt::Display for Const {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        self.print(&PtrPrintMap::identity()).fmt(f)
    }
}

impl Const {
    pub fn print<'a>(&'a self, ptr_map: &'a PtrPrintMap) -> ConstPrinter<'a> {
        ConstPrinter { inner: self, ptr_map }
    }
}

#[derive(Clone, Copy)]
pub enum RangeType {
    Inclusive = 0, // include the end value
    Exclusive = 1, // exclude the end value
}

impl std::fmt::Display for RangeType {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        write!(f, "{}", match self {
            RangeType::Inclusive => "NewRangeInclusive",
            RangeType::Exclusive => "NewRangeExclusive",
        })
    }
}

impl std::fmt::Debug for RangeType {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        write!(f, "{self}")
    }
}

impl From<u32> for RangeType {
    fn from(flag: u32) -> Self {
        match flag {
            0 => RangeType::Inclusive,
            1 => RangeType::Exclusive,
            _ => panic!("Invalid range flag: {flag}"),
        }
    }
}

/// Special regex backref symbol types
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum SpecialBackrefSymbol {
    LastMatch,     // $&
    PreMatch,      // $`
    PostMatch,     // $'
    LastGroup,     // $+
}

impl TryFrom<u8> for SpecialBackrefSymbol {
    type Error = String;

    fn try_from(value: u8) -> Result<Self, Self::Error> {
        match value as char {
            '&' => Ok(SpecialBackrefSymbol::LastMatch),
            '`' => Ok(SpecialBackrefSymbol::PreMatch),
            '\'' => Ok(SpecialBackrefSymbol::PostMatch),
            '+' => Ok(SpecialBackrefSymbol::LastGroup),
            c => Err(format!("invalid backref symbol: '{c}'")),
        }
    }
}

/// Print adaptor for [`Const`]. See [`PtrPrintMap`].
pub struct ConstPrinter<'a> {
    inner: &'a Const,
    ptr_map: &'a PtrPrintMap,
}

impl<'a> std::fmt::Display for ConstPrinter<'a> {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        match self.inner {
            Const::Value(val) => write!(f, "Value({})", val.print(self.ptr_map)),
            // Since `&` coerces to a raw pointer, be careful to get `val` and not `&val` here.
            &Const::CPtr(val) => write!(f, "CPtr({:p})", self.ptr_map.map_ptr(val)),
            &Const::CShape(shape_id) => write!(f, "CShape({:p})", self.ptr_map.map_shape(shape_id)),
            &Const::CUInt64(int) => {
                // Print in hex if signed bit is set
                if 0 != int & (1 << (u64::BITS - 1)) {
                    write!(f, "CUInt64(0x{int:x})")
                } else {
                    write!(f, "CUInt64({int})")
                }
            }
            _ => write!(f, "{:?}", self.inner),
        }
    }
}

/// For output stability in tests, we assign each pointer with a stable
/// address the first time we see it. This mapping is off by default;
/// set [`PtrPrintMap::map_ptrs`] to switch it on.
///
/// Because this is extra state external to any pointer being printed, a
/// printing adapter struct that wraps the pointer along with this map is
/// required to make use of this effectively. The [`std::fmt::Display`]
/// implementation on the adapter struct can then be reused to implement
/// `Display` on the inner type with a default [`PtrPrintMap`], which
/// does not perform any mapping.
pub struct PtrPrintMap {
    inner: RefCell<PtrPrintMapInner>,
    map_ptrs: bool,
}

struct PtrPrintMapInner {
    map: HashMap<*const c_void, *const c_void>,
    next_ptr: *const c_void,
}

impl PtrPrintMap {
    /// Return a mapper that maps the pointer to itself.
    pub fn identity() -> Self {
        Self {
            map_ptrs: false,
            inner: RefCell::new(PtrPrintMapInner {
                map: HashMap::default(), next_ptr:
                ptr::without_provenance(0x1000) // Simulate 4 KiB zero page
            })
        }
    }
}

struct Offset(i32);

impl std::fmt::LowerHex for Offset {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        let prefix = if f.alternate() { "0x" } else { "" };
        let bare_hex = format!("{:x}", self.0.abs());
        f.pad_integral(self.0 >= 0, prefix, &bare_hex)
    }
}

/// A trait tailored for [`PtrPrintMap`] to disable coercion of `&*const T` into `*const *const T`.
/// This is implemented for `*const/mut T`, but rules for coercing into `impl Trait` don't consider the
/// underlying type, so we avoid the undesirable coercion. (It would be weird for the treatment of a
/// trait to change based on the set of types that implements it since Rust has a nominal type system.)
pub trait OneLevelPtr: Copy {
    /// Get the address component of the pointer.
    fn addr(self) -> usize;
    /// The layout of the pointed-to type.
    fn pointee_layout(self) -> std::alloc::Layout;
}

impl<T> OneLevelPtr for *const T {
    fn addr(self) -> usize {
        <*const T>::addr(self)
    }

    fn pointee_layout(self) -> std::alloc::Layout {
        std::alloc::Layout::new::<T>()
    }
}

impl<T> OneLevelPtr for *mut T {
    fn addr(self) -> usize {
        <*mut T>::addr(self)
    }

    fn pointee_layout(self) -> std::alloc::Layout {
        std::alloc::Layout::new::<T>()
    }
}

impl PtrPrintMap {
    /// Map a pointer for printing.
    ///
    /// The type bound on this function rejects `&*const T`, which we commonly get through matching:
    ///
    /// ```compile_fail
    /// let value = 0;
    /// let ptr: *const usize = &value;
    /// let ref_to_ptr: &*const usize = &ptr;
    ///
    /// let map = zjit::hir::PtrPrintMap::identity();
    /// // error[E0277]: the trait bound `&*const usize: OneLevelPtr` is not satisfied
    /// map.map_ptr(ref_to_ptr);
    /// ```
    pub fn map_ptr(&self, ptr: impl OneLevelPtr) -> *const c_void {
        let raw = ptr::without_provenance(ptr.addr());
        if !self.map_ptrs {
            return raw
        }

        use std::collections::hash_map::Entry::*;
        let inner = &mut *self.inner.borrow_mut();
        match inner.map.entry(raw) {
            Occupied(entry) => *entry.get(),
            Vacant(entry) => {
                // Pick a fake address that is suitably aligned for the pointee and
                // remember it in the map
                let layout = ptr.pointee_layout();
                let mapped = inner.next_ptr.wrapping_add(inner.next_ptr.align_offset(layout.align()));
                entry.insert(mapped);

                // Bump for the next pointer
                inner.next_ptr = mapped.wrapping_add(layout.size());
                mapped
            }
        }
    }

    /// Map a Ruby ID (index into intern table) for printing
    fn map_id(&self, id: u64) -> *const c_void {
        self.map_ptr(id as *const c_void)
    }

    /// Map an index into a Ruby object (e.g. for an ivar) for printing
    fn map_index(&self, id: u64) -> *const c_void {
        self.map_ptr(id as *const c_void)
    }

    fn map_offset(&self, id: i32) -> Offset {
        Offset(self.map_ptr(id as *const c_void) as i32)
    }

    /// Map shape ID into a pointer for printing
    pub fn map_shape(&self, id: ShapeId) -> *const c_void {
        self.map_ptr(id.0 as *const c_void)
    }
}

#[derive(Debug, Clone, Copy)]
pub enum SideExitReason {
    UnhandledNewarraySend(vm_opt_newarray_send_type),
    UnhandledDuparraySend(u64),
    UnknownSpecialVariable(u64),
    UnhandledHIRThrow,
    UnhandledHIRInvokeBuiltin,
    UnhandledHIRUnknown(InsnId),
    UnhandledYARVInsn(u32),
    UnhandledCallType(CallType),
    UnhandledBlockArg,
    BlockArgNotNil,
    BlockArgRefinements,
    /// A `**kw` profiled as nil was not nil
    KwSplatNotNil,
    /// `bar(...)` was specialized for a different callinfo of the call that entered `def foo(...)`
    GuardForwardedCallInfo,
    TooManyKeywordParameters,
    FixnumAddOverflow,
    FixnumSubOverflow,
    FixnumMultOverflow,
    FixnumLShiftOverflow,
    GuardType(Type),
    GuardShape(ShapeId),
    ExpandArray,
    GuardNotFrozen,
    GuardNotShared,
    GuardLess,
    GuardGreaterEq,
    GuardIOBufferReadable,
    GuardSuperMethodEntry,
    ProtectedCheckFailed,
    PatchPoint(Invariant),
    CalleeSideExit,
    Interrupt,
    InvokeBlockHandlerNotIseq,
    InvokeBlockIseqChanged,
    BlockParamWbRequired,
    StackOverflow,
    FixnumModByZero,
    FixnumDivByZero,
    FloatSqrtNegative,
    BoxFixnumOverflow,
    CallerSplatLengthMismatch,
    CallerSplatRuby2Keywords,
    DirectiveInduced,
    SendWhileTracing,
    NoProfileSend,
    NoProfileGetIvar,
    NoProfileSetIvar,
    InvokeBlockNotIfunc,
    OnceNotDone,
    TierUp,
}

/// Marks a side exit as triggering profiling and recompilation.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Recompile;

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum MethodType {
    Iseq,
    Cfunc,
    Attrset,
    Ivar,
    Bmethod,
    Zsuper,
    Alias,
    Undefined,
    NotImplemented,
    Optimized,
    Missing,
    Refined,
    Null,
}

impl From<u32> for MethodType {
    fn from(value: u32) -> Self {
        match value {
            VM_METHOD_TYPE_ISEQ => MethodType::Iseq,
            VM_METHOD_TYPE_CFUNC => MethodType::Cfunc,
            VM_METHOD_TYPE_ATTRSET => MethodType::Attrset,
            VM_METHOD_TYPE_IVAR => MethodType::Ivar,
            VM_METHOD_TYPE_BMETHOD => MethodType::Bmethod,
            VM_METHOD_TYPE_ZSUPER => MethodType::Zsuper,
            VM_METHOD_TYPE_ALIAS => MethodType::Alias,
            VM_METHOD_TYPE_UNDEF => MethodType::Undefined,
            VM_METHOD_TYPE_NOTIMPLEMENTED => MethodType::NotImplemented,
            VM_METHOD_TYPE_OPTIMIZED => MethodType::Optimized,
            VM_METHOD_TYPE_MISSING => MethodType::Missing,
            VM_METHOD_TYPE_REFINED => MethodType::Refined,
            _ => unreachable!("unknown send_without_block def_type: {}", value),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum OptimizedMethodType {
    Send,
    Call,
    BlockCall,
    StructAref,
    StructAset,
}

impl From<u32> for OptimizedMethodType {
    fn from(value: u32) -> Self {
        match value {
            OPTIMIZED_METHOD_TYPE_SEND => OptimizedMethodType::Send,
            OPTIMIZED_METHOD_TYPE_CALL => OptimizedMethodType::Call,
            OPTIMIZED_METHOD_TYPE_BLOCK_CALL => OptimizedMethodType::BlockCall,
            OPTIMIZED_METHOD_TYPE_STRUCT_AREF => OptimizedMethodType::StructAref,
            OPTIMIZED_METHOD_TYPE_STRUCT_ASET => OptimizedMethodType::StructAset,
            _ => unreachable!("unknown send_without_block optimized method type: {}", value),
        }
    }
}

impl std::fmt::Display for SideExitReason {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        match self {
            SideExitReason::UnhandledYARVInsn(opcode) => write!(f, "UnhandledYARVInsn({})", insn_name(*opcode as usize)),
            SideExitReason::UnhandledNewarraySend(VM_OPT_NEWARRAY_SEND_MAX) => write!(f, "UnhandledNewarraySend(MAX)"),
            SideExitReason::UnhandledNewarraySend(VM_OPT_NEWARRAY_SEND_MIN) => write!(f, "UnhandledNewarraySend(MIN)"),
            SideExitReason::UnhandledNewarraySend(VM_OPT_NEWARRAY_SEND_HASH) => write!(f, "UnhandledNewarraySend(HASH)"),
            SideExitReason::UnhandledNewarraySend(VM_OPT_NEWARRAY_SEND_PACK) => write!(f, "UnhandledNewarraySend(PACK)"),
            SideExitReason::UnhandledNewarraySend(VM_OPT_NEWARRAY_SEND_PACK_BUFFER) => write!(f, "UnhandledNewarraySend(PACK_BUFFER)"),
            SideExitReason::UnhandledNewarraySend(VM_OPT_NEWARRAY_SEND_INCLUDE_P) => write!(f, "UnhandledNewarraySend(INCLUDE_P)"),
            SideExitReason::UnhandledDuparraySend(method_id) => write!(f, "UnhandledDuparraySend({method_id})"),
            SideExitReason::GuardType(guard_type) => write!(f, "GuardType({guard_type})"),
            SideExitReason::GuardNotShared => write!(f, "GuardNotShared"),
            SideExitReason::PatchPoint(invariant) => write!(f, "PatchPoint({invariant})"),
            _ => write!(f, "{self:?}"),
        }
    }
}

/// Result of resolving the receiver type for method dispatch optimization.
/// Represents whether we know the receiver's class statically at compile-time,
/// have profiled type information, or know nothing about it.
pub enum ReceiverTypeResolution {
    /// No profile information available for the receiver
    NoProfile,
    /// The receiver has a monomorphic profile (single type observed, guard needed)
    Monomorphic { profiled_type: ProfiledType },
    /// The receiver is polymorphic (multiple types, none dominant)
    Polymorphic,
    /// The receiver has a skewed polymorphic profile (dominant type with some other types, guard needed)
    SkewedPolymorphic { profiled_type: ProfiledType },
    /// More than N types seen with no clear winner
    Megamorphic,
    /// Megamorphic, but with a significant skew towards one type
    SkewedMegamorphic { profiled_type: ProfiledType },
    /// The receiver's class is statically known at JIT compile-time (no guard needed)
    StaticallyKnown { class: VALUE },
}

/// Reason why a send-ish instruction cannot be optimized from a fallback instruction
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum SendFallbackReason {
    SendCfuncNotVariadic,
    SendNotOptimizedMethodTypeOptimized(OptimizedMethodType),
    SendOperandsNotFixnum,
    SendPolymorphicFallback,
    /// The fallback of a send whose profiled receiver classes all call one method, when the
    /// receiver's class doesn't have that method cached
    SendMethodEntryMiss,
    /// The fallback of `send(name, ...)` dispatched on the profiled names when the name is none of them
    SendNameMiss,
    SendDirectKeywordMismatch,
    SendDirectKeywordCountMismatch,
    SendDirectMissingKeyword,
    SendDirectTooManyKeywords,
    SendPolymorphic,
    SendMegamorphic,
    SendNoProfiles,
    SendCfuncVariadic,
    SendCfuncArrayVariadic,
    SendNotOptimizedMethodType(MethodType),
    SendNotOptimizedNeedPermission,
    /// The block argument is not nil, so we can't optimize to SendWithoutBlockDirect
    SendBlockArgNotNil,
    ObjToStringNotString,
    /// An operand doesn't fit in the integer type that encodes it,
    /// e.g. an argument count that overflows IseqCall's u16.
    OperandTooLarge,
    /// The Proc object for a BMETHOD is not defined by an ISEQ. (See `enum rb_block_type`.)
    BmethodNonIseqProc,
    /// Caller supplies too few or too many arguments than what the callee's parameters expects.
    ArgcParamMismatch,
    /// The call has at least one feature on the caller or callee side that the optimizer does not
    /// support.
    ComplexArgPass,
    /// Caller has keyword arguments but callee doesn't expect them; need to convert to hash.
    UnexpectedKeywordArgs,
    /// A singleton class has been seen for the receiver class, so we skip the optimization
    /// to avoid an invalidation loop.
    SingletonClassSeen,
    /// The super call is passed a block that the optimizer does not support.
    SuperCallWithBlock,
    /// When the `super` is in a block, finding the running CME for guarding requires a loop. Not
    /// supported for now.
    SuperFromBlock,
    /// The profiled super class cannot be found.
    SuperClassNotFound,
    /// The `super` call is in a refined method, whose superclass depends on the caller's refinements.
    SuperFromRefinement,
    /// The `super` call uses a complex argument pattern that the optimizer does not support.
    SuperComplexArgsPass,
    /// The cached target of a `super` call could not be found.
    SuperTargetNotFound,
    /// Attempted to specialize a `super` call that doesn't have profile data.
    SuperNoProfiles,
    /// Cannot optimize the `super` call due to the target method.
    SuperNotOptimizedMethodType(MethodType),
    /// The `super` call is polymorpic.
    SuperPolymorphic,
    /// The `invokeblock` instruction is not yet optimized in `type_specialize`.
    InvokeBlockNotSpecialized,
    /// The runtime block handler at a polymorphic `invokeblock` site did not match any
    /// profiled ISEQ candidate, so the site dispatched through the generic fallback.
    InvokeBlockPolymorphicMiss,
    /// The `sendforward` instruction (argument forwarding `...`) is not yet optimized in
    /// `type_specialize`.
    SendForwardNotSpecialized,
    /// The forwarding shape of `bar(...)`, or the frame it reads the forwarded arguments from, is
    /// not supported.
    SendForwardComplexArgs,
    /// `bar(...)` forwards more than one callinfo, or none has been profiled.
    SendForwardPolymorphicCallInfo,
    /// The `invokesuperforward` instruction (super with forwarding `...`) is not yet optimized in
    /// `type_specialize`.
    InvokeSuperForwardNotSpecialized,
    /// The single-ractor-mode assumption could not be made.
    SingleRactorModeRequired,
    /// Initial fallback reason for every instruction, which should be mutated to
    /// a more actionable reason when an attempt to specialize the instruction fails.
    Uncategorized(VmInsnType),
}

impl Display for SendFallbackReason {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        match self {
            SendCfuncNotVariadic => write!(f, "Send: C function is not variadic"),
            SendNotOptimizedMethodTypeOptimized(opt_type) => write!(f, "Send: unsupported optimized method type {:?}", opt_type),
            SendNotOptimizedNeedPermission => write!(f, "Send: method private or protected and no FCALL"),
            SendOperandsNotFixnum => write!(f, "Send: operands are not fixnums"),
            SendPolymorphicFallback => write!(f, "Send: polymorphic fallback"),
            SendMethodEntryMiss => write!(f, "Send: receiver class doesn't call the profiled method"),
            SendNameMiss => write!(f, "Send: send name is not a profiled method name"),
            SendDirectKeywordMismatch => write!(f, "SendDirect: keyword mismatch"),
            SendDirectKeywordCountMismatch => write!(f, "SendDirect: keyword count mismatch"),
            SendDirectMissingKeyword => write!(f, "SendDirect: missing keyword"),
            SendDirectTooManyKeywords => write!(f, "SendDirect: too many keywords for fixnum bitmask"),
            SendPolymorphic => write!(f, "Send: polymorphic call site"),
            SendMegamorphic => write!(f, "Send: megamorphic call site"),
            SendNoProfiles => write!(f, "Send: no profile data available"),
            SendCfuncVariadic => write!(f, "Send: C function is variadic"),
            SendCfuncArrayVariadic => write!(f, "Send: C function expects array variadic"),
            SendNotOptimizedMethodType(method_type) => write!(f, "Send: unsupported method type {:?}", method_type),
            SendBlockArgNotNil => write!(f, "Send: block argument is not nil"),
            ObjToStringNotString => write!(f, "ObjToString: result is not a string"),
            OperandTooLarge => write!(f, "Operand doesn't fit in its encoding"),
            BmethodNonIseqProc => write!(f, "Bmethod: Proc object is not defined by an ISEQ"),
            ArgcParamMismatch => write!(f, "Argument count does not match parameter count"),
            ComplexArgPass => write!(f, "Complex argument passing"),
            UnexpectedKeywordArgs => write!(f, "Unexpected Keyword Args"),
            SingletonClassSeen => write!(f, "Singleton class previously created for receiver class"),
            SuperFromBlock => write!(f, "super: call from within a block"),
            SuperCallWithBlock => write!(f, "super: call made with a block"),
            SuperClassNotFound => write!(f, "super: profiled class cannot be found"),
            SuperFromRefinement => write!(f, "super: call from a refined method"),
            SuperComplexArgsPass => write!(f, "super: complex argument passing to `super` call"),
            SuperNoProfiles => write!(f, "super: no profile data available"),
            SuperNotOptimizedMethodType(method_type) => write!(f, "super: unsupported target method type {:?}", method_type),
            SuperPolymorphic => write!(f, "super: polymorphic call site"),
            SuperTargetNotFound => write!(f, "super: profiled target method cannot be found"),
            InvokeBlockNotSpecialized => write!(f, "InvokeBlock: not yet specialized"),
            InvokeBlockPolymorphicMiss => write!(f, "InvokeBlock: polymorphic dispatch miss"),
            SendForwardNotSpecialized => write!(f, "SendForward: not yet specialized"),
            SendForwardComplexArgs => write!(f, "SendForward: complex argument forwarding"),
            SendForwardPolymorphicCallInfo => write!(f, "SendForward: polymorphic forwarded callinfo"),
            InvokeSuperForwardNotSpecialized => write!(f, "InvokeSuperForward: not yet specialized"),
            SingleRactorModeRequired => write!(f, "Single-ractor mode required"),
            Uncategorized(insn) => write!(f, "Uncategorized({})", insn_name(insn.to_usize())),
        }
    }
}

/// How a block is passed to a send-like instruction.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum BlockHandler {
    /// Literal block ISEQ (e.g. `foo { ... }`)
    BlockIseq(IseqPtr),
    /// Block arg passed via &proc (e.g. `foo(&block)`)
    BlockArg,
    /// Block arg proven to be a Proc by a guard. The InsnId refers to the
    /// guarded Proc value, which becomes the callee frame's block handler
    /// (a Proc VALUE is itself a valid block handler).
    BlockArgProc(InsnId),
    /// Static Symbol block arg (e.g. `foo(&:bar)`), passed directly as the block handler.
    BlockArgSymbol(InsnId),
    /// The block handler of the current method frame, passed through as the callee frame's
    /// specval like `super` does implicitly, or like `foo(&block)` does when `block` is the
    /// block param proxy. The InsnId is a raw (CInt64) block handler, which may be
    /// VM_BLOCK_HANDLER_NONE.
    FrameBlock(InsnId),
}

/// Identifier used by LoadField/StoreField/LoadArg for HIR dumps. Variants
/// without an associated value name internal VM fields that we used to intern
/// as CRuby IDs just to print them; the `Id` variant carries a real CRuby ID
/// (e.g. local variable, ivar, struct field name).
#[allow(non_camel_case_types)]
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum FieldName {
    VM_ENV_DATA_INDEX_ME_CREF,
    VM_ENV_DATA_INDEX_SPECVAL,
    VM_ENV_DATA_INDEX_FLAGS,
    RBASIC_FLAGS,
    RBASIC_KLASS,
    code_iseq,
    captured_self,
    shape_id,
    as_heap,
    fields_obj,
    thread_ptr,
    errinfo,
    len,
    refinements,
    SelfParam,
    /// A slot of the operand stack, counted from its bottom
    Stack(u16),
    /// An argument that a call left below the locals of a `def foo(...)` frame
    forwarded_arg,
    Id(ID),
}

impl std::fmt::Display for FieldName {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        use FieldName::*;
        match self {
            Id(id) if id_is_empty(*id) => f.write_str("<empty>"),
            Id(id) => f.write_str(&id.contents_lossy()),
            SelfParam => f.write_str("self"),
            Stack(index) => write!(f, "stack[{index}]"),
            _ => write!(f, "{self:?}"),
        }
    }
}

impl From<ID> for FieldName {
    fn from(id: ID) -> Self {
        FieldName::Id(id)
    }
}

/// Payload of [`Insn::CCallWithFrame`]. Boxed in the enum to keep `Insn` small.
#[derive(Debug, Clone)]
pub struct CCallWithFrameData {
    pub cd: *const rb_call_data, // cd for falling back to Send
    pub cfunc: *const u8,
    pub recv: InsnId,
    pub args: Vec<InsnId>,
    pub cme: *const rb_callable_method_entry_t,
    pub name: ID,
    pub state: InsnId,
    /// Snapshot of the original send, for exits that re-execute it in the interpreter
    pub exit_state: InsnId,
    pub return_type: Type,
    pub elidable: bool,
    pub block: Option<BlockHandler>,
}

/// Payload of [`Insn::CCallWithGC`]. Boxed in the enum to keep `Insn` small.
#[derive(Debug, Clone)]
pub struct CCallWithGCData {
    pub cfunc: *const u8,
    pub recv: InsnId,
    pub args: Vec<InsnId>,
    /// For printing purposes only
    pub name: ID,
    /// For printing purposes only
    pub owner: VALUE,
    pub return_type: Type,
    pub state: InsnId,
}

/// Payload of [`Insn::SendDirect`]. Boxed in the enum to keep `Insn` small.
#[derive(Debug, Clone)]
pub struct SendDirectData {
    pub recv: InsnId,
    pub cd: *const rb_call_data,
    pub cme: *const rb_callable_method_entry_t,
    pub iseq: IseqPtr,
    pub args: Vec<InsnId>,
    pub jit_entry_idx: u16,
    pub block: Option<BlockHandler>,
    /// Frame state with the callee's normalized arguments; don't exit with it
    pub state: InsnId,
    /// Snapshot of the original send, for exits that re-execute it in the interpreter
    pub exit_state: InsnId,
}

/// A call being inlined: a `send` with its receiver, or an `invokeblock` with its captured block
#[derive(Clone, Copy)]
enum InlineCall {
    /// A [`Insn::SendDirect`]
    Send {
        /// The receiver, below the arguments on the stack
        recv: InsnId,
    },
    /// An [`Insn::InvokeBlockIseqDirect`]. `invokeblock` has no receiver on the stack, and the block's self is `captured->self`.
    InvokeBlock {
        /// The `struct rb_captured_block *`, which is a pointer to the middle of a previous `rb_control_frame_t`.
        captured: InsnId,
    },
}

/// Operands of an [`Insn::PopInlineFrame`]
#[derive(Clone, Copy, Debug)]
struct InlineFramePop {
    /// ISEQ of the frame to pop
    iseq: IseqPtr,
    /// Number of arguments that the caller passed to the frame
    argc: usize,
    /// FrameState of the caller at the call that pushed the frame. The caller's SP is restored
    /// from its stack size and `argc`.
    state: InsnId,
}

impl InlineFramePop {
    fn insn(self) -> Insn {
        Insn::PopInlineFrame { iseq: self.iseq, argc: self.argc, state: self.state }
    }
}

/// An inlined method or block frame. If a literal block passed to the method is inlined in the
/// same `inline_methods` pass, a `break` from the block can jump to the frame's return block,
/// and a non-local `return` from the block can pop the frame without a `throw`.
#[derive(Clone, Copy, Debug)]
struct InlinedFrame {
    /// The literal block passed to the method, if any
    blockiseq: Option<IseqPtr>,
    /// Block the frame's `leave` jumps to. It takes the return value as its parameter,
    /// pops the frame, and continues in the caller after the call.
    return_block: BlockId,
    /// Operands for a PopInlineFrame that pops the frame
    pop: InlineFramePop,
}

/// Where a `break` or non-local `return` from an inlined block can go instead of unwinding
/// frames with a `throw`
#[derive(Clone, Copy)]
struct InlinedBlockThrowTargets {
    /// Pops the inlined block frame
    block_pop: InlineFramePop,
    /// For `break`: the return block of the method frame that yielded to the block. It takes
    /// the break value as the return value of the method and pops the method frame.
    break_target: Option<BlockId>,
    /// For a non-local `return`: pops the method frame that yielded to the block. Then the `return`
    /// returns from this function if the block's local frame is the frame of the ISEQ that it
    /// compiles, or jumps to `local_return_block`.
    return_yielder_pop: Option<InlineFramePop>,
    /// The return block of the local frame if it's an inlined method frame
    local_return_block: Option<BlockId>,
}

/// The `optimize_load_store` state: the known values of fields, and the GetEP of each level.
type LoadStoreState = (HashMap<(InsnId, i32), InsnId>, HashMap<u32, InsnId>);

/// Payload of [`Insn::CondBranchHasType`]. Boxed in the enum to keep `Insn` small.
#[derive(Debug, Clone)]
pub struct CondBranchHasTypeData {
    pub val: InsnId,
    pub expected: Type,
    pub if_true: BranchEdge,
    pub if_false: BranchEdge,
}

/// Comparison performed by [`Insn::CondBranchFixnumCmp`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum FixnumCmpOp {
    Lt,
    Le,
    Gt,
    Ge,
    Eq,
}

impl FixnumCmpOp {
    /// Evaluate the comparison on two unboxed fixnum values.
    pub fn eval(self, left: i64, right: i64) -> bool {
        match self {
            FixnumCmpOp::Lt => left < right,
            FixnumCmpOp::Le => left <= right,
            FixnumCmpOp::Gt => left > right,
            FixnumCmpOp::Ge => left >= right,
            FixnumCmpOp::Eq => left == right,
        }
    }
}

impl std::fmt::Display for FixnumCmpOp {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{self:?}")
    }
}

/// Payload of [`Insn::CondBranchFixnumCmp`]. Boxed in the enum to keep `Insn` small.
#[derive(Debug, Clone)]
pub struct CondBranchFixnumCmpData {
    pub op: FixnumCmpOp,
    pub left: InsnId,
    pub right: InsnId,
    pub if_true: BranchEdge,
    pub if_false: BranchEdge,
}

/// Payload of [`Insn::CCallVariadic`]. Boxed in the enum to keep `Insn` small.
#[derive(Debug, Clone)]
pub struct CCallVariadicData {
    pub cfunc: *const u8,
    pub recv: InsnId,
    pub args: Vec<InsnId>,
    pub cme: *const rb_callable_method_entry_t,
    pub name: ID,
    pub state: InsnId,
    /// Snapshot of the original send, for exits that re-execute it in the interpreter
    pub exit_state: InsnId,
    pub return_type: Type,
    pub elidable: bool,
    pub block: Option<BlockHandler>,
}

/// An instruction in the SSA IR. The output of an instruction is referred to by the index of
/// the instruction ([`InsnId`]). SSA form enables this, and [`UnionFind`] ([`Function::find`])
/// helps with editing.
#[derive(Debug, Clone)]
pub enum Insn {
    /// Comment that can be inserted into HIR for diagnostics.
    Comment { message: String },

    Const { val: Const },
    /// SSA block parameter. Also used for function parameters in the function's entry block.
    Param,
    /// Load a function argument from the calling convention.
    /// Used in JIT entry blocks. idx is the calling convention index, id is for display.
    LoadArg { idx: u32, id: FieldName, val_type: Type },

    /// Synthetic terminator for the entries superblock. Targets all entry blocks
    /// so that CFG analyses see a single root. Not lowered to machine code.
    Entries { targets: Vec<BlockId> },

    StringCopy { val: InsnId, chilled: bool, state: InsnId },
    StringIntern { val: InsnId, state: InsnId },
    StringConcat { strings: Vec<InsnId>, state: InsnId },
    StringCoderange { string: InsnId, cached: InsnId },
    /// Call rb_str_getbyte with known-Fixnum index
    StringGetbyte { string: InsnId, index: InsnId },
    /// Call rb_str_byte_substr with known-Fixnum beg/len
    StringByteslice { string: InsnId, beg: InsnId, len: InsnId, state: InsnId },
    /// `string[index]` with a Fixnum `index`: a new one-character String, or nil if out of range
    StringArefFixnum { string: InsnId, index: InsnId, state: InsnId },
    /// `string[index].ord` with a Fixnum `index` and the stock String#ord, without allocating the
    /// one-character String when it's the byte at `index`
    StringArefOrd { string: InsnId, index: InsnId, state: InsnId },
    StringSetbyteFixnum { string: InsnId, index: InsnId, value: InsnId },
    StringAppend { recv: InsnId, other: InsnId, state: InsnId },
    StringAppendCodepoint { recv: InsnId, other: InsnId, state: InsnId },
    StringEqual { left: InsnId, right: InsnId },

    /// Read an unsigned integer from a pointer known to be in bounds
    LoadFixnum { ptr: InsnId, num_bytes: usize, byteswap: bool },

    /// Combine count stack values into a regexp
    ToRegexp { opt: usize, values: Vec<InsnId>, state: InsnId },

    /// Put special object (VMCORE, CBASE, etc.) based on value_type
    PutSpecialObject { value_type: SpecialObjectType, state: InsnId },

    /// Call `to_a` on `val` if the method is defined, or make a new array `[val]` otherwise.
    ToArray { val: InsnId, state: InsnId },
    /// Convert the operand of `expandarray` to an Array like `vm_expandarray`: an Array as is,
    /// the result of `to_ary` if defined, or `[val]` otherwise.
    ExpandArrayToAry { val: InsnId, state: InsnId },
    /// Call `to_a` on `val` if the method is defined, or make a new array `[val]` otherwise. If we
    /// called `to_a`, duplicate the returned array.
    ToNewArray { val: InsnId, state: InsnId },
    NewArray { elements: Vec<InsnId>, state: InsnId },
    /// NewHash contains a vec of (key, value) pairs
    NewHash { elements: Vec<InsnId>, state: InsnId },
    NewRange { low: InsnId, high: InsnId, flag: RangeType, state: InsnId },
    /// Allocate a Range whose low and high are a Fixnum or nil, which skips `<=>` in `range_init`
    NewRangeFixnum { low: InsnId, high: InsnId, flag: RangeType, state: InsnId },
    ArrayDup { val: InsnId, state: InsnId },
    ArrayHash { elements: Vec<InsnId>, state: InsnId },
    ArrayMax { elements: Vec<InsnId>, state: InsnId },
    ArrayMin { elements: Vec<InsnId>, state: InsnId },
    ArrayInclude { elements: Vec<InsnId>, target: InsnId, state: InsnId },
    ArrayPackBuffer { elements: Vec<InsnId>, fmt: InsnId, buffer: Option<InsnId>, state: InsnId },
    DupArrayInclude { ary: VALUE, target: InsnId, state: InsnId },
    /// Extend `left` with the elements from `right`. `left` and `right` must both be `Array`.
    ArrayExtend { left: InsnId, right: InsnId, state: InsnId },
    /// Push `val` onto `array`, where `array` is already `Array`.
    ArrayPush { array: InsnId, val: InsnId, state: InsnId },
    /// Return `array[index]`, where `array` is an `Array` or subclass and `index` is an unboxed
    /// integer. Assumes `index` is positive and in-bounds.
    ArrayAref { array: InsnId, index: InsnId },
    /// Return `array[index]`, where `array` is an `Array` or subclass, `index` is an unboxed
    /// integer, and `length` is an unboxed integer. Assumes `index` is either positive or the
    /// result of [`Insn::AdjustBounds`] (e.g. index -1 for an array of length 3 has already been
    /// adjusted to index 2, so any negative `index` is definitely considered out-of-bounds).
    /// `index` but may be out-of-bounds, in which case it returns `nil`.
    ArrayArefChecked { array: InsnId, index: InsnId, length: InsnId  },
    // ArrayStore lowers to a C function call (rb_ary_store) which can do lots
    // more. It can raise, it fires a write barrier, and it can allocate.
    ArrayStore { array: InsnId, index: InsnId, val: InsnId, state: InsnId },
    ArrayPop { array: InsnId, state: InsnId },
    /// Return the length of the array as a C `long` ([`types::CInt64`])
    ArrayLength { array: InsnId },
    /// Adjust potentially-negative index by the given length, returning the adjusted index. If
    /// still negative, return a negative number, which indicates the index is still out-of-bounds.
    AdjustBounds { index: InsnId, length: InsnId },

    HashAref { hash: InsnId, key: InsnId, state: InsnId },
    HashAset { hash: InsnId, key: InsnId, val: InsnId, state: InsnId },
    HashDup { val: InsnId, state: InsnId },

    /// Allocate an instance of the `val` object without calling `#initialize` on it.
    /// This can:
    /// * raise an exception if `val` is not a class
    /// * run arbitrary code if `val` is a class with a custom allocator
    ObjectAlloc { val: InsnId, state: InsnId },
    /// Allocate an instance of the `val` class without calling `#initialize` on it.
    /// This requires that `class` has the default allocator (for example via `IsMethodCfunc`).
    /// This won't raise or run arbitrary code because `class` has the default allocator.
    ObjectAllocClass { class: VALUE, state: InsnId },

    /// Check if the value is truthy and "return" a C boolean. In reality, we will likely fuse this
    /// with IfTrue/IfFalse in the backend to generate jcc.
    Test { val: InsnId },
    /// Return C `true` if `val`'s method on cd resolves to the cfunc.
    IsMethodCfunc { val: InsnId, cd: *const rb_call_data, cfunc: *const u8, state: InsnId },
    /// Return C `true` if left == right
    IsBitEqual { left: InsnId, right: InsnId },
    /// Return C `true` if left != right
    IsBitNotEqual { left: InsnId, right: InsnId },
    /// Convert a C `bool` to a Ruby `Qtrue`/`Qfalse`. Same as `RBOOL` macro.
    BoxBool { val: InsnId },
    /// Negate Ruby truthiness without dispatching #!.
    BoolNegate { val: InsnId },
    /// Convert a C `long` to a Ruby `Fixnum`. Side exit on overflow.
    BoxFixnum { val: InsnId, state: InsnId },
    UnboxFixnum { val: InsnId },
    FixnumAref { recv: InsnId, index: InsnId },
    // TODO(max): In iseq body types that are not ISEQ_TYPE_METHOD, rewrite to Constant false.
    // `lep_level` is the lexical distance from this insn's iseq up to its local_iseq, used only
    // for the DEFINED_YIELD op_type to materialize the local EP inline. Zero for other op_types.
    Defined { op_type: defined_type, obj: VALUE, pushval: VALUE, v: InsnId, lep_level: u32, state: InsnId },
    GetConstant { klass: InsnId, id: ID, allow_nil: InsnId, state: InsnId },
    GetConstantPath { ic: *const iseq_inline_constant_cache, state: InsnId },
    /// Kernel#block_given? but without pushing a frame. Similar to [`Insn::Defined`] with
    /// `DEFINED_YIELD`
    IsBlockGiven { block_handler: InsnId },
    /// Test the bit at index of val, a Fixnum.
    /// Return Qtrue if the bit is set, else Qfalse.
    FixnumBitCheck { val: InsnId, index: u8 },
    /// Return Qtrue if `val` is kind_of? `class` (a Class or Module), else Qfalse.
    /// Equivalent to `rb_obj_is_kind_of(val, class)`.
    IsA { val: InsnId, class: InsnId },
    /// Return Qtrue if the class of `val`, skipping singleton classes, is `class` (a constant Class), else Qfalse.
    /// Equivalent to `rb_obj_is_instance_of(val, class)`.
    IsInstanceOf { val: InsnId, class: InsnId },
    /// `case`/`when`/`rescue` match check for `pattern` against `target`.
    CheckMatch { target: InsnId, pattern: InsnId, flag: u32, state: InsnId },

    /// Get a global variable named `id`
    GetGlobal { id: ID, state: InsnId },
    /// Set a global variable named `id` to `val`
    SetGlobal { id: ID, val: InsnId, state: InsnId },

    //NewObject?
    /// Get an instance variable `id` from `self_val`, using the inline cache `ic` if present
    GetIvar { self_val: InsnId, id: ID, ic: *const iseq_inline_iv_cache_entry, state: InsnId },
    /// Set `self_val`'s instance variable `id` to `val`, using the inline cache `ic` if present
    SetIvar { self_val: InsnId, id: ID, val: InsnId, ic: *const iseq_inline_iv_cache_entry, state: InsnId },
    /// Check whether an instance variable exists on `self_val`
    DefinedIvar { self_val: InsnId, id: ID, pushval: VALUE, state: InsnId },

    /// Load cfp->pc
    LoadPC,
    /// Load EC
    LoadEC,
    /// Load SP
    LoadSP,
    /// Load cfp->self
    LoadSelf,
    LoadField { recv: InsnId, id: FieldName, offset: i32, return_type: Type, num_bits: u8 },
    /// Load the entry of the [`KlassCache`] at `cache` that the class `klass` hashes to. See
    /// [`KLASS_CACHE_INDEX_SHIFT1`].
    LoadKlassCacheEntry { cache: InsnId, klass: InsnId },
    /// Write `val` at an offset of `recv`.
    /// When writing a Ruby object to a Ruby object, one must use GuardNotFrozen (or equivalent) before and WriteBarrier after.
    StoreField { recv: InsnId, id: FieldName, offset: i32, val: InsnId, num_bits: u8 },
    WriteBarrier { recv: InsnId, val: InsnId },

    /// Check whether VM_FRAME_FLAG_MODIFIED_BLOCK_PARAM is set in the (already loaded) environment flags.
    /// Returns CBool (0/1).
    IsBlockParamModified { flags: InsnId },
    /// Get the block parameter as a Proc.
    GetBlockParam { level: u32, ep_offset: u32, state: InsnId },
    /// Get the block parameter, which is known to be a symbol, as a Proc.
    SymToProc { level: u32, ep_offset: u32, state: InsnId },
    /// Set a local variable in a higher scope or the heap
    SetLocal { level: u32, ep_offset: u32, val: InsnId, state: InsnId },
    GetSpecialSymbol { symbol_type: SpecialBackrefSymbol, state: InsnId },
    GetSpecialNumber { nth: u64, state: InsnId },

    /// Get a class variable `id`
    GetClassVar { id: ID, ic: *const iseq_inline_cvar_cache_entry, state: InsnId },
    /// Set a class variable `id` to `val`
    SetClassVar { id: ID, val: InsnId, ic: *const iseq_inline_cvar_cache_entry, state: InsnId },

    /// Get the EP at the given level from the current CFP.
    GetEP { level: u32 },

    /// Get the cref for an EP.
    GetCref { ep: InsnId },

    /// Own a FrameState so that instructions can look up their dominating FrameState when
    /// generating deopt side-exits and frame reconstruction metadata. Does not directly generate
    /// any code.
    Snapshot { state: Box<FrameState> },

    /// Unconditional jump
    Jump(BranchEdge),

    /// Conditional branch
    CondBranch { val: InsnId, if_true: BranchEdge, if_false: BranchEdge },

    /// Conditional branch on a type test: branch to if_true if val has type expected and to
    /// if_false otherwise.
    CondBranchHasType(Box<CondBranchHasTypeData>),

    /// Conditional branch on Ruby truthiness: branch to if_true if val is neither nil nor false
    /// and to if_false otherwise.
    CondBranchTest { val: InsnId, if_true: BranchEdge, if_false: BranchEdge },

    /// Conditional branch on a fixnum comparison: branch to if_true if `left op right` holds and
    /// to if_false otherwise. Fuses a single-use `FixnumLt`-style compare into the
    /// `CondBranchTest` that consumed it, so codegen branches on the compare's flags directly.
    CondBranchFixnumCmp(Box<CondBranchFixnumCmpData>),

    /// Call a C function without pushing a frame
    /// `name` and `owner` are for printing purposes only
    CCall { cfunc: *const u8, recv: InsnId, args: Vec<InsnId>, name: ID, owner: VALUE, return_type: Type, elidable: bool },

    /// Call a C function without pushing a frame, like CCall, for a function that may allocate
    /// (and so run the GC) but never calls a Ruby method or raises. `state` is used to save
    /// the SP for the GC.
    CCallWithGC(Box<CCallWithGCData>),

    /// Call a C function that pushes a frame
    CCallWithFrame(Box<CCallWithFrameData>),

    /// Call a variadic C function with signature: func(int argc, VALUE *argv, VALUE recv)
    /// This handles frame setup, argv creation, and frame teardown all in one
    CCallVariadic(Box<CCallVariadicData>),

    /// Un-optimized fallback implementation (dynamic dispatch) for send-ish instructions
    /// Ignoring keyword arguments etc for now
    Send {
        recv: InsnId,
        cd: *const rb_call_data,
        block: Option<BlockHandler>,
        args: Vec<InsnId>,
        /// Caller-splat length selected by `add_iseq_to_hir`.
        caller_splat_length: Option<SplatLength>,
        state: InsnId,
        reason: SendFallbackReason,
    },
    SendForward {
        recv: InsnId,
        cd: *const rb_call_data,
        blockiseq: IseqPtr,
        args: Vec<InsnId>,
        state: InsnId,
        reason: SendFallbackReason,
    },
    InvokeSuper {
        recv: InsnId,
        cd: *const rb_call_data,
        blockiseq: IseqPtr,
        args: Vec<InsnId>,
        state: InsnId,
        reason: SendFallbackReason,
    },
    InvokeSuperForward {
        recv: InsnId,
        cd: *const rb_call_data,
        blockiseq: IseqPtr,
        args: Vec<InsnId>,
        state: InsnId,
        reason: SendFallbackReason,
    },
    InvokeBlock {
        cd: *const rb_call_data,
        args: Vec<InsnId>,
        state: InsnId,
        reason: SendFallbackReason,
    },
    /// Optimized invokeblock for IFUNC block handlers.
    /// Calls rb_vm_yield_with_cfunc directly instead of going through rb_vm_invokeblock.
    InvokeBlockIfunc {
        cd: *const rb_call_data,
        block_handler: InsnId,
        args: Vec<InsnId>,
        state: InsnId,
    },
    /// Call Proc#call optimized method type.
    InvokeProc {
        recv: InsnId,
        args: Vec<InsnId>,
        state: InsnId,
    },
    /// Fast-path `yield`: the enclosing frame's block is a known ISEQ block, so push its frame
    /// inline and jump straight to its JIT entry. `iseq` is the comptime-known block iseq; the
    /// tag + iseq-identity guards live in preceding HIR instructions, and `captured` is the
    /// guarded, untagged `struct rb_captured_block *` codegen reads self/ep from. Args are the
    /// positional arguments (lead-only, exact arity).
    InvokeBlockIseqDirect {
        iseq: IseqPtr,
        /// Guarded `struct rb_captured_block *` (block handler with the ISEQ tag masked off).
        captured: InsnId,
        args: Vec<InsnId>,
        /// Number of `yield` arguments on the caller's stack. It's 1 when the block splats its
        /// sole Array argument into `args`.
        stack_argc: usize,
        state: InsnId,
    },

    /// Optimized ISEQ call
    SendDirect(Box<SendDirectData>),

    /// Push a lighter weight frame used for inlined methods and blocks.
    PushInlineFrame {
        iseq: IseqPtr,
        cme: *const rb_callable_method_entry_t,
        recv: InsnId,
        num_args: u16,
        block: Option<BlockHandler>,
        /// Frame state with the callee's normalized arguments; don't exit with it
        state: InsnId,
        /// Snapshot of the original send, for exits that re-execute it in the interpreter
        exit_state: InsnId,
        /// For an inlined block, the `ep` of `struct rb_captured_block *` becomes the
        /// new frame's parent EP. Then, `cme` is null and `recv` is `captured->self`.
        captured: Option<InsnId>,
    },

    /// Pop a lighter weight frame used for inlined methods and blocks.
    PopInlineFrame {
        iseq: IseqPtr,
        argc: usize,
        state: InsnId,
    },

    // Invoke a builtin function
    InvokeBuiltin {
        bf: *const rb_builtin_function,
        recv: InsnId,
        args: Vec<InsnId>,
        state: InsnId,
        leaf: bool,
        return_type: Type,  // BasicObject for unannotated builtins
    },

    /// Set up frame. Remember the address as the JIT entry for the insn_idx in `jit_entry_insns()[jit_entry_idx]`.
    EntryPoint { jit_entry_idx: Option<usize> },
    /// Set up a frame that the interpreter resumes at `insn_idx` with `stack_size` values on
    /// its operand stack, e.g. after an exception handler. See [`iseq_to_hir_resume`].
    ResumeEntryPoint { insn_idx: u16, stack_size: u8 },
    /// Control flow instructions
    Return { val: InsnId },
    /// Non-local control flow. See the throw YARV instruction
    /// TODO: Consider turning this into Insn::Jump when inlined.
    Throw { throw_state: u32, val: InsnId, state: InsnId },

    /// Fixnum +, -, *, /, %, ==, <, <=, >, >=, &, |, ^, <<
    FixnumAdd  { left: InsnId, right: InsnId, state: InsnId },
    FixnumSub  { left: InsnId, right: InsnId, state: InsnId },
    FixnumMult { left: InsnId, right: InsnId, state: InsnId },
    FixnumDiv  { left: InsnId, right: InsnId, state: InsnId },
    FixnumMod  { left: InsnId, right: InsnId, state: InsnId },
    FixnumEq   { left: InsnId, right: InsnId },
    FixnumLt   { left: InsnId, right: InsnId },
    FixnumLe   { left: InsnId, right: InsnId },
    FixnumGt   { left: InsnId, right: InsnId },
    FixnumGe   { left: InsnId, right: InsnId },
    FixnumAnd  { left: InsnId, right: InsnId },
    FixnumOr   { left: InsnId, right: InsnId },
    FixnumXor  { left: InsnId, right: InsnId },
    /// CInt64 addition without overflow checks.
    /// Callers must ensure the sum fits in CInt64.
    IntAdd     { left: InsnId, right: InsnId },
    IntLt      { left: InsnId, right: InsnId },
    IntAnd     { left: InsnId, right: InsnId },
    IntOr      { left: InsnId, right: InsnId },
    FixnumLShift { left: InsnId, right: InsnId, state: InsnId },
    FixnumRShift { left: InsnId, right: InsnId },

    /// Float arithmetic: delegates to rb_float_plus/minus/mul/div with GC preparation
    FloatAdd  { recv: InsnId, other: InsnId, state: InsnId },
    FloatSub  { recv: InsnId, other: InsnId, state: InsnId },
    FloatMul  { recv: InsnId, other: InsnId, state: InsnId },
    FloatDiv  { recv: InsnId, other: InsnId, state: InsnId },
    /// Float#to_i: truncate float to integer via rb_jit_flo_to_i
    FloatToInt { recv: InsnId, state: InsnId },
    /// Math.sqrt of a Flonum, side-exiting for a negative operand (Math::DomainError)
    FloatSqrt { val: InsnId, state: InsnId },
    /// Compare two Flonums (never NaN) with <, <=, >, or >=
    FloatCmp { op: FixnumCmpOp, left: InsnId, right: InsnId },
    /// Integer#to_f of a Fixnum
    FixnumToFloat { val: InsnId },

    AnyToString { val: InsnId, state: InsnId },
    /// Convert a Fixnum to a String with rb_fix_to_s(), which shares frozen strings for 0..9
    FixnumToString { val: InsnId, state: InsnId },

    /// Refine the known type information of with additional type information.
    /// Computes the intersection of the existing type and the new type.
    RefineType { val: InsnId, new_type: Type },

    /// Side-exit if val doesn't have the expected type.
    GuardType { val: InsnId, guard_type: Type, state: InsnId, recompile: Option<Recompile> },
    /// Side-exit if val is not the expected Const.
    GuardBitEquals { val: InsnId, expected: Const, reason: Box<SideExitReason>, state: InsnId, recompile: Option<Recompile> },
    /// Side-exit if val, an `ep[VM_ENV_DATA_INDEX_ME_CREF]` of a method frame, doesn't hold the
    /// expected method entry, either directly or in the svar that the frame created for `$~`/`$_`.
    GuardMethodEntry { val: InsnId, expected: Const, state: InsnId },
    /// Side-exit if (val & mask) == 0
    GuardAnyBitSet { val: InsnId, mask: Const, mask_name: Option<ID>, reason: Box<SideExitReason>, state: InsnId, recompile: Option<Recompile> },
    /// Side-exit if (val & mask) != 0
    GuardNoBitsSet { val: InsnId, mask: Const, mask_name: Option<ID>, reason: Box<SideExitReason>, state: InsnId },
    /// Side-exit if val is NULL.
    GuardNotNull { val: InsnId, reason: Box<SideExitReason>, state: InsnId },
    /// Side-exit if left is not greater than or equal to right (both operands are C long).
    GuardGreaterEq { left: InsnId, right: InsnId, reason: Box<SideExitReason>, state: InsnId },
    /// Side-exit if left is not less than right (both operands are C long).
    GuardLess { left: InsnId, right: InsnId, reason: Box<SideExitReason>, state: InsnId },

    /// Generate no code (or padding if necessary) and insert a patch point
    /// that can be rewritten to a side exit when the Invariant is broken.
    PatchPoint { invariant: Invariant, state: InsnId },

    /// Side-exit into the interpreter.
    /// If recompile is not None, the side exit will profile and invalidate the ISEQ
    /// so that it gets recompiled with the new profile data.
    SideExit { state: InsnId, reason: Box<SideExitReason>, recompile: Option<Recompile> },

    /// Increment a counter in ZJIT stats
    IncrCounter(Counter),

    /// Increment a counter in ZJIT stats for the given counter pointer
    IncrCounterPtr { counter_ptr: *mut u64 },

    /// Equivalent of RUBY_VM_CHECK_INTS. Automatically inserted by the compiler before jumps and
    /// return instructions.
    CheckInterrupts { state: InsnId },

    BreakPoint,

    /// Only use this instruction in tests where you need to end a block with
    /// a terminator, but don't ever expect the code to be executed.  This
    /// instruction should never be generated from iseq_to_hir
    Unreachable,
}

/// Macro that enumerates all operands of an Insn, dispatching to caller-provided
/// `$visit_one` macro for a single InsnId field and `$visit_many` macro for a
/// slice/Vec of InsnIds. Used by both `for_each_operand` and `for_each_operand_mut`.
macro_rules! for_each_operand_impl {
    ($self:expr, $visit_one:ident, $visit_many:ident $(, $mut:tt)?) => {
        match $self {
            Insn::Comment { .. }
            | Insn::Const { .. }
            | Insn::Param
            | Insn::LoadArg { .. }
            | Insn::Entries { .. }
            | Insn::EntryPoint { .. }
            | Insn::ResumeEntryPoint { .. }
            | Insn::LoadPC
            | Insn::LoadSP
            | Insn::LoadEC
            | Insn::GetEP { .. }
            | Insn::LoadSelf
            | Insn::BreakPoint | Insn::Unreachable
            | Insn::IncrCounter(_)
            | Insn::IncrCounterPtr { .. } => {}

            Insn::IsBlockGiven { block_handler } => {
                $visit_one!(*block_handler);
            }
            Insn::IsBlockParamModified { flags } => {
                $visit_one!(*flags);
            }
            Insn::CheckMatch { target, pattern, state, .. } => {
                $visit_one!(*target);
                $visit_one!(*pattern);
                $visit_one!(*state);
            }
            Insn::PatchPoint { state, .. }
            | Insn::CheckInterrupts { state }
            | Insn::PutSpecialObject { state, .. }
            | Insn::GetBlockParam { state, .. }
            | Insn::SymToProc { state, .. }
            | Insn::GetConstantPath { state, .. } => {
                $visit_one!(*state);
            }
            Insn::FixnumBitCheck { val, .. } => {
                $visit_one!(*val);
            }
            Insn::ArrayMax { elements, state, .. }
            | Insn::ArrayMin { elements, state, .. }
            | Insn::ArrayHash { elements, state, .. }
            | Insn::NewHash { elements, state, .. }
            | Insn::NewArray { elements, state, .. } => {
                $visit_many!(elements);
                $visit_one!(*state);
            }
            Insn::ArrayInclude { elements, target, state, .. } => {
                $visit_many!(elements);
                $visit_one!(*target);
                $visit_one!(*state);
            }
            Insn::ArrayPackBuffer { elements, fmt, buffer, state, .. } => {
                $visit_many!(elements);
                $visit_one!(*fmt);
                if let Some(buffer) = buffer {
                    $visit_one!(*buffer);
                }
                $visit_one!(*state);
            }
            Insn::DupArrayInclude { target, state, .. } => {
                $visit_one!(*target);
                $visit_one!(*state);
            }
            Insn::NewRange { low, high, state, .. }
            | Insn::NewRangeFixnum { low, high, state, .. } => {
                $visit_one!(*low);
                $visit_one!(*high);
                $visit_one!(*state);
            }
            Insn::StringConcat { strings, state, .. } => {
                $visit_many!(strings);
                $visit_one!(*state);
            }
            Insn::StringCoderange { string, cached } => {
                $visit_one!(*string);
                $visit_one!(*cached);
            }
            Insn::StringGetbyte { string, index } => {
                $visit_one!(*string);
                $visit_one!(*index);
            }
            Insn::StringByteslice { string, beg, len, state } => {
                $visit_one!(*string);
                $visit_one!(*beg);
                $visit_one!(*len);
                $visit_one!(*state);
            }
            Insn::StringArefFixnum { string, index, state }
            | Insn::StringArefOrd { string, index, state } => {
                $visit_one!(*string);
                $visit_one!(*index);
                $visit_one!(*state);
            }
            Insn::StringSetbyteFixnum { string, index, value } => {
                $visit_one!(*string);
                $visit_one!(*index);
                $visit_one!(*value);
            }
            Insn::StringAppend { recv, other, state }
            | Insn::StringAppendCodepoint { recv, other, state } => {
                $visit_one!(*recv);
                $visit_one!(*other);
                $visit_one!(*state);
            }
            Insn::StringEqual { left, right } => {
                $visit_one!(*left);
                $visit_one!(*right);
            }
            Insn::LoadFixnum { ptr, .. } => {
                $visit_one!(*ptr);
            }
            Insn::ToRegexp { values, state, .. } => {
                $visit_many!(values);
                $visit_one!(*state);
            }
            Insn::RefineType { val, .. }
            | Insn::Return { val }
            | Insn::Test { val }
            | Insn::BoolNegate { val }
            | Insn::BoxBool { val } => {
                $visit_one!(*val);
            }
            Insn::SetGlobal { val, state, .. }
            | Insn::Defined { v: val, state, .. }
            | Insn::StringIntern { val, state }
            | Insn::StringCopy { val, state, .. }
            | Insn::ObjectAlloc { val, state }
            | Insn::GuardType { val, state, .. }
            | Insn::GuardBitEquals { val, state, .. }
            | Insn::GuardMethodEntry { val, state, .. }
            | Insn::GuardAnyBitSet { val, state, .. }
            | Insn::GuardNoBitsSet { val, state, .. }
            | Insn::GuardNotNull { val, state, .. }
            | Insn::ToArray { val, state }
            | Insn::ExpandArrayToAry { val, state }
            | Insn::IsMethodCfunc { val, state, .. }
            | Insn::ToNewArray { val, state }
            | Insn::SetLocal { val, state, .. }
            | Insn::BoxFixnum { val, state } => {
                $visit_one!(*val);
                $visit_one!(*state);
            }
            Insn::GuardGreaterEq { left, right, state, .. }
            | Insn::GuardLess { left, right, state, .. } => {
                $visit_one!(*left);
                $visit_one!(*right);
                $visit_one!(*state);
            }
            Insn::Snapshot { state } => {
                $visit_many!(state.stack);
                $visit_many!(state.locals);
                // Option iterates like a 0/1-element slice, so visit_many works here.
                $visit_many!(state.caller);
            }
            Insn::FixnumAdd { left, right, state }
            | Insn::FixnumSub { left, right, state }
            | Insn::FixnumMult { left, right, state }
            | Insn::FixnumDiv { left, right, state }
            | Insn::FixnumMod { left, right, state }
            | Insn::ArrayExtend { left, right, state }
            | Insn::FixnumLShift { left, right, state } => {
                $visit_one!(*left);
                $visit_one!(*right);
                $visit_one!(*state);
            }
            Insn::FloatAdd { recv, other, state }
            | Insn::FloatSub { recv, other, state }
            | Insn::FloatMul { recv, other, state }
            | Insn::FloatDiv { recv, other, state } => {
                $visit_one!(*recv);
                $visit_one!(*other);
                $visit_one!(*state);
            }
            Insn::FloatToInt { recv, state } => {
                $visit_one!(*recv);
                $visit_one!(*state);
            }
            Insn::FloatSqrt { val, state } => {
                $visit_one!(*val);
                $visit_one!(*state);
            }
            Insn::FixnumToFloat { val } => {
                $visit_one!(*val);
            }
            Insn::FloatCmp { left, right, .. } |
            Insn::FixnumLt { left, right }
            | Insn::FixnumLe { left, right }
            | Insn::FixnumGt { left, right }
            | Insn::FixnumGe { left, right }
            | Insn::FixnumEq { left, right }
            | Insn::FixnumAnd { left, right }
            | Insn::FixnumOr { left, right }
            | Insn::FixnumXor { left, right }
            | Insn::IntAdd { left, right }
            | Insn::IntLt { left, right }
            | Insn::IntAnd { left, right }
            | Insn::IntOr { left, right }
            | Insn::FixnumRShift { left, right }
            | Insn::IsBitEqual { left, right }
            | Insn::IsBitNotEqual { left, right } => {
                $visit_one!(*left);
                $visit_one!(*right);
            }
            Insn::Jump(BranchEdge { args, .. }) => {
                $visit_many!(args);
            }
            Insn::CondBranch { val, if_true: BranchEdge { args: true_args, .. }, if_false: BranchEdge { args: false_args, .. } } => {
                $visit_one!(*val);
                $visit_many!(true_args);
                $visit_many!(false_args);
            }
            Insn::CondBranchHasType(insn) => {
                $visit_one!(insn.val);
                $visit_many!(insn.if_true.args);
                $visit_many!(insn.if_false.args);
            }
            Insn::CondBranchTest { val, if_true: BranchEdge { args: true_args, .. }, if_false: BranchEdge { args: false_args, .. } } => {
                $visit_one!(*val);
                $visit_many!(true_args);
                $visit_many!(false_args);
            }
            Insn::CondBranchFixnumCmp(insn) => {
                $visit_one!(insn.left);
                $visit_one!(insn.right);
                $visit_many!(insn.if_true.args);
                $visit_many!(insn.if_false.args);
            }
            Insn::ArrayDup { val, state }
            | Insn::Throw { val, state, .. }
            | Insn::HashDup { val, state } => {
                $visit_one!(*val);
                $visit_one!(*state);
            }
            Insn::ArrayAref { array, index } => {
                $visit_one!(*array);
                $visit_one!(*index);
            }
            Insn::ArrayArefChecked { array, index, length } => {
                $visit_one!(*array);
                $visit_one!(*index);
                $visit_one!(*length);
            }
            Insn::ArrayStore { array, index, val, state } => {
                $visit_one!(*array);
                $visit_one!(*index);
                $visit_one!(*val);
                $visit_one!(*state);
            }
            Insn::ArrayPop { array, state } => {
                $visit_one!(*array);
                $visit_one!(*state);
            }
            Insn::ArrayLength { array } => {
                $visit_one!(*array);
            }
            Insn::AdjustBounds { index, length } => {
                $visit_one!(*index);
                $visit_one!(*length);
            }
            Insn::HashAref { hash, key, state } => {
                $visit_one!(*hash);
                $visit_one!(*key);
                $visit_one!(*state);
            }
            Insn::HashAset { hash, key, val, state } => {
                $visit_one!(*hash);
                $visit_one!(*key);
                $visit_one!(*val);
                $visit_one!(*state);
            }
            Insn::Send { recv, args, state, .. }
            | Insn::SendForward { recv, args, state, .. }
            | Insn::InvokeBuiltin { recv, args, state, .. }
            | Insn::InvokeSuper { recv, args, state, .. }
            | Insn::InvokeSuperForward { recv, args, state, .. }
            | Insn::InvokeProc { recv, args, state, .. } => {
                $visit_one!(*recv);
                $visit_many!(args);
                $visit_one!(*state);
            }
            Insn::PushInlineFrame { recv, state, exit_state, block, captured, .. } => {
                $visit_one!(*recv);
                if let Some(BlockHandler::BlockArgProc(id) | BlockHandler::BlockArgSymbol(id) | BlockHandler::FrameBlock(id)) = &$($mut)? *block {
                    $visit_one!(*id);
                }
                $visit_one!(*state);
                $visit_one!(*exit_state);
                if let Some(captured) = &$($mut)? *captured {
                    $visit_one!(*captured);
                }
            }
            // SendDirect/CCallWithFrame/CCallVariadic carry their operands behind a Box,
            // which stable Rust can't destructure in a pattern. visit_one takes a place, so
            // a box field works the same as the deref'd bindings used by other arms.
            Insn::SendDirect(insn) => {
                $visit_one!(insn.recv);
                $visit_many!(insn.args);
                if let Some(BlockHandler::BlockArgProc(id) | BlockHandler::BlockArgSymbol(id) | BlockHandler::FrameBlock(id)) = &$($mut)? insn.block {
                    $visit_one!(*id);
                }
                $visit_one!(insn.state);
                $visit_one!(insn.exit_state);
            }
            Insn::CCallWithFrame(insn) => {
                $visit_one!(insn.recv);
                $visit_many!(insn.args);
                if let Some(BlockHandler::BlockArgProc(id) | BlockHandler::BlockArgSymbol(id) | BlockHandler::FrameBlock(id)) = &$($mut)? insn.block {
                    $visit_one!(*id);
                }
                $visit_one!(insn.state);
                $visit_one!(insn.exit_state);
            }
            Insn::CCallVariadic(insn) => {
                $visit_one!(insn.recv);
                $visit_many!(insn.args);
                if let Some(BlockHandler::BlockArgProc(id) | BlockHandler::BlockArgSymbol(id) | BlockHandler::FrameBlock(id)) = &$($mut)? insn.block {
                    $visit_one!(*id);
                }
                $visit_one!(insn.state);
                $visit_one!(insn.exit_state);
            }
            Insn::InvokeBlock { args, state, .. } => {
                $visit_many!(args);
                $visit_one!(*state);
            }
            Insn::InvokeBlockIseqDirect { captured, args, state, .. } => {
                $visit_one!(*captured);
                $visit_many!(args);
                $visit_one!(*state);
            }
            Insn::InvokeBlockIfunc { block_handler, args, state, .. } => {
                $visit_one!(*block_handler);
                $visit_many!(args);
                $visit_one!(*state);
            }
            Insn::CCall { recv, args, .. } => {
                $visit_one!(*recv);
                $visit_many!(args);
            }
            Insn::CCallWithGC(insn) => {
                $visit_one!(insn.recv);
                $visit_many!(insn.args);
                $visit_one!(insn.state);
            }
            Insn::GetIvar { self_val, state, .. }
            | Insn::DefinedIvar { self_val, state, .. } => {
                $visit_one!(*self_val);
                $visit_one!(*state);
            }
            Insn::GetConstant { klass, allow_nil, state, .. } => {
                $visit_one!(*klass);
                $visit_one!(*allow_nil);
                $visit_one!(*state);
            }
            Insn::SetIvar { self_val, val, state, .. } => {
                $visit_one!(*self_val);
                $visit_one!(*val);
                $visit_one!(*state);
            }
            Insn::GetClassVar { state, .. }
            | Insn::PopInlineFrame { state, .. } => {
                $visit_one!(*state);
            }
            Insn::SetClassVar { val, state, .. } => {
                $visit_one!(*val);
                $visit_one!(*state);
            }
            Insn::ArrayPush { array, val, state } => {
                $visit_one!(*array);
                $visit_one!(*val);
                $visit_one!(*state);
            }
            Insn::AnyToString { val, state, .. } | Insn::FixnumToString { val, state } => {
                $visit_one!(*val);
                $visit_one!(*state);
            }
            Insn::LoadField { recv, .. } => {
                $visit_one!(*recv);
            }
            Insn::GetCref { ep } => {
                $visit_one!(*ep);
            }
            Insn::LoadKlassCacheEntry { cache, klass } => {
                $visit_one!(*cache);
                $visit_one!(*klass);
            }
            Insn::StoreField { recv, val, .. }
            | Insn::WriteBarrier { recv, val } => {
                $visit_one!(*recv);
                $visit_one!(*val);
            }
            Insn::GetGlobal { state, .. }
            | Insn::GetSpecialSymbol { state, .. }
            | Insn::GetSpecialNumber { state, .. }
            | Insn::ObjectAllocClass { state, .. }
            | Insn::SideExit { state, .. } => {
                $visit_one!(*state);
            }
            Insn::UnboxFixnum { val } => {
                $visit_one!(*val);
            }
            Insn::FixnumAref { recv, index } => {
                $visit_one!(*recv);
                $visit_one!(*index);
            }
            Insn::IsA { val, class } | Insn::IsInstanceOf { val, class } => {
                $visit_one!(*val);
                $visit_one!(*class);
            }
        }
    };
}

impl Insn {
    /// Not every instruction returns a value. Return true if the instruction does and false otherwise.
    pub fn has_output(&self) -> bool {
        match self {
            Insn::Comment { .. }
            | Insn::Jump(_)
            | Insn::Entries { .. }
            | Insn::CondBranch { .. } | Insn::CondBranchHasType { .. } | Insn::CondBranchTest { .. } | Insn::CondBranchFixnumCmp { .. }
            | Insn::EntryPoint { .. } | Insn::ResumeEntryPoint { .. } | Insn::Return { .. }
            | Insn::PatchPoint { .. } | Insn::SetIvar { .. } | Insn::SetClassVar { .. } | Insn::ArrayExtend { .. }
            | Insn::ArrayPush { .. } | Insn::SideExit { .. } | Insn::SetGlobal { .. }
            | Insn::SetLocal { .. } | Insn::Throw { .. } | Insn::IncrCounter(_) | Insn::IncrCounterPtr { .. }
            | Insn::CheckInterrupts { .. } | Insn::BreakPoint | Insn::Unreachable
            | Insn::StoreField { .. } | Insn::WriteBarrier { .. } | Insn::HashAset { .. }
            | Insn::ArrayStore { .. }
            | Insn::PushInlineFrame { .. } | Insn::PopInlineFrame { .. } => false,
            _ => true,
        }
    }

    /// Return true if the instruction ends a basic block and false otherwise.
    pub fn is_terminator(&self) -> bool {
        match self {
            Insn::Unreachable | Insn::CondBranch { .. } | Insn::CondBranchHasType { .. } | Insn::CondBranchTest { .. } | Insn::CondBranchFixnumCmp { .. }
            | Insn::Jump(_) | Insn::Entries { .. } | Insn::Return { .. } | Insn::SideExit { .. } | Insn::Throw { .. } => true,
            _ => false,
        }
    }

    /// Return true if the instruction is a jump (has successor blocks in the CFG).
    pub fn is_jump(&self) -> bool {
        match self {
            Insn::CondBranch { .. } | Insn::CondBranchHasType { .. } | Insn::CondBranchTest { .. } | Insn::CondBranchFixnumCmp { .. }
            | Insn::Jump(_) | Insn::Entries { .. } => true,
            _ => false,
        }
    }

    /// Return true if the instruction is a dynamic send that can own counters in `send_counters`.
    pub fn is_send(&self) -> bool {
        matches!(self, Insn::Send { .. } | Insn::InvokeSuper { .. })
    }

    /// Call `f` on each operand (InsnId) of this instruction.
    pub fn for_each_operand(&self, mut f: impl FnMut(InsnId)) {
        macro_rules! visit_one { ($p:expr) => { f($p) }; }
        macro_rules! visit_many { ($s:expr) => { for id in ($s).iter() { f(*id) } }; }
        for_each_operand_impl!(self, visit_one, visit_many);
    }

    /// Call `f` on a mutable reference to each operand (InsnId) of this instruction.
    pub fn for_each_operand_mut(&mut self, mut f: impl FnMut(&mut InsnId)) {
        macro_rules! visit_one { ($p:expr) => { f(&mut $p) }; }
        macro_rules! visit_many { ($s:expr) => { for id in ($s).iter_mut() { f(id) } }; }
        for_each_operand_impl!(self, visit_one, visit_many, mut);
    }

    /// Call `f` on each operand, short-circuiting on the first error.
    pub fn try_for_each_operand<E>(&self, mut f: impl FnMut(InsnId) -> Result<(), E>) -> Result<(), E> {
        macro_rules! visit_one { ($p:expr) => { f($p)? }; }
        macro_rules! visit_many { ($s:expr) => { for id in ($s).iter() { f(*id)? } }; }
        for_each_operand_impl!(self, visit_one, visit_many);
        Ok(())
    }

    pub fn print<'a>(&self, ptr_map: &'a PtrPrintMap, fun: Option<&'a FunctionPrinter>) -> InsnPrinter<'a> {
        InsnPrinter { inner: self.clone(), ptr_map, fun }
    }

    // TODO(Jacob): Model SP. ie, all allocations modify stack size but using the effect for stack modification feels excessive
    // TODO(Jacob): Add sideeffect failure bit
    fn effects_of(&self) -> Effect {
        const allocates: Effect = Effect::read_write(abstract_heaps::PC.union(abstract_heaps::Allocator), abstract_heaps::Allocator);
        match &self {
            Insn::Comment { .. } => effects::Empty,
            Insn::Const { .. } => effects::Empty,
            Insn::Param { .. } => effects::Empty,
            Insn::LoadArg { .. } => effects::Empty,
            Insn::StringCopy { .. } => allocates,
            Insn::StringIntern { .. } => effects::Any,
            Insn::StringConcat { .. } => effects::Any,
            Insn::StringCoderange { .. } => Effect::read_write(abstract_heaps::Other, abstract_heaps::Other),
            Insn::StringGetbyte { .. } => Effect::read_write(abstract_heaps::Other, abstract_heaps::Empty),
            Insn::StringByteslice { .. } => allocates.union(Effect::read(abstract_heaps::Other)),
            // It reads the string and allocates, so it can be removed when the result is unused
            Insn::StringArefFixnum { .. } => Effect::read_write(abstract_heaps::PC.union(abstract_heaps::Allocator).union(abstract_heaps::Other), abstract_heaps::Allocator),
            // The slow path calls #ord on nil for an index out of range
            Insn::StringArefOrd { .. } => effects::Any,
            Insn::StringSetbyteFixnum { .. } => effects::Any,
            Insn::StringAppend { .. } => effects::Any,
            Insn::StringAppendCodepoint { .. } => effects::Any,
            Insn::StringEqual { .. } => Effect::write(abstract_heaps::Allocator),
            Insn::LoadFixnum { .. } => Effect::read(abstract_heaps::Other),
            Insn::ToRegexp { .. } => effects::Any,
            Insn::PutSpecialObject { .. } => effects::Any,
            Insn::ToArray { .. } => effects::Any,
            Insn::ExpandArrayToAry { .. } => effects::Any,
            Insn::ToNewArray { .. } => effects::Any,
            Insn::NewArray { .. } => allocates,
            Insn::NewHash { elements, .. } => {
                // NewHash's operands may be hashed and compared for equality, which could have
                // side-effects. Empty hashes are definitely elidable.
                if elements.is_empty() {
                    Effect::write(abstract_heaps::Allocator)
                }
                else {
                    effects::Any
                }
            },
            Insn::NewRange { .. } => effects::Any,
            Insn::NewRangeFixnum { .. } => allocates,
            Insn::ArrayDup { .. } => allocates,
            Insn::ArrayHash { .. } => effects::Any,
            Insn::ArrayMax { .. } => effects::Any,
            Insn::ArrayMin { .. } => effects::Any,
            Insn::ArrayInclude { .. } => effects::Any,
            Insn::ArrayPackBuffer { .. } => effects::Any,
            Insn::DupArrayInclude { .. } => effects::Any,
            Insn::ArrayExtend { .. } => effects::Any,
            Insn::ArrayPush { .. } => effects::Any,
            Insn::ArrayAref { ..  } => Effect::read_write(abstract_heaps::Memory, abstract_heaps::Empty),
            Insn::ArrayArefChecked { ..  } => Effect::read_write(abstract_heaps::Memory, abstract_heaps::Empty),
            Insn::ArrayStore { .. } => effects::Any,
            Insn::ArrayPop { ..  } => effects::Any,
            Insn::ArrayLength { .. } => Effect::write(abstract_heaps::Empty),
            Insn::AdjustBounds { .. } => effects::Empty,
            Insn::HashAref { .. } => effects::Any,
            Insn::HashAset { .. } => effects::Any,
            Insn::HashDup { .. } => allocates,
            Insn::ObjectAlloc { .. } => effects::Any,
            Insn::ObjectAllocClass { .. } => allocates,
            Insn::Test { .. } => effects::Empty,
            Insn::IsMethodCfunc { .. } => effects::Any,
            Insn::IsBitEqual { .. } => effects::Empty,
            Insn::IsBitNotEqual { .. } => effects::Empty,
            Insn::BoxBool { .. } => effects::Empty,
            Insn::BoolNegate { .. } => effects::Empty,
            Insn::BoxFixnum { .. } => effects::Empty,
            Insn::UnboxFixnum { .. } => effects::Empty,
            Insn::FixnumAref { .. } => effects::Empty,
            Insn::Defined { .. } => effects::Any,
            Insn::GetConstant { .. } => effects::Any,
            Insn::GetConstantPath { .. } => effects::Any,
            Insn::IsBlockGiven { .. } => effects::Empty,
            Insn::FixnumBitCheck { .. } => effects::Empty,
            // IsA needs to read the class of the value and traverse the class hierarchy, which we model as reading from Memory.
            Insn::IsA { .. } => Effect::read_write(abstract_heaps::Memory, abstract_heaps::Empty),
            // IsInstanceOf reads the class of the value and, for a singleton class, its superclass chain.
            Insn::IsInstanceOf { .. } => Effect::read_write(abstract_heaps::Memory, abstract_heaps::Empty),
            Insn::GetGlobal { .. } => effects::Any,
            Insn::SetGlobal { .. } => effects::Any,
            Insn::GetIvar { .. } => effects::Any,
            Insn::SetIvar { .. } => effects::Any,
            Insn::DefinedIvar { .. } => effects::Any,
            Insn::LoadPC { .. } => Effect::read_write(abstract_heaps::PC, abstract_heaps::Empty),
            Insn::LoadEC { .. } => effects::Empty,
            Insn::LoadSP { .. } => effects::Empty,
            // GetEP reads from the current frame pointer (abstract_heaps::Frame) and also traverses previous frames too.
            Insn::GetEP { .. } => Effect::read_write(abstract_heaps::Memory, abstract_heaps::Empty),
            Insn::GetCref { .. } => Effect::read_write(abstract_heaps::Memory, abstract_heaps::Empty),
            Insn::LoadSelf { .. } => Effect::read_write(abstract_heaps::Frame, abstract_heaps::Empty),
            Insn::LoadField { .. } => Effect::read_write(abstract_heaps::Memory, abstract_heaps::Empty),
            Insn::LoadKlassCacheEntry { .. } => Effect::read_write(abstract_heaps::Memory, abstract_heaps::Empty),
            Insn::StoreField { .. } => Effect::read_write(abstract_heaps::Empty, abstract_heaps::Memory),
            // TODO: Refine CheckMatch effects by flag.
            Insn::CheckMatch { .. } => effects::Any,
            // WriteBarrier can write to object flags and mark bits in Allocator memory.
            // This is why WriteBarrier writes to the "Memory" effect. We do not yet have a more granular specialization for flags
            Insn::WriteBarrier { .. } => Effect::read_write(abstract_heaps::Allocator, abstract_heaps::Allocator.union(abstract_heaps::Memory)),
            Insn::SetLocal { .. } => effects::Any,
            Insn::GetSpecialSymbol { .. } => effects::Any,
            Insn::GetSpecialNumber { .. } => effects::Any,
            Insn::GetClassVar { .. } => effects::Any,
            Insn::SetClassVar { .. } => effects::Any,
            Insn::IsBlockParamModified { .. } => effects::Empty,
            Insn::GetBlockParam { .. } => effects::Any,
            Insn::SymToProc { .. } => effects::Any,
            Insn::Snapshot { .. } => effects::Empty,
            Insn::Jump(_) => effects::Any,
            Insn::CondBranch { .. } => effects::Any,
            Insn::CondBranchHasType(insn)
                => Effect::read_write(
                    if insn.expected.is_subtype(types::Immediate) { abstract_heaps::Empty } else { abstract_heaps::Memory },
                    abstract_heaps::Control
                ),
            Insn::CondBranchTest { .. } | Insn::CondBranchFixnumCmp(_)
                => Effect::read_write(abstract_heaps::Empty, abstract_heaps::Control),
            Insn::CCall { elidable, .. } => {
                if *elidable {
                    Effect::write(abstract_heaps::Allocator)
                }
                else {
                    effects::Any
                }
            },
            Insn::CCallWithGC(_) => effects::Any,
            Insn::CCallWithFrame(insn) => {
                if insn.elidable {
                    Effect::write(abstract_heaps::Allocator)
                }
                else {
                    effects::Any
                }
            },
            Insn::CCallVariadic(_) => effects::Any,
            Insn::Send { .. } => effects::Any,
            Insn::SendForward { .. } => effects::Any,
            Insn::InvokeSuper { .. } => effects::Any,
            Insn::InvokeSuperForward { .. } => effects::Any,
            Insn::InvokeBlock { .. } => effects::Any,
            Insn::InvokeBlockIfunc { .. } => effects::Any,
            Insn::SendDirect(_) => effects::Any,
            // TODO (nirvdrum 2026-05-28): Revisit when PushInlineFrame is
            // actually lightweight. The frame writes here pay for the spill
            // ceremony in the current full frame-push codegen. A lightweight
            // push that keeps caller state in SSA should drop Frame (and likely
            // most of Other) from the write set, and PopLightweightFrame could
            // collapse to Empty.
            //
            // Currently, spills caller PC, SP, locals, and stack and installs a
            // new CFP. It may side-exit on stack overflow. It does not allocate,
            // invalidate PatchPoint invariants, or set the interrupt flag, so
            // optimizations tracking those heaps can flow across an inlined call.
            Insn::PushInlineFrame { .. } => Effect::read_write(
                abstract_heaps::Memory,
                abstract_heaps::Frame
                    .union(abstract_heaps::Other)
                    .union(abstract_heaps::Control),
            ),
            // Restores SP/CFP and updates ec->cfp.
            // No side exit, no allocation, no PatchPoint invalidation, no interrupt flag write.
            Insn::PopInlineFrame { .. } => Effect::read_write(
                abstract_heaps::Empty,
                abstract_heaps::Other,
            ),
            Insn::InvokeBuiltin { .. } => effects::Any,
            Insn::EntryPoint { .. } => effects::Any,
            Insn::ResumeEntryPoint { .. } => effects::Any,
            Insn::Return { .. } => effects::Any,
            Insn::Throw { .. } => effects::Any,
            Insn::FixnumAdd { .. } => effects::Empty,
            Insn::FixnumSub { .. } => effects::Empty,
            Insn::FixnumMult { .. } => effects::Empty,
            Insn::FixnumDiv { .. } => effects::Any,
            Insn::FixnumMod { .. } => effects::Any,
            Insn::FloatAdd { .. } => effects::Any,
            Insn::FloatSub { .. } => effects::Any,
            Insn::FloatMul { .. } => effects::Any,
            Insn::FloatDiv { .. } => effects::Any,
            Insn::FloatToInt { .. } => effects::Any,
            Insn::FloatSqrt { .. } => effects::Any,
            Insn::FloatCmp { .. } => effects::Empty,
            Insn::FixnumToFloat { .. } => effects::Empty,
            Insn::FixnumEq { .. } => effects::Empty,
            Insn::FixnumLt { .. } => effects::Empty,
            Insn::FixnumLe { .. } => effects::Empty,
            Insn::FixnumGt { .. } => effects::Empty,
            Insn::FixnumGe { .. } => effects::Empty,
            Insn::FixnumAnd { .. } => effects::Empty,
            Insn::FixnumOr { .. } => effects::Empty,
            Insn::FixnumXor { .. } => effects::Empty,
            Insn::IntAdd { .. } => effects::Empty,
            Insn::IntLt { .. } => effects::Empty,
            Insn::IntAnd { .. } => effects::Empty,
            Insn::IntOr { .. } => effects::Empty,
            Insn::FixnumLShift { .. } => effects::Empty,
            Insn::FixnumRShift { .. } => effects::Empty,
            Insn::AnyToString { .. } => effects::Any,
            Insn::FixnumToString { .. } => allocates,
            Insn::GuardType { guard_type, .. }
                => Effect::read_write(
                    if guard_type.is_subtype(types::Immediate) { abstract_heaps::Empty } else { abstract_heaps::Memory },
                    abstract_heaps::Control
                ),
            Insn::GuardBitEquals { .. } => Effect::read_write(abstract_heaps::Empty, abstract_heaps::Control),
            // Reads the svar's cref_or_me field
            Insn::GuardMethodEntry { .. } => Effect::read_write(abstract_heaps::Memory, abstract_heaps::Control),
            Insn::GuardAnyBitSet { .. } => Effect::read_write(abstract_heaps::Empty, abstract_heaps::Control),
            Insn::GuardNoBitsSet { .. } => Effect::read_write(abstract_heaps::Empty, abstract_heaps::Control),
            Insn::GuardNotNull { .. } => Effect::read_write(abstract_heaps::Empty, abstract_heaps::Control),
            Insn::GuardGreaterEq { .. } => Effect::read_write(abstract_heaps::Empty, abstract_heaps::Control),
            Insn::GuardLess { .. } => Effect::read_write(abstract_heaps::Empty, abstract_heaps::Control),
            Insn::PatchPoint { .. } => Effect::read_write(abstract_heaps::PatchPoint, abstract_heaps::Control),
            Insn::SideExit { .. } => effects::Any,
            Insn::IncrCounter(_) => Effect::read_write(abstract_heaps::Empty, abstract_heaps::Stats),
            Insn::IncrCounterPtr { .. } => Effect::read_write(abstract_heaps::Empty, abstract_heaps::Stats),
            Insn::CheckInterrupts { .. } => Effect::read_write(abstract_heaps::InterruptFlag, abstract_heaps::Control),
            Insn::InvokeProc { .. } => effects::Any,
            Insn::InvokeBlockIseqDirect { .. } => effects::Any,
            Insn::RefineType { .. } => effects::Empty,
            Insn::Entries { .. } => effects::Any,
            Insn::BreakPoint | Insn::Unreachable => Effect::read_write(abstract_heaps::Empty, abstract_heaps::Control),
        }
    }

    /// Return true if we can safely omit the instruction. This occurs when one of the following
    /// conditions are met.
    /// 1. The instruction does not write anything.
    /// 2. The instruction only allocates and writes nothing else.
    /// Calling the effects of our instruction `insn_effects`, we need:
    /// `effects::Empty` to include `insn_effects.write` or `effects::Allocator` to include
    /// `insn_effects.write`.
    /// We can simplify this to `effects::Empty.union(effects::Allocator).includes(insn_effects.write)`.
    /// But the union of `Allocator` and `Empty` is simply `Allocator`, so our entire function
    /// collapses to `effects::Allocator.includes(insn_effects.write)`.
    /// Note: These are restrictions on the `write` `EffectSet` only. Even instructions with
    /// `read: effects::Any` could potentially be omitted.
    fn is_elidable(&self) -> bool {
        // Comments intentionally have no semantic effect, but they are diagnostics that should
        // survive DCE so optimized HIR dumps retain the information callers inserted.
        if matches!(self, Insn::Comment { .. }) {
            return false;
        }

        abstract_heaps::Allocator.includes(self.effects_of().write_bits())
    }

    /// Whether this instruction may break an Invariant that a PatchPoint asserts (e.g., by calling
    /// arbitrary code). PatchPoints can't be deduplicated or hoisted across such instructions.
    fn may_invalidate_invariants(&self) -> bool {
        self.effects_of().write_bits().overlaps(abstract_heaps::PatchPoint)
    }

    fn counts_against_inlining_budget(&self) -> bool {
        match self {
            // Don't count metadata-only instructions.
            Insn::Comment { .. }
            | Insn::IncrCounter { .. }
            | Insn::IncrCounterPtr { .. }
            | Insn::Snapshot { .. }
            | Insn::PatchPoint { .. }
            => false,
            _ => true,
        }
    }
}

/// Print adaptor for [`Insn`]. See [`PtrPrintMap`].
pub struct InsnPrinter<'a> {
    fun: Option<&'a FunctionPrinter<'a>>,
    inner: Insn,
    ptr_map: &'a PtrPrintMap,
}

impl<'a> InsnPrinter<'a> {
    /// Showing all the instructions without filtering?
    fn show_all(&self) -> bool {
        matches!(self.fun, Some(FunctionPrinter { display_snapshot_and_tp_patchpoints: true, .. }))
    }

    fn block_handler(&self, block: &BlockHandler) -> String {
        match block {
            BlockHandler::BlockArgProc(block_arg) | BlockHandler::BlockArgSymbol(block_arg) => format!("&{block_arg}"),
            BlockHandler::FrameBlock(block_handler) => format!("frame_block:{block_handler}"),
            BlockHandler::BlockIseq(blockiseq) => format!("{:p}", self.ptr_map.map_ptr(*blockiseq)),
            BlockHandler::BlockArg => "&block".to_string(),
        }
    }
}

fn get_local_var_id(iseq: IseqPtr, level: u32, ep_offset: u32) -> ID {
    let mut current_iseq = iseq;
    for _ in 0..level {
        current_iseq = unsafe { rb_get_iseq_body_parent_iseq(current_iseq) };
    }
    let local_idx = ep_offset_to_local_idx(current_iseq, ep_offset);
    unsafe { rb_zjit_local_id(current_iseq, local_idx.try_into().unwrap()) }
}

/// Get the name of a local variable given iseq, level, and ep_offset.
/// Returns
/// - `":name"` if iseq is available and name is a real identifier,
/// - `"<empty>"` for anonymous locals.
/// - `None` if iseq is not available.
///   (When `Insn` is printed in a panic/debug message the `Display::fmt` method is called, which can't access an iseq.)
///
/// This mimics local_var_name() from iseq.c.
fn get_local_var_name_for_printer(iseq: Option<IseqPtr>, level: u32, ep_offset: u32) -> Option<String> {
    let id = get_local_var_id(iseq?, level, ep_offset);

    if id_is_empty(id) {
        return Some(String::from("<empty>"));
    }

    Some(format!(":{}", id.contents_lossy()))
}


fn id_is_empty(id: ID) -> bool {
    id.0 == 0 || unsafe { rb_id2str(id) } == Qfalse
}

/// Construct a qualified method name for display/debug output.
/// Returns strings like "Array#length" for instance methods or "Foo.bar" for singleton methods.
pub(crate) fn qualified_method_name(class: VALUE, method_id: ID) -> String {
    let method_name = method_id.contents_lossy();
    // rb_zjit_singleton_class_p also checks if it's a class
    if unsafe { rb_zjit_singleton_class_p(class) } {
        let class_name = get_class_name(unsafe { rb_class_attached_object(class) });
        format!("{class_name}.{method_name}")
    } else {
        let class_name = get_class_name(class);
        format!("{class_name}#{method_name}")
    }
}

static REGEXP_FLAGS: &[(u32, &str)] = &[
    (ONIG_OPTION_MULTILINE, "MULTILINE"),
    (ONIG_OPTION_IGNORECASE, "IGNORECASE"),
    (ONIG_OPTION_EXTEND, "EXTENDED"),
    (ARG_ENCODING_FIXED, "FIXEDENCODING"),
    (ARG_ENCODING_NONE, "NOENCODING"),
];

impl<'a> std::fmt::Display for InsnPrinter<'a> {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        macro_rules! write_separated {
            ($f:expr, $start:expr, $sep: expr, $vec:expr) => {
                {
                    let mut sep = $start;
                    for item in $vec {
                        write!($f, "{sep}{item}")?;
                        sep = $sep;
                    }
                }
            };
        }
        match &self.inner {
            Insn::Comment { message } => write!(f, "# {message}"),
            Insn::Const { val } => { write!(f, "Const {}", val.print(self.ptr_map)) }
            Insn::Param => { write!(f, "Param") }
            Insn::LoadArg { idx, id, .. } => { write!(f, "LoadArg :{id}@{idx}") }
            Insn::Entries { targets } => {
                write!(f, "Entries")?;
                write_separated!(f, " ", ", ", targets);
                Ok(())
            }
            Insn::NewArray { elements, .. } => {
                write!(f, "NewArray")?;
                write_separated!(f, " ", ", ", elements);
                Ok(())
            }
            Insn::ArrayAref { array, index, .. } => {
                write!(f, "ArrayAref {array}, {index}")
            }
            Insn::ArrayArefChecked { array, index, length } => {
                write!(f, "ArrayArefChecked {array}, {index}, {length}")
            }
            Insn::ArrayStore { array, index, val, .. } => {
                write!(f, "ArrayStore {array}, {index}, {val}")
            }
            Insn::ArrayPop { array, .. } => {
                write!(f, "ArrayPop {array}")
            }
            Insn::ArrayLength { array } => {
                write!(f, "ArrayLength {array}")
            }
            Insn::AdjustBounds { index, length } => {
                write!(f, "AdjustBounds {index}, {length}")
            }
            Insn::NewHash { elements, .. } => {
                write!(f, "NewHash")?;
                let mut prefix = " ";
                for chunk in elements.chunks(2) {
                    if let [key, value] = chunk {
                        write!(f, "{prefix}{key}: {value}")?;
                        prefix = ", ";
                    }
                }
                Ok(())
            }
            Insn::NewRange { low, high, flag, .. } => {
                write!(f, "NewRange {low} {flag} {high}")
            }
            Insn::NewRangeFixnum { low, high, flag, .. } => {
                write!(f, "NewRangeFixnum {low} {flag} {high}")
            }
            Insn::ArrayMax { elements, .. } => {
                write!(f, "ArrayMax")?;
                write_separated!(f, " ", ", ", elements);
                Ok(())
            }
            Insn::ArrayMin { elements, .. } => {
                write!(f, "ArrayMin")?;
                write_separated!(f, " ", ", ", elements);
                Ok(())
            }
            Insn::ArrayHash { elements, .. } => {
                write!(f, "ArrayHash")?;
                write_separated!(f, " ", ", ", elements);
                Ok(())
            }
            Insn::ArrayInclude { elements, target, .. } => {
                write!(f, "ArrayInclude")?;
                write_separated!(f, " ", ", ", elements);
                write!(f, " | {target}")
            }
            Insn::ArrayPackBuffer { elements, fmt, buffer, .. } => {
                write!(f, "ArrayPackBuffer ")?;
                for element in elements {
                    write!(f, "{element}, ")?;
                }
                write!(f, "fmt: {fmt}")?;
                if let Some(buffer) = buffer {
                    write!(f, ", buf: {buffer}")?;
                }
                Ok(())
            }
            Insn::DupArrayInclude { ary, target, .. } => {
                write!(f, "DupArrayInclude {} | {}", ary.print(self.ptr_map), target)
            }
            Insn::ArrayDup { val, .. } => { write!(f, "ArrayDup {val}") }
            Insn::HashDup { val, .. } => { write!(f, "HashDup {val}") }
            Insn::HashAref { hash, key, .. } => { write!(f, "HashAref {hash}, {key}")}
            Insn::HashAset { hash, key, val, .. } => { write!(f, "HashAset {hash}, {key}, {val}")}
            Insn::ObjectAlloc { val, .. } => { write!(f, "ObjectAlloc {val}") }
            &Insn::ObjectAllocClass { class, .. } => {
                let class_name = get_class_name(class);
                write!(f, "ObjectAllocClass {class_name}:{}", class.print(self.ptr_map))
            }
            Insn::StringCopy { val, .. } => { write!(f, "StringCopy {val}") }
            Insn::StringConcat { strings, .. } => {
                write!(f, "StringConcat")?;
                write_separated!(f, " ", ", ", strings);
                Ok(())
            }
            Insn::StringCoderange { string, cached } => {
                write!(f, "StringCoderange {string}, {cached}")
            }
            Insn::StringGetbyte { string, index, .. } => {
                write!(f, "StringGetbyte {string}, {index}")
            }
            Insn::StringArefFixnum { string, index, .. } => {
                write!(f, "StringArefFixnum {string}, {index}")
            }
            Insn::StringArefOrd { string, index, .. } => {
                write!(f, "StringArefOrd {string}, {index}")
            }
            Insn::StringByteslice { string, beg, len, .. } => {
                write!(f, "StringByteslice {string}, {beg}, {len}")
            }
            Insn::StringSetbyteFixnum { string, index, value, .. } => {
                write!(f, "StringSetbyteFixnum {string}, {index}, {value}")
            }
            Insn::StringAppend { recv, other, .. } => {
                write!(f, "StringAppend {recv}, {other}")
            }
            Insn::StringAppendCodepoint { recv, other, .. } => {
                write!(f, "StringAppendCodepoint {recv}, {other}")
            }
            Insn::StringEqual { left, right } => {
                write!(f, "StringEqual {left}, {right}")
            }
            Insn::LoadFixnum { ptr, num_bytes, byteswap } => {
                let byteswap = if *byteswap { " byteswap" } else { "" };
                write!(f, "LoadFixnum {ptr}, {num_bytes}{byteswap}")
            }
            Insn::ToRegexp { values, opt, .. } => {
                write!(f, "ToRegexp")?;
                write_separated!(f, " ", ", ", values);

                let opt = *opt as u32;
                if opt != 0 {
                    write!(f, ", ")?;
                    let mut sep = "";
                    for (flag, name) in REGEXP_FLAGS {
                        if opt & flag != 0 {
                            write!(f, "{sep}{name}")?;
                            sep = "|";
                        }
                    }
                }

                Ok(())
            }
            Insn::Test { val } => { write!(f, "Test {val}") }
            Insn::IsMethodCfunc { val, cd, .. } => { write!(f, "IsMethodCFunc {val}, :{}", ruby_call_method_name(*cd)) }
            Insn::IsBitEqual { left, right } => write!(f, "IsBitEqual {left}, {right}"),
            Insn::IsBitNotEqual { left, right } => write!(f, "IsBitNotEqual {left}, {right}"),
            Insn::BoxBool { val } => write!(f, "BoxBool {val}"),
            Insn::BoolNegate { val } => write!(f, "BoolNegate {val}"),
            Insn::BoxFixnum { val, .. } => write!(f, "BoxFixnum {val}"),
            Insn::UnboxFixnum { val } => write!(f, "UnboxFixnum {val}"),
            Insn::FixnumAref { recv, index } => write!(f, "FixnumAref {recv}, {index}"),
            Insn::Jump(target) => { write!(f, "Jump {target}") }
            Insn::CondBranch { val, if_true, if_false } => { write!(f, "CondBranch {val}, {if_true}, {if_false}") },
            Insn::CondBranchTest { val, if_true, if_false } => { write!(f, "CondBranchTest {val}, {if_true}, {if_false}") },
            Insn::CondBranchFixnumCmp(insn) => {
                let CondBranchFixnumCmpData { op, left, right, if_true, if_false } = &**insn;
                write!(f, "CondBranchFixnumCmp {op}, {left}, {right}, {if_true}, {if_false}")
            }
            Insn::CondBranchHasType(insn) => {
                let CondBranchHasTypeData { val, expected, if_true, if_false } = &**insn;
                write!(f, "CondBranchHasType {val}, {}, {if_true}, {if_false}", expected.print(self.ptr_map))
            },
            Insn::SendDirect(insn) => {
                let SendDirectData { recv, cme, iseq, args, block, jit_entry_idx, .. } = &**insn;
                let block = match block {
                    Some(block) => self.block_handler(block),
                    None => format!("{:p}", ptr::null::<u8>()),
                };
                let method_name = unsafe { (**cme).called_id };
                write!(f, "SendDirect {recv}, {block}, :{method_name} ({:?})", self.ptr_map.map_ptr(*iseq))?;
                if *jit_entry_idx != 0 {
                    write!(f, ", jit_entry_idx={jit_entry_idx}")?;
                }
                write_separated!(f, ", ", ", ", args);
                Ok(())
            }
            Insn::PushInlineFrame { recv, iseq, cme, num_args, block, captured, .. } => {
                if let Some(captured) = captured {
                    write!(f, "PushInlineFrame <block>, {recv} ({:?})", self.ptr_map.map_ptr(*iseq))?;
                    write!(f, ", captured={captured}")?;
                } else {
                    let method_name = unsafe { (**cme).called_id };
                    write!(f, "PushInlineFrame :{method_name}, {recv} ({:?})", self.ptr_map.map_ptr(*iseq))?;
                }
                write!(f, ", num_args={num_args}")?;
                if let Some(block) = block {
                    write!(f, ", block={}", self.block_handler(block))?;
                }
                Ok(())
            }
            Insn::PopInlineFrame { .. } => {
                write!(f, "PopInlineFrame")
            }
            Insn::Send { recv, cd, args, block, reason, .. } => {
                // For tests, we want to check HIR snippets textually. Addresses change
                // between runs, making tests fail. Instead, pick an arbitrary hex value to
                // use as a "pointer" so we can check the rest of the HIR.
                match *block {
                    Some(BlockHandler::BlockIseq(blockiseq)) =>
                        write!(f, "Send {recv}, {:p}, :{}", self.ptr_map.map_ptr(blockiseq), ruby_call_method_name(*cd))?,
                    Some(BlockHandler::BlockArg) =>
                        write!(f, "Send {recv}, &block, :{}", ruby_call_method_name(*cd))?,
                    Some(BlockHandler::BlockArgProc(_) | BlockHandler::BlockArgSymbol(_) | BlockHandler::FrameBlock(_)) =>
                        unreachable!("a guarded block arg or a frame block is not sent through Send"),
                    None =>
                        write!(f, "Send {recv}, :{}", ruby_call_method_name(*cd))?,
                }
                write_separated!(f, ", ", ", ", args);
                write!(f, " # SendFallbackReason: {reason}")?;
                Ok(())
            }
            Insn::SendForward { recv, cd, args, blockiseq, reason, .. } => {
                write!(f, "SendForward {recv}, {:p}, :{}", self.ptr_map.map_ptr(*blockiseq), ruby_call_method_name(*cd))?;
                write_separated!(f, ", ", ", ", args);
                write!(f, " # SendFallbackReason: {reason}")?;
                Ok(())
            }
            Insn::InvokeSuper { recv, blockiseq, args, reason, .. } => {
                write!(f, "InvokeSuper {recv}, {:p}", self.ptr_map.map_ptr(*blockiseq))?;
                write_separated!(f, ", ", ", ", args);
                write!(f, " # SendFallbackReason: {reason}")?;
                Ok(())
            }
            Insn::InvokeSuperForward { recv, blockiseq, args, reason, .. } => {
                write!(f, "InvokeSuperForward {recv}, {:p}", self.ptr_map.map_ptr(*blockiseq))?;
                write_separated!(f, ", ", ", ", args);
                write!(f, " # SendFallbackReason: {reason}")?;
                Ok(())
            }
            Insn::InvokeBlock { args, reason, .. } => {
                write!(f, "InvokeBlock")?;
                write_separated!(f, " ", ", ", args);
                write!(f, " # SendFallbackReason: {reason}")?;
                Ok(())
            }
            Insn::InvokeBlockIfunc { block_handler, args, .. } => {
                write!(f, "InvokeBlockIfunc {block_handler}")?;
                write_separated!(f, ", ", ", ", args);
                Ok(())
            }
            Insn::InvokeProc { recv, args, .. } => {
                write!(f, "InvokeProc {recv}")?;
                write_separated!(f, ", ", ", ", args);
                Ok(())
            }
            Insn::InvokeBlockIseqDirect { iseq, captured, args, .. } => {
                write!(f, "InvokeBlockIseqDirect ({:?}), {captured}", self.ptr_map.map_ptr(*iseq))?;
                write_separated!(f, ", ", ", ", args);
                Ok(())
            }
            Insn::InvokeBuiltin { bf, args, leaf, .. } => {
                let bf_name = unsafe { CStr::from_ptr((**bf).name) }.to_str().unwrap();
                write!(f, "InvokeBuiltin{} {}",
                           if *leaf { " leaf" } else { "" },
                           // e.g. Code that use `Primitive.cexpr!`. From BUILTIN_INLINE_PREFIX.
                           if bf_name.starts_with("_bi") { "<inline_expr>" } else { bf_name })?;
                write_separated!(f, ", ", ", ", args);
                Ok(())
            }
            &Insn::EntryPoint { jit_entry_idx: Some(idx) } => write!(f, "EntryPoint JIT({idx})"),
            &Insn::EntryPoint { jit_entry_idx: None } => write!(f, "EntryPoint interpreter"),
            &Insn::ResumeEntryPoint { insn_idx, stack_size } => write!(f, "EntryPoint resume({insn_idx}, stack_size={stack_size})"),
            Insn::Return { val } => { write!(f, "Return {val}") }
            Insn::FixnumAdd  { left, right, .. } => { write!(f, "FixnumAdd {left}, {right}") },
            Insn::FixnumSub  { left, right, .. } => { write!(f, "FixnumSub {left}, {right}") },
            Insn::FixnumMult { left, right, .. } => { write!(f, "FixnumMult {left}, {right}") },
            Insn::FixnumDiv  { left, right, .. } => { write!(f, "FixnumDiv {left}, {right}") },
            Insn::FixnumMod  { left, right, .. } => { write!(f, "FixnumMod {left}, {right}") },
            Insn::FloatAdd   { recv, other, .. } => { write!(f, "FloatAdd {recv}, {other}") },
            Insn::FloatSub   { recv, other, .. } => { write!(f, "FloatSub {recv}, {other}") },
            Insn::FloatMul   { recv, other, .. } => { write!(f, "FloatMul {recv}, {other}") },
            Insn::FloatDiv   { recv, other, .. } => { write!(f, "FloatDiv {recv}, {other}") },
            Insn::FloatToInt { recv, .. } => { write!(f, "FloatToInt {recv}") },
            Insn::FloatSqrt { val, .. } => { write!(f, "FloatSqrt {val}") },
            Insn::FloatCmp { op, left, right } => { write!(f, "FloatCmp {op:?}, {left}, {right}") },
            Insn::FixnumToFloat { val } => { write!(f, "FixnumToFloat {val}") },
            Insn::FixnumEq   { left, right, .. } => { write!(f, "FixnumEq {left}, {right}") },
            Insn::FixnumLt   { left, right, .. } => { write!(f, "FixnumLt {left}, {right}") },
            Insn::FixnumLe   { left, right, .. } => { write!(f, "FixnumLe {left}, {right}") },
            Insn::FixnumGt   { left, right, .. } => { write!(f, "FixnumGt {left}, {right}") },
            Insn::FixnumGe   { left, right, .. } => { write!(f, "FixnumGe {left}, {right}") },
            Insn::FixnumAnd  { left, right, .. } => { write!(f, "FixnumAnd {left}, {right}") },
            Insn::FixnumOr   { left, right, .. } => { write!(f, "FixnumOr {left}, {right}") },
            Insn::FixnumXor  { left, right, .. } => { write!(f, "FixnumXor {left}, {right}") },
            Insn::IntAdd     { left, right } => { write!(f, "IntAdd {left}, {right}") },
            Insn::IntLt      { left, right } => { write!(f, "IntLt {left}, {right}") },
            Insn::IntAnd     { left, right } => { write!(f, "IntAnd {left}, {right}") },
            Insn::LoadKlassCacheEntry { cache, klass } => { write!(f, "LoadKlassCacheEntry {cache}, {klass}") },
            Insn::IntOr      { left, right } => { write!(f, "IntOr {left}, {right}") },
            Insn::FixnumLShift { left, right, .. } => { write!(f, "FixnumLShift {left}, {right}") },
            Insn::FixnumRShift { left, right, .. } => { write!(f, "FixnumRShift {left}, {right}") },
            Insn::GuardType { val, guard_type, recompile, .. } => {
                write!(f, "GuardType {val}, {}", guard_type.print(self.ptr_map))?;
                if recompile.is_some() {
                    write!(f, " recompile")?;
                }
                return Ok(())
            },
            Insn::RefineType { val, new_type, .. } => { write!(f, "RefineType {val}, {}", new_type.print(self.ptr_map)) },
            Insn::GuardBitEquals { val, expected, recompile, .. } => {
                write!(f, "GuardBitEquals {val}, {}", expected.print(self.ptr_map))?;
                if recompile.is_some() {
                    write!(f, " recompile")?;
                }
                return Ok(())
            },
            Insn::GuardMethodEntry { val, expected, .. } => { write!(f, "GuardMethodEntry {val}, {}", expected.print(self.ptr_map)) },
            Insn::GuardAnyBitSet { val, mask, mask_name, recompile, .. } => {
                let mask = mask.print(self.ptr_map);
                let recompile = if recompile.is_some() { " recompile" } else { "" };
                if let Some(name) = mask_name {
                    write!(f, "GuardAnyBitSet {val}, {name}={mask}{recompile}")
                } else {
                    write!(f, "GuardAnyBitSet {val}, {mask}{recompile}")
                }
            },
            Insn::GuardNoBitsSet { val, mask, mask_name: Some(name), .. } => { write!(f, "GuardNoBitsSet {val}, {name}={}", mask.print(self.ptr_map)) },
            Insn::GuardNoBitsSet { val, mask, .. } => { write!(f, "GuardNoBitsSet {val}, {}", mask.print(self.ptr_map)) },
            Insn::GuardNotNull { val, .. } => { write!(f, "GuardNotNull {val}") },
            Insn::GuardLess { left, right, .. } => write!(f, "GuardLess {left}, {right}"),
            Insn::GuardGreaterEq { left, right, .. } => write!(f, "GuardGreaterEq {left}, {right}"),
            &Insn::GetBlockParam { level, ep_offset, state, .. } => {
                let iseq = self.fun.map(|fun| fun.fun.frame_state_iseq(state));
                let name = get_local_var_name_for_printer(iseq, level, ep_offset)
                    .map_or(String::new(), |x| format!("{x}, "));
                write!(f, "GetBlockParam {name}l{level}, EP@{ep_offset}")
            },
            Insn::PatchPoint { invariant, state } => {
                write!(f, "PatchPoint {}", invariant.print(self.ptr_map))?;
                if self.show_all() {
                    write!(f, ", {}", state)?;
                }
                Ok(())
            }
            &Insn::SymToProc { level, ep_offset, state, .. } => {
                let iseq = self.fun.map(|fun| fun.fun.frame_state_iseq(state));
                let name = get_local_var_name_for_printer(iseq, level, ep_offset)
                    .map_or(String::new(), |x| format!("{x}, "));
                write!(f, "SymToProc {name}l{level}, EP@{ep_offset}")
            },
            Insn::GetConstant { klass, id, allow_nil, .. } => {
                write!(f, "GetConstant {klass}, :{}, {allow_nil}", id.contents_lossy())
            }
            Insn::GetConstantPath { ic, .. } => { write!(f, "GetConstantPath {:p}", self.ptr_map.map_ptr(*ic)) },
            Insn::IsBlockGiven { block_handler } => { write!(f, "IsBlockGiven {block_handler}") },
            Insn::FixnumBitCheck {val, index} => { write!(f, "FixnumBitCheck {val}, {index}") },
            Insn::CCall { cfunc, recv, args, name, owner, return_type: _, elidable: _ } => {
                let display_name = if *owner == Qnil { name.contents_lossy().to_string() } else { qualified_method_name(*owner, *name) };
                write!(f, "CCall {recv}, :{}@{:p}", display_name, self.ptr_map.map_ptr(*cfunc))?;
                write_separated!(f, ", ", ", ", args);
                Ok(())
            },
            Insn::CCallWithGC(insn) => {
                let CCallWithGCData { cfunc, recv, args, name, owner, .. } = &**insn;
                let display_name = if *owner == Qnil { name.contents_lossy().to_string() } else { qualified_method_name(*owner, *name) };
                write!(f, "CCallWithGC {recv}, :{}@{:p}", display_name, self.ptr_map.map_ptr(*cfunc))?;
                write_separated!(f, ", ", ", ", args);
                Ok(())
            },
            Insn::CCallWithFrame(insn) => {
                let CCallWithFrameData { cfunc, recv, args, name, cme, block, .. } = &**insn;
                write!(f, "CCallWithFrame {recv}, :{}@{:p}", qualified_method_name(unsafe { (**cme).owner }, *name), self.ptr_map.map_ptr(*cfunc))?;
                write_separated!(f, ", ", ", ", args);
                if let Some(block) = block {
                    write!(f, ", block={}", self.block_handler(block))?;
                }
                Ok(())
            },
            Insn::CCallVariadic(insn) => {
                let CCallVariadicData { cfunc, recv, args, name, cme, block, .. } = &**insn;
                write!(f, "CCallVariadic {recv}, :{}@{:p}", qualified_method_name(unsafe { (**cme).owner }, *name), self.ptr_map.map_ptr(*cfunc))?;
                write_separated!(f, ", ", ", ", args);
                if let Some(block) = block {
                    write!(f, ", block={}", self.block_handler(block))?;
                }
                Ok(())
            },
            Insn::IncrCounterPtr { .. } => write!(f, "IncrCounterPtr"),
            Insn::Snapshot { state } => write!(f, "Snapshot {}", state.print(self.ptr_map)),
            Insn::Defined { op_type, v, .. } => {
                // op_type (enum defined_type) printing logic from iseq.c.
                // Not sure why rb_iseq_defined_string() isn't exhaustive.
                write!(f, "Defined ")?;
                let op_type = *op_type;
                if op_type == DEFINED_FUNC {
                    write!(f, "func")?;
                } else if op_type == DEFINED_REF {
                    write!(f, "ref")?;
                } else if op_type == DEFINED_CONST_FROM {
                    write!(f, "constant-from")?;
                } else {
                    write!(f, "{}", String::from_utf8_lossy(unsafe { rb_iseq_defined_string(op_type).as_rstring_byte_slice().unwrap() }))?;
                };
                write!(f, ", {v}")
            }
            Insn::DefinedIvar { self_val, id, .. } => write!(f, "DefinedIvar {self_val}, :{}", id.contents_lossy()),
            Insn::GetIvar { self_val, id, .. } => write!(f, "GetIvar {self_val}, :{}", id.contents_lossy()),
            Insn::CheckMatch { target, pattern, flag, .. } => {
                const TYPE_MASK: u32 = 0x03;
                const ARRAY_FLAG: u32 = 0x04;

                let match_type = match *flag & TYPE_MASK {
                    VM_CHECKMATCH_TYPE_WHEN => "WHEN",
                    VM_CHECKMATCH_TYPE_CASE => "CASE",
                    VM_CHECKMATCH_TYPE_RESCUE => "RESCUE",
                    _ => return write!(f, "CheckMatch {target}, {pattern}, {flag}"),
                };
                let flag = if *flag & ARRAY_FLAG != 0 {
                    format!("{match_type}|ARRAY")
                } else {
                    match_type.to_string()
                };
                write!(f, "CheckMatch {target}, {pattern}, {flag}")
            }
            Insn::LoadPC => write!(f, "LoadPC"),
            Insn::LoadEC => write!(f, "LoadEC"),
            Insn::LoadSP => write!(f, "LoadSP"),
            &Insn::GetEP { level } => write!(f, "GetEP {level}"),
            Insn::GetCref { ep } => write!(f, "GetCref {ep}"),
            Insn::LoadSelf => write!(f, "LoadSelf"),
            &Insn::LoadField { recv, id, offset, return_type: _, num_bits: _ } => {
                write!(f, "LoadField {recv}, :{id}@{:#x}", self.ptr_map.map_offset(offset))
            }
            &Insn::StoreField { recv, id, offset, val, num_bits: _ } => write!(f, "StoreField {recv}, :{id}@{:#x}, {val}", self.ptr_map.map_offset(offset)),
            &Insn::WriteBarrier { recv, val } => write!(f, "WriteBarrier {recv}, {val}"),
            Insn::SetIvar { self_val, id, val, .. } => write!(f, "SetIvar {self_val}, :{}, {val}", id.contents_lossy()),
            Insn::GetGlobal { id, .. } => write!(f, "GetGlobal :{}", id.contents_lossy()),
            Insn::SetGlobal { id, val, .. } => write!(f, "SetGlobal :{}, {val}", id.contents_lossy()),
            &Insn::IsBlockParamModified { flags } => {
                write!(f, "IsBlockParamModified {flags}")
            },
            &Insn::SetLocal { val, level, ep_offset, state } => {
                let iseq = self.fun.map(|fun| fun.fun.frame_state_iseq(state));
                let name = get_local_var_name_for_printer(iseq, level, ep_offset).map_or(String::new(), |x| format!("{x}, "));
                write!(f, "SetLocal {name}l{level}, EP@{ep_offset}, {val}")
            },
            Insn::GetSpecialSymbol { symbol_type, .. } => write!(f, "GetSpecialSymbol {symbol_type:?}"),
            Insn::GetSpecialNumber { nth, .. } => write!(f, "GetSpecialNumber {nth}"),
            Insn::GetClassVar { id, .. } => write!(f, "GetClassVar :{}", id.contents_lossy()),
            Insn::SetClassVar { id, val, .. } => write!(f, "SetClassVar :{}, {val}", id.contents_lossy()),
            Insn::ToArray { val, .. } => write!(f, "ToArray {val}"),
            Insn::ExpandArrayToAry { val, .. } => write!(f, "ExpandArrayToAry {val}"),
            Insn::ToNewArray { val, .. } => write!(f, "ToNewArray {val}"),
            Insn::ArrayExtend { left, right, .. } => write!(f, "ArrayExtend {left}, {right}"),
            Insn::ArrayPush { array, val, .. } => write!(f, "ArrayPush {array}, {val}"),
            Insn::StringIntern { val, .. } => { write!(f, "StringIntern {val}") },
            Insn::AnyToString { val, .. } => { write!(f, "AnyToString {val}") },
            Insn::FixnumToString { val, .. } => { write!(f, "FixnumToString {val}") },
            Insn::SideExit { reason, recompile, .. } => {
                if recompile.is_some() {
                    write!(f, "SideExit {reason} recompile")
                } else {
                    write!(f, "SideExit {reason}")
                }
            }
            Insn::PutSpecialObject { value_type, .. } => write!(f, "PutSpecialObject {value_type}"),
            Insn::Throw { throw_state, val, .. } => {
                write!(f, "Throw ")?;
                match throw_state & VM_THROW_STATE_MASK {
                    RUBY_TAG_NONE   => write!(f, "TAG_NONE"),
                    RUBY_TAG_RETURN => write!(f, "TAG_RETURN"),
                    RUBY_TAG_BREAK  => write!(f, "TAG_BREAK"),
                    RUBY_TAG_NEXT   => write!(f, "TAG_NEXT"),
                    RUBY_TAG_RETRY  => write!(f, "TAG_RETRY"),
                    RUBY_TAG_REDO   => write!(f, "TAG_REDO"),
                    RUBY_TAG_RAISE  => write!(f, "TAG_RAISE"),
                    RUBY_TAG_THROW  => write!(f, "TAG_THROW"),
                    RUBY_TAG_FATAL  => write!(f, "TAG_FATAL"),
                    tag => write!(f, "{tag}")
                }?;
                if throw_state & VM_THROW_NO_ESCAPE_FLAG != 0 {
                    write!(f, "|NO_ESCAPE")?;
                }
                write!(f, ", {val}")
            }
            Insn::IncrCounter(counter) => write!(f, "IncrCounter {counter:?}"),
            Insn::CheckInterrupts { .. } => write!(f, "CheckInterrupts"),
            Insn::IsA { val, class } => write!(f, "IsA {val}, {class}"),
            Insn::IsInstanceOf { val, class } => write!(f, "IsInstanceOf {val}, {class}"),
            Insn::BreakPoint => write!(f, "BreakPoint"),
            Insn::Unreachable => write!(f, "Unreachable"),
        }
    }
}

impl std::fmt::Display for Insn {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        self.print(&PtrPrintMap::identity(), None).fmt(f)
    }
}

/// A basic block in a [`Function`].
#[derive(Default, Debug)]
pub struct Block {
    /// The index of the first YARV instruction for the Block in the ISEQ
    pub insn_idx: u32,
    params: Vec<InsnId>,
    insns: Vec<InsnId>,
    /// The return block of an inlined method frame that may get new incoming edges later,
    /// when a non-local `return` from a block inlined later is compiled into a jump to it.
    /// Optimizations must not merge it into its predecessor or narrow its params.
    pinned: bool,
}

impl Block {
    /// Return an iterator over params
    pub fn params(&self) -> Iter<'_, InsnId> {
        self.params.iter()
    }

    /// Return an iterator over insns
    pub fn insns(&self) -> Iter<'_, InsnId> {
        self.insns.iter()
    }
}

/// Pretty printer for [`Function`].
pub struct FunctionPrinter<'a> {
    fun: &'a Function,
    display_snapshot_and_tp_patchpoints: bool,
    ptr_map: PtrPrintMap,
}

impl<'a> FunctionPrinter<'a> {
    pub fn without_snapshot(fun: &'a Function) -> Self {
        let mut ptr_map = PtrPrintMap::identity();
        if cfg!(test) {
            ptr_map.map_ptrs = true;
        }
        Self { fun, display_snapshot_and_tp_patchpoints: false, ptr_map }
    }

    pub fn with_snapshot(fun: &'a Function) -> FunctionPrinter<'a> {
        let mut printer = Self::without_snapshot(fun);
        printer.display_snapshot_and_tp_patchpoints = true;
        printer
    }
}

/// Write a HIR dump to the file given by --zjit-dump-hir=some_directory, or to stdout if no path
/// was given.
fn print_hir_dump(label: &str, body: &dyn std::fmt::Display) {
    match crate::options::get_option_ref!(dump_hir_file) {
        Some(path) => {
            use std::io::Write;
            let result = std::fs::OpenOptions::new().create(true).append(true).open(path)
                .and_then(|mut file| writeln!(file, "{label}:\n{body}"));
            if let Err(e) = result {
                eprintln!("ZJIT: Failed to write HIR dump to '{}': {}", path.display(), e);
            }
        }
        None => println!("{label}:\n{body}"),
    }
}

/// Union-Find (Disjoint-Set) is a data structure for managing disjoint sets that has an interface
/// of two operations:
///
/// * find (what set is this item part of?)
/// * union (join these two sets)
///
/// Union-Find identifies sets by their *representative*, which is some chosen element of the set.
/// This is implemented by structuring each set as its own graph component with the representative
/// pointing at nothing. For example:
///
/// * A -> B -> C
/// * D -> E
///
/// This represents two sets `C` and `E`, with three and two members, respectively. In this
/// example, `find(A)=C`, `find(C)=C`, `find(D)=E`, and so on.
///
/// To union sets, call `make_equal_to` on any set element. That is, `make_equal_to(A, D)` and
/// `make_equal_to(B, E)` have the same result: the two sets are joined into the same graph
/// component. After this operation, calling `find` on any element will return `E`.
///
/// This is a useful data structure in compilers because it allows in-place rewriting without
/// linking/unlinking instructions and without replacing all uses. When calling `make_equal_to` on
/// any instruction, all of its uses now implicitly point to the replacement.
///
/// This does mean that pattern matching and analysis of the instruction graph must be careful to
/// call `find` whenever it is inspecting an instruction (or its operands). If not, this may result
/// in missing optimizations.
#[derive(Debug)]
struct UnionFind<T: Copy + Into<usize>> {
    forwarded: Vec<T>,
}

impl<T: Copy + Into<usize> + PartialEq + std::convert::From<usize>> UnionFind<T> {
    fn new() -> UnionFind<T> {
        UnionFind { forwarded: vec![] }
    }

    /// Private. Return the internal representation of the forwarding pointer for a given element.
    fn at(&self, idx: T) -> T {
        self.forwarded.get(idx.into()).unwrap_or(&idx).to_owned()
    }

    /// Private. Set the internal representation of the forwarding pointer for the given element
    /// `idx`. Extend the internal vector if necessary.
    fn set(&mut self, idx: T, value: T) {
        if idx.into() >= self.forwarded.len() {
            for i in self.forwarded.len()..=idx.into() {
                self.forwarded.push(i.into());
            }
        }
        self.forwarded[idx.into()] = value;
    }

    /// Find the set representative for `insn`. Perform path compression at the same time to speed
    /// up further find operations. For example, before:
    ///
    /// `A -> B -> C`
    ///
    /// and after `find(A)`:
    ///
    /// ```text
    /// A -> C
    /// B ---^
    /// ```
    pub fn find(&mut self, insn: T) -> T {
        let result = self.find_const(insn);
        if result != insn {
            // Path compression
            self.set(insn, result);
        }
        result
    }

    /// Find the set representative for `insn` without doing path compression.
    fn find_const(&self, insn: T) -> T {
        let mut result = insn;
        loop {
            let found = self.at(result);
            if found == result { return found; }
            result = found;
        }
    }

    /// Union the two sets containing `insn` and `target` such that every element in `insn`s set is
    /// now part of `target`'s. Neither argument must be the representative in its set.
    pub fn make_equal_to(&mut self, insn: T, target: T) {
        let insn = self.find(insn);
        let target = self.find(target);
        self.set(insn, target);
    }
}

#[derive(Clone, Debug, PartialEq)]
pub enum ValidationError {
    BlockHasNoTerminator(BlockId),
    // The terminator and its actual position
    TerminatorNotAtEnd(BlockId, InsnId, usize),
    /// Expected length, actual length
    MismatchedBlockArity(BlockId, usize, usize),
    JumpTargetNotInRPO(BlockId),
    // The offending instruction, and the operand
    OperandNotDefined(BlockId, InsnId, InsnId),
    /// The offending block and instruction
    DuplicateInstruction(BlockId, InsnId),
    /// The offending instruction, its operand, expected type string, actual type string
    MismatchedOperandType(InsnId, InsnId, String, String),
    // There is an irreducible loop indicated by the backedge from the first block to the second
    // block.
    IrreducibleLoopEdge(BlockId, BlockId),
    MiscValidationError(InsnId, String),
}

/// Set of flags incompatible with direct sends to forwardable callees.
/// Maximum encoded size of a method that yields to a literal block and is inlined regardless of
/// the inlining threshold, so that its `yield` calls the literal block directly. If the block may
/// `break` or `return`, it's inlined regardless of the budget as well, so the throw can become a jump.
const ITERATOR_INLINE_MAX_CALLEE_SIZE: usize = 128;

/// The largest callee, in YARV code size, that a caller may still inline once it spent its
/// inlining budget, e.g. `def resolve_class(name) = class_loader.load(name)`. A callee this
/// small is about as much code as the call it replaces.
const TINY_INLINE_MAX_CALLEE_SIZE: usize = 8;

/// The number of tiny callees a caller may inline past its budget. Tiny callees can still
/// call each other, so this bounds the growth.
const MAX_TINY_INLINES_PAST_BUDGET: usize = 16;

const FORWARDABLE_CALLEE_BLOCKERS: u32 =
    // `gen_send_iseq_direct` currently handles only the interpreter's `vm_call_iseq_forwardable`
    // fastpath case on forwardable ISEQs: pass non-`...` arguments to a `...` callee, which sets
    // the callinfo of non-`...` arguments into the callee's local variable `...`.
    //
    // On the other hand, that fastpath and `gen_send_iseq_direct` don't handle the VM_CALL_FORWARDING
    // case: pass `...` to a `...` callee, which sets the caller's callinfo into the callee's `...`
    // local variable. It needs to be specialized differently.
    VM_CALL_FORWARDING
    // We only support `def foo(...)` cases for now.
    | VM_CALL_ARGS_SPLAT | VM_CALL_KW_SPLAT | VM_CALL_ARGS_BLOCKARG;

unsafe extern "C" {
    fn rb_hash_dup(hash: VALUE) -> VALUE;
    fn rb_zjit_iseq_method_unrefined_p(cme: *const rb_callable_method_entry_t) -> bool;
}

/// Check if we can emit SendDirect to the given ISEQ with the given arguments.
fn can_direct_send(iseq: *const rb_iseq_t, caller_args: &CallerArguments, has_block: bool, caller_splat: Option<CallerSplat>) -> Result<(), SendDirectFailure> {
    let mut complex_arg_counters = vec![];
    let mut count_failure = |counter| complex_arg_counters.push(counter);
    let params = unsafe { iseq.params() };

    use Counter::*;
    let forwardable = 0 != params.flags.forwardable();
    if forwardable && caller_args.flags & FORWARDABLE_CALLEE_BLOCKERS != 0
                                       { count_failure(complex_arg_pass_param_forwardable) }
    // A caller **hash would have to be split into the callee's keywords and a copy for **kwrest.
    // Explicit caller keywords are known statically, so they can be packed into a new Hash.
    let has_kwrest = 0 != params.flags.has_kwrest();
    if has_kwrest && caller_args.flags & VM_CALL_KW_SPLAT != 0
                                       { count_failure(complex_arg_pass_param_kwrest) }

    // If the caller passes a block (literal or &block), we need to fall back to the
    // interpreter for two cases it handles that we don't:
    // 1. Methods with &nil reject blocks with ArgumentError
    // 2. Methods that don't use blocks emit "unused block" warnings
    if has_block && 0 != params.flags.accepts_no_block()
                                       { count_failure(complex_arg_pass_accepts_no_block) }
    if has_block && 0 == params.flags.use_block()
                                       { count_failure(complex_arg_pass_does_not_use_block) }

    if !complex_arg_counters.is_empty() {
        return Err(SendDirectFailure::with_counters(
            ComplexArgPass,
            complex_arg_counters,
        ));
    }

    // A forwardable callee has a single `...` parameter that takes the caller's arguments, and its frame is
    // grown by exactly the call site's argument count, so none of the parameter matching below applies to it.
    if forwardable {
        // `IseqCall` stores argc as u16, and the callee frame has to fit the copied arguments.
        if u16::try_from(caller_args.original.len()).is_err() {
            return Err(SendDirectFailure::new(OperandTooLarge));
        }
        return Ok(());
    }

    let lead_num = params.lead_num;
    let opt_num = params.opt_num;
    let post_num = params.post_num;
    let keyword = params.keyword;
    let kw_req_num = if keyword.is_null() { 0 } else { unsafe { (*keyword).required_num } };
    let kw_total_num = if keyword.is_null() { 0 } else { unsafe { (*keyword).num } };
    let caller_kw_count = caller_args.kwarg_count;
    let has_rest = 0 != params.flags.has_rest();
    let caller_positional = match caller_args.original.len().checked_sub(caller_kw_count) {
        Some(count) => count,
        None => {
            return Err(SendDirectFailure::new(ArgcParamMismatch));
        }
    };
    // A caller splat occupies one argument slot before expansion. Replace that
    // slot with its profiled length to get the effective positional argument count.
    let caller_positional = match caller_splat {
        None => caller_positional,
        Some(splat) => caller_positional - 1 + splat.length as usize,
    };

    // Match vm_args.c's setup_parameters_complex via args_kw_argv_to_hash:
    // keywords passed to a method with no keyword parameters can become one
    // positional hash before the argument count check.
    let keywords_as_positional_hash = caller_kw_count != 0 && keyword.is_null();
    let effective_positional = caller_positional + usize::from(keywords_as_positional_hash);
    let caller_positional_i32 = match c_int::try_from(effective_positional) {
        Ok(argc) => argc,
        Err(_) => {
            return Err(SendDirectFailure::new(ArgcParamMismatch));
        }
    };
    let min_positional = lead_num + post_num;
    let positional_ok = if has_rest {
        (min_positional..).contains(&caller_positional_i32)
    } else {
        (min_positional..=min_positional + opt_num).contains(&caller_positional_i32)
    };
    if !positional_ok {
        return Err(SendDirectFailure::new(ArgcParamMismatch));
    }

    // Plain keyword-to-positional-hash is safe to synthesize below. Keep VM
    // dispatch for callee modes that need keyword-sensitive handling: **nil
    // rejection and ruby2_keywords flag preservation.
    if keywords_as_positional_hash
        && (params.flags.accepts_no_kwarg() != 0 || params.flags.ruby2_keywords() != 0)
    {
        return Err(SendDirectFailure::with_counters(
            ComplexArgPass,
            vec![complex_arg_pass_keyword_to_positional_hash],
        ));
    }

    // After keyword-to-positional-hash, SendDirect receives no keyword slots;
    // the caller keywords are represented by one extra positional Hash.
    let effective_keyword_count = if keywords_as_positional_hash { 0 } else { caller_kw_count };
    // Keywords the callee doesn't declare go to its **kwrest Hash.
    let kw_max_num = if has_kwrest { c_int::MAX } else { kw_total_num };
    let keyword_ok = c_int::try_from(effective_keyword_count)
        .as_ref()
        .map(|argc| (kw_req_num..=kw_max_num).contains(argc))
        .unwrap_or(false);
    if !keyword_ok {
        return Err(SendDirectFailure::new(ArgcParamMismatch));
    }

    // Compute the final argc after keyword setup and rest packing:
    // send_argc = packed positional args + callee's total keywords (all kw slots are filled) + **kwrest slot.
    // With *rest, SendDirect receives one rest-array slot instead of each rest
    // element, so cap positional argc at required/post + filled opts + rest slot.
    let passed_opt_num = (caller_positional_i32 - min_positional).min(opt_num) as usize;
    // Without *rest, use the converted positional count so the synthesized
    // keyword Hash is included in the SendDirect argument count.
    let send_positional_argc = if has_rest { min_positional as usize + passed_opt_num + 1 } else { effective_positional };
    let send_argc = send_positional_argc + kw_total_num as usize + usize::from(has_kwrest);

    // IseqCall stores the JIT entry index and argc as u16.
    if u16::try_from(send_argc).is_err() {
        return Err(SendDirectFailure::new(OperandTooLarge));
    }

    Ok(())
}

/// Policy that controls how optimization passes generate code.
/// Determined at compile time based on the ISEQ's compilation history.
#[derive(Debug)]
struct CompilePolicy {
    /// When true, optimization passes should avoid generating guards that
    /// side-exit, and instead use fallback paths (e.g. C calls) on mismatch.
    /// Set when this is the final version of an ISEQ after recompilation.
    no_side_exits: bool,
    /// When true, the ISEQ is lukewarm (see [`crate::payload::IseqPayload::is_lukewarm`]), so
    /// only small callees are inlined into it.
    lukewarm: bool,
}

/// Callee size threshold for inlining into lukewarm ISEQs. Small callees like accessors and
/// predicates make the caller cheaper to compile and run when inlined.
const LUKEWARM_INLINE_THRESHOLD: usize = 12;

#[derive(Debug, Clone, Copy)]
struct SetIvarSpec {
    profiled_type: ProfiledType,
    ivar_index: attr_index_t,
    next_shape: ShapeId,
}

impl CompilePolicy {
    fn new(iseq: *const rb_iseq_t) -> Self {
        // When a previous version was invalidated and we've reached the version
        // limit, avoid speculative optimizations that may side-exit.
        if iseq.is_null() {
            return Self { no_side_exits: false, lukewarm: false };
        }
        let payload = get_or_create_iseq_payload(iseq);
        let no_side_exits = payload.versions.iter().any(
            |v| unsafe { v.as_ref() }.is_invalidated()
        ) && payload.versions.len() + 1 >= payload.max_versions();
        Self { no_side_exits, lukewarm: payload.is_lukewarm() }
    }
}

/// A wrapper around [`InsnId`] that indicates the instruction's operands have been resolved.
#[derive(Debug, Clone, Copy)]
pub struct ResolvedInsnId(pub InsnId);

impl ResolvedInsnId {
    /// Return a mutable reference to the instruction at `insn_id` (after resolving via
    /// union-find). Assumes the operands are resolved through union-find already. Use
    /// [`Function::resolve`] to resolve operands before calling this.
    pub fn insn_mut(self, fun: &mut Function) -> &mut Insn {
        &mut fun.insns[self.0]
    }

    /// Return a reference to the instruction at `insn_id` (after resolving via union-find).
    /// Assumes the operands are resolved through union-find already. Use [`Function::resolve`] to
    /// resolve operands before calling this.
    pub fn insn(self, fun: &Function) -> &Insn {
        &fun.insns[self.0]
    }
}

/// A [`Function`], which is analogous to a Ruby ISeq, is a control-flow graph of [`Block`]s
/// containing instructions.
#[derive(Debug)]
pub struct Function {
    // ISEQ this function refers to
    iseq: *const rb_iseq_t,
    /// Whether previously, a function for this ISEQ was invalidated due to
    /// singleton class creation (violation of NoSingletonClass invariant).
    was_invalidated_for_singleton_class_creation: bool,
    /// Whether `self` is guaranteed to be a heap (non-immediate) object. When set,
    /// the `self`-producing instructions (`LoadSelf` and the `SelfParam` `LoadArg`)
    /// are typed `HeapBasicObject` instead of `BasicObject`. Sourced from
    /// `IseqPayload::self_is_heap_object`.
    self_is_heap_object: bool,
    /// Controls code generation strategy for optimization passes.
    policy: CompilePolicy,
    /// The types for the parameters of this function. They are copied to the type
    /// of entry block params after infer_types() fills Empty to all insn_types.
    param_types: Vec<Type>,

    insns: Vec<Insn>,
    union_find: std::cell::RefCell<UnionFind<InsnId>>,
    insn_types: Vec<Type>,
    blocks: Vec<Block>,
    /// Maps each runtime counter instruction to the send that emitted it.
    /// Remove them before retrying a send that stayed dynamic.
    send_counters: HashMap<InsnId, InsnId>,
    /// Superblock that targets all entry blocks. The sole root for RPO/dominator computation.
    pub entries_block: BlockId,
    /// Entry block for the interpreter
    entry_block: BlockId,
    /// Entry block for JIT-to-JIT calls. Length will be `opt_num+1`, for callers
    /// fulfilling `(0..=opt_num)` optional parameters.
    jit_entry_blocks: Vec<BlockId>,
    profiles: Option<ProfileOracle>,
    /// Rough estimate for the number of (actually executable) instructions in the function. Does
    /// not count Snapshot, PatchPoint, etc.
    /// Currently updated by `infer_types` as a heuristic but that is not a guarantee.
    num_instructions: usize,
    /// Inlined frames, keyed by the caller Snapshot that FrameStates in the frame point to.
    /// See inlined_local_frame.
    inlined_frames: HashMap<InsnId, InlinedFrame>,
    /// `self` of inlined method and block frames, keyed by the caller Snapshot that FrameStates
    /// in the frame point to: the receiver of a method or the captured self of a block
    inline_frame_selfs: HashMap<InsnId, InsnId>,
    /// Inlined method frames whose method entry's cref has no refinements, by caller Snapshot
    unrefined_inline_method_frames: HashSet<InsnId>,
    /// The number of tiny callees inlined past the inlining budget. See [`TINY_INLINE_MAX_CALLEE_SIZE`].
    tiny_inlines_past_budget: usize,
    /// Per-call-site caches of the last receiver classes found to resolve to the method entry
    /// that `try_send_direct_on_method_entry` checks for. The compiled code refers to them,
    /// so codegen hands them over to the [`crate::payload::IseqVersion`], which marks them.
    pub klass_caches: std::cell::RefCell<Vec<Box<KlassCache>>>,
    /// `send`s, as (ISEQ, insn_idx), after which this function checks if the callee returned
    /// Qundef for a non-local `return` caught by rb_zjit_ccall_catching_throw(). A C method call
    /// for them may let the helper catch a `return`. See [`cfunc_call_catches_return`].
    catch_return_sites: HashSet<(IseqPtr, u32)>,
}

/// Number of receiver classes that a method entry check caches per call site, enough for the
/// Relation subclasses of the models of a Rails app. They fill four cache lines. Keep it in sync
/// with ZJIT_KLASS_CACHE_SIZE in zjit.c.
pub const KLASS_CACHE_SIZE: usize = 32;

/// JIT code checks the [`KlassCache`] entry `((klass >> KLASS_CACHE_INDEX_SHIFT1) ^ (klass >>
/// KLASS_CACHE_INDEX_SHIFT2)) % KLASS_CACHE_SIZE` for the class `klass`, a hash of the address of
/// the class. rb_zjit_cached_cme() checks the other entries and moves the class to this entry.
/// Keep it in sync with zjit_klass_cache_index() in zjit.c.
pub const KLASS_CACHE_INDEX_SHIFT1: u64 = 5;
pub const KLASS_CACHE_INDEX_SHIFT2: u64 = 10;

/// A per-call-site cache of the receiver classes found to resolve to a method entry. JIT code
/// checks the entry that the receiver's class hashes to. Unused entries are Qfalse.
#[derive(Debug)]
#[repr(C, align(64))]
pub struct KlassCache(pub [VALUE; KLASS_CACHE_SIZE]);

/// The kind of a value an ISEQ returns
enum IseqReturn {
    Value(VALUE),
    LocalVariable(u32),
    Receiver,
    // Builtin descriptor and return type
    InvokeLeafBuiltin(*const rb_builtin_function, Type),
}

/// Arguments and metadata prepared for lowering an ISEQ call to `SendDirect`.
struct SendDirectArgs {
    state: InsnId,
    args: Vec<InsnId>,
    jit_entry_idx: u16,
}

/// Caller Arguments as they appear on the original Send instruction.
struct CallerArguments<'a> {
    /// Argument values in the order stored by the original Send.
    original: &'a [InsnId],
    /// Call-site flags from the Send's callinfo.
    flags: u32,
    /// Symbols of the explicit keywords, empty when the caller has no keywords.
    keywords: Vec<VALUE>,
    /// Number of explicit keyword values at the end of `original`.
    kwarg_count: usize,
    /// Index of the caller splat array, when VM_CALL_ARGS_SPLAT is set.
    splat_arg_idx: Option<usize>,
    /// A caller `**hash`, removed from `original`, that becomes the callee's `**kwrest` as is or,
    /// when `dup` is set, copied.
    kwrest_hash: Option<KwrestHash>,
}

#[derive(Clone, Copy)]
struct KwrestHash {
    hash: InsnId,
    dup: bool,
}

impl<'a> CallerArguments<'a> {
    /// Decode callinfo metadata and locate the splat in the original Send arguments.
    /// Do this once per Send so builds for different splat lengths share the same layout.
    fn new(original: &'a [InsnId], ci: *const rb_callinfo) -> Self {
        let flags = unsafe { rb_vm_ci_flag(ci) };
        let keywords = ci_keywords(ci);
        let kwarg_count = keywords.len();
        let splat_arg_idx = if flags & VM_CALL_ARGS_SPLAT != 0 {
            // The splat array is the final positional operand, before explicit keyword values.
            Some(original.len() - kwarg_count - 1)
        } else {
            None
        };

        Self { original, flags, keywords, kwarg_count, splat_arg_idx, kwrest_hash: None }
    }
}

/// Symbols of the explicit keywords of a callinfo
fn ci_keywords(ci: *const rb_callinfo) -> Vec<VALUE> {
    let kwarg = unsafe { rb_vm_ci_kwarg(ci) };
    if kwarg.is_null() {
        return vec![];
    }
    let len = unsafe { get_cikw_keyword_len(kwarg) };
    (0..len).map(|i| unsafe { get_cikw_keywords_idx(kwarg, i) }).collect()
}

/// Caller splat expansion selected for one SendDirect path.
#[derive(Clone, Copy)]
struct CallerSplat {
    /// Index of the splat array in the original Send argument vector.
    arg_idx: usize,
    /// HIR value that produces the splat array at runtime.
    array: InsnId,
    /// Profiled array length handled by this path.
    length: SplatLength,
}

/// One SendDirect argument before its HIR value is materialized.
enum SendDirectArg {
    /// A HIR value already present in the original Send argument vector.
    Existing(InsnId),
    /// An element to load from the caller splat array on the selected path.
    SplatElement {
        /// HIR value that produces the splat array.
        array: InsnId,
        /// Zero-based index of the element to load.
        index: SplatLength,
    },
    /// A Ruby value to materialize as a Const instruction on the selected path.
    Constant(VALUE),
    /// Explicit caller keywords to materialize as one positional Hash.
    KeywordHash(Vec<SendDirectArg>),
    /// Values to materialize as the Array passed to a callee rest parameter.
    RestArray(Vec<SendDirectArg>),
    /// A Hash to copy with rb_hash_dup() on the selected path.
    HashDup(InsnId),
}

/// Side-effect-free SendDirect argument setup before HIR emission.
struct SendDirectCall {
    /// Argument slots in the shape expected by SendDirect.
    args: Vec<SendDirectArg>,
    /// Optional positional entry selected from the caller's argument count.
    jit_entry_idx: u16,
}

/// Why a SendDirect call could not be built, including feature counters that
/// should only be recorded when the caller keeps the dynamic fallback.
struct SendDirectFailure {
    reason: SendFallbackReason,
    counters: Vec<Counter>,
}

/// Call context in which SendDirect argument planning failed.
enum SendDirectFallbackContext {
    Send,
    Super,
}

impl SendDirectFailure {
    fn new(reason: SendFallbackReason) -> Self {
        Self { reason, counters: vec![] }
    }

    fn with_counters(reason: SendFallbackReason, counters: Vec<Counter>) -> Self {
        Self { reason, counters }
    }

    fn record(
        &self,
        function: &mut Function,
        block: BlockId,
        send_insn: InsnId,
        context: SendDirectFallbackContext,
    ) {
        for &counter in &self.counters {
            function.count_send(block, send_insn, counter);
        }
        let context_counter = match context {
            SendDirectFallbackContext::Send => Counter::send_direct_fallback_context_send,
            SendDirectFallbackContext::Super => Counter::send_direct_fallback_context_super,
        };
        function.count_send(block, send_insn, context_counter);
        function.set_dynamic_send_reason(send_insn, self.reason);
    }
}

unsafe extern "C" {
    fn rb_simple_iseq_p(iseq: IseqPtr) -> bool;
}

/// Return the ISEQ's return value if it consists of one simple instruction and leave.
fn iseq_get_return_value(iseq: IseqPtr, captured_opnd: Option<InsnId>, ci_flags: u32) -> Option<IseqReturn> {
    // Expect only two instructions and one possible operand
    // NOTE: If an ISEQ has an optional keyword parameter with a default value that requires
    // computation, the ISEQ will always have more than two instructions and won't be inlined.

    // Get the first two instructions
    let first_insn = iseq_opcode_at_idx(iseq, 0);
    let second_insn = iseq_opcode_at_idx(iseq, insn_len(first_insn as usize));

    // Extract the return value if known
    if second_insn != YARVINSN_leave {
        return None;
    }
    // Make sure the leave is the final instruction. Otherwise this is a
    // non-trivial ISEQ that should go through the general inliner.
    let iseq_size = unsafe { get_iseq_encoded_size(iseq) };
    if insn_len(first_insn as usize) + insn_len(second_insn as usize) != iseq_size {
        return None;
    }
    match first_insn {
        YARVINSN_getlocal_WC_0  => {
            // Accept only cases where only positional arguments are used by both the callee and the caller.
            // Keyword arguments may be specified by the callee or the caller but not used.
            if captured_opnd.is_some()
                // Equivalent to `VM_CALL_ARGS_SIMPLE - VM_CALL_KWARG - has_block_iseq`
                || ci_flags & (
                      VM_CALL_ARGS_SPLAT
                    | VM_CALL_KW_SPLAT
                    | VM_CALL_ARGS_BLOCKARG
                    | VM_CALL_FORWARDING
                ) != 0
                 {
                return None;
            }

            let ep_offset = unsafe { *rb_iseq_pc_at_idx(iseq, 1) }.as_u32();
            let local_idx = ep_offset_to_local_idx(iseq, ep_offset);

            // Only inline if the local is a parameter (not a method-defined local) as we are indexing args.
            let param_size = unsafe { rb_get_iseq_body_param_size(iseq) } as usize;
            if local_idx >= param_size {
                return None;
            }

            if unsafe { rb_simple_iseq_p(iseq) } {
                return Some(IseqReturn::LocalVariable(local_idx.try_into().unwrap()));
            }

            // TODO(max): Support only_kwparam case where the local_idx is a positional parameter

            None
        }
        YARVINSN_putnil => Some(IseqReturn::Value(Qnil)),
        YARVINSN_putobject => Some(IseqReturn::Value(unsafe { *rb_iseq_pc_at_idx(iseq, 1) })),
        YARVINSN_putobject_INT2FIX_0_ => Some(IseqReturn::Value(VALUE::fixnum_from_usize(0))),
        YARVINSN_putobject_INT2FIX_1_ => Some(IseqReturn::Value(VALUE::fixnum_from_usize(1))),
        // We don't support invokeblock for now. Such ISEQs are likely not used by blocks anyway.
        YARVINSN_putself if captured_opnd.is_none() => Some(IseqReturn::Receiver),
        YARVINSN_opt_invokebuiltin_delegate_leave => {
            let pc = unsafe { rb_iseq_pc_at_idx(iseq, 0) };
            let bf: *const rb_builtin_function = get_arg(pc, 0).as_ptr();
            let argc = unsafe { (*bf).argc } as usize;
            if argc != 0 { return None; }
            let builtin_attrs = unsafe { rb_jit_iseq_builtin_attrs(iseq) };
            let leaf = builtin_attrs & BUILTIN_ATTR_LEAF != 0;
            if !leaf { return None; }
            // Check if this builtin is annotated
            let return_type = ZJITState::get_method_annotations()
                .get_builtin_return_type(bf);
            Some(IseqReturn::InvokeLeafBuiltin(bf, return_type))
        }
        _ => None,
    }
}

/// True if the `invokeblock` call flags permit dispatching the block directly, either to an
/// ISEQ block or to an ifunc block with `rb_vm_yield_with_cfunc`. Both take only positional
/// arguments. `VM_CALL_ARGS_BLOCKARG` never appears with `yield` since it's a syntax error.
fn can_direct_invoke_block(flags: u32) -> bool {
    (flags & (VM_CALL_ARGS_SPLAT | VM_CALL_KW_SPLAT | VM_CALL_KWARG | VM_CALL_ARGS_BLOCKARG)) == 0
}

/// Return true if `iseq` passes a literal block that may do a non-local `return`.
fn iseq_has_literal_block_with_return(iseq: IseqPtr) -> bool {
    use crate::codegen::iseq_any_insn;
    iseq_any_insn(iseq, |pc, opcode| opcode == YARVINSN_send && {
        let block_iseq: IseqPtr = unsafe { *pc.add(2) }.as_iseq();
        !block_iseq.is_null() && iseq_any_insn(block_iseq, |pc, opcode| opcode == YARVINSN_throw && {
            let throw_state = unsafe { *pc.add(1) }.as_u32();
            throw_state & VM_THROW_STATE_MASK == RUBY_TAG_RETURN && throw_state & VM_THROW_NO_ESCAPE_FLAG == 0
        })
    })
}

/// Return true if `iseq` or a literal block in it, at any depth, has a `yield`.
fn iseq_or_blocks_may_yield(iseq: IseqPtr) -> bool {
    crate::codegen::iseq_any_insn(iseq, |pc, opcode| opcode == YARVINSN_invokeblock || (opcode == YARVINSN_send && {
        let block_iseq: IseqPtr = unsafe { *pc.add(2) }.as_iseq();
        !block_iseq.is_null() && iseq_or_blocks_may_yield(block_iseq)
    }))
}

/// Return true if `block_iseq` has a `throw` of `tag` that may escape the block, also in its
/// nested literal blocks if `nested`.
fn block_iseq_may_throw_tag(block_iseq: IseqPtr, tag: ruby_tag_type, nested: bool) -> bool {
    let encoded_size = unsafe { rb_iseq_encoded_size(block_iseq) };
    let mut insn_idx: u32 = 0;
    while insn_idx < encoded_size {
        let pc = unsafe { rb_iseq_pc_at_idx(block_iseq, insn_idx) };
        let opcode = unsafe { rb_iseq_bare_opcode_at_pc(block_iseq, pc) } as u32;
        if opcode == YARVINSN_throw {
            let throw_state = unsafe { *pc.add(1) }.as_u32();
            if throw_state & VM_THROW_STATE_MASK == tag && throw_state & VM_THROW_NO_ESCAPE_FLAG == 0 {
                return true;
            }
        } else if nested && (opcode == YARVINSN_send || opcode == YARVINSN_invokesuper) {
            let nested_iseq: IseqPtr = unsafe { *pc.add(2) }.as_iseq();
            if !nested_iseq.is_null() && block_iseq_may_throw_tag(nested_iseq, tag, nested) {
                return true;
            }
        }
        insn_idx += insn_len(opcode as usize);
    }
    false
}

/// Return true if a C method called with the literal block `block_iseq` by the `send` at
/// `insn_idx` of the method `iseq` should catch a non-local `return` from the block that returns
/// from `iseq`'s frame. See rb_zjit_ccall_catching_throw(). The `return` must not run an ensure
/// clause of `iseq`, which vm_exec_handle_exception() would run.
pub(crate) fn cfunc_call_catches_return(iseq: IseqPtr, insn_idx: u32, block_iseq: IseqPtr) -> bool {
    let epc = insn_idx + insn_len(YARVINSN_send as usize);
    let is_method = unsafe { rb_get_iseq_body_type(iseq) } == ISEQ_TYPE_METHOD;
    is_method
        && unsafe { rb_get_iseq_body_parent_iseq(block_iseq) } == iseq
        && block_iseq_may_throw_tag(block_iseq, RUBY_TAG_RETURN, true)
        && !unsafe { rb_zjit_iseq_ensure_covers_p(iseq, epc) }
}

/// Return true if a C method called with the literal block `block_iseq` by the `send` at
/// `insn_idx` of `iseq` should catch a `break` from the block, which makes the call return the
/// value of the `break`. See rb_zjit_ccall_catching_throw().
pub(crate) fn cfunc_call_catches_break(iseq: IseqPtr, insn_idx: u32, block_iseq: IseqPtr) -> bool {
    let epc = insn_idx + insn_len(YARVINSN_send as usize);
    block_iseq_may_throw_tag(block_iseq, RUBY_TAG_BREAK, false)
        && unsafe { rb_zjit_iseq_break_lands_p(iseq, block_iseq, epc) }
}

/// True if `yield` with `argc` positional args to the simple block `iseq` splats its only
/// argument into the block's lead parameters when it's an Array, e.g. `|key, value|` or `|a,|`.
/// A `for` loop's block has one hidden lead parameter without `has_lead`, so it's not splatted.
/// See `vm_callee_setup_block_arg`.
fn block_arg0_splat_p(iseq: IseqPtr, argc: usize) -> bool {
    argc == 1
        && unsafe { rb_get_iseq_flags_has_lead(iseq) }
        && !unsafe { rb_get_iseq_flags_ambiguous_param0(iseq) }
}

/// Ok if `yield` with `argc` positional args can dispatch by inlining the block ISEQ
/// frame. The block must take the simple callee-setup path (`rb_simple_iseq_p`)
/// with an exact arity match or an arg0 auto-splat, and contain no `throw` (break /
/// non-local return) unless `allow_throw`. Anything else falls back to the generic
/// `invokeblock` dispatch, with the returned reason attached to the fallback instruction.
fn can_direct_invoke_block_iseq(iseq: IseqPtr, argc: usize, allow_throw: bool) -> Result<(), SendFallbackReason> {
    if !unsafe { rb_simple_iseq_p(iseq) } {
        return Err(InvokeBlockNotSpecialized);
    }
    let lead_num = unsafe { rb_get_iseq_body_param_lead_num(iseq) } as usize;
    if argc != lead_num && !block_arg0_splat_p(iseq, argc) {
        return Err(InvokeBlockNotSpecialized);
    }
    if !allow_throw && crate::codegen::block_iseq_may_throw(iseq) {
        return Err(InvokeBlockNotSpecialized);
    }
    Ok(())
}

fn symbol_to_proc_is_basic() -> bool {
    unsafe {
        rb_method_basic_definition_p(rb_cSymbol, ID!(to_proc)) != 0
            && rb_zjit_cme_is_cfunc(rb_callable_method_entry(rb_cSymbol, ID!(to_proc)), rb_sym_to_proc as _)
    }
}

impl Function {
    fn new(iseq: *const rb_iseq_t) -> Function {
        Function {
            iseq,
            was_invalidated_for_singleton_class_creation: false,
            self_is_heap_object: false,
            policy: CompilePolicy::new(iseq),
            insns: vec![],
            insn_types: vec![],
            union_find: UnionFind::new().into(),
            blocks: vec![Block::default(), Block::default()],
            send_counters: HashMap::default(),
            entries_block: BlockId(0),
            entry_block: BlockId(1),
            jit_entry_blocks: vec![],
            param_types: vec![],
            profiles: None,
            num_instructions: 0,
            inlined_frames: HashMap::default(),
            inline_frame_selfs: HashMap::default(),
            unrefined_inline_method_frames: HashSet::default(),
            tiny_inlines_past_budget: 0,
            klass_caches: Default::default(),
            catch_return_sites: HashSet::default(),
        }
    }

    /// The return type of a C method call, or a send that may become one: it may also return
    /// Qundef for a non-local `return` that rb_zjit_ccall_catching_throw() caught. See
    /// [`Function::catches_return_at`].
    fn cfunc_call_return_type(&self, return_type: Type, block: Option<BlockHandler>, state: InsnId) -> Type {
        if matches!(block, Some(BlockHandler::BlockIseq(_))) {
            let state = self.frame_state(state);
            if self.catches_return_at(state.iseq, state.insn_idx() as u32) {
                return return_type.union(types::Undef);
            }
        }
        return_type
    }

    /// Whether the code after the `send` at `insn_idx` of `iseq` handles a non-local `return`
    /// caught by rb_zjit_ccall_catching_throw(). See [`Function::catch_return_sites`].
    pub fn catches_return_at(&self, iseq: IseqPtr, insn_idx: u32) -> bool {
        self.catch_return_sites.contains(&(iseq, insn_idx))
    }

    pub fn iseq(&self) -> *const rb_iseq_t {
        self.iseq
    }

    /// Whether this compile treats the ISEQ as lukewarm. See [`CompilePolicy::lukewarm`].
    pub fn is_lukewarm(&self) -> bool {
        self.policy.lukewarm
    }

    // Add an instruction to the function without adding it to any block
    fn new_insn(&mut self, insn: Insn) -> InsnId {
        let id = InsnId::from(self.insns.len());
        if insn.has_output() {
            self.insn_types.push(types::Any);
        } else {
            self.insn_types.push(types::Empty);
        }
        self.insns.push(insn);
        id
    }

    // Add an instruction to an SSA block
    pub fn push_insn(&mut self, block: BlockId, insn: Insn) -> InsnId {
        let is_param = matches!(insn, Insn::Param);
        let id = self.new_insn(insn);
        if is_param {
            self.blocks[block].params.push(id);
        } else {
            self.blocks[block].insns.push(id);
        }
        id
    }

    pub fn write_barrier(&mut self, block: BlockId, recv: InsnId, val: InsnId) {
        if !self.is_a(val, types::Immediate) {
            self.push_insn(block, Insn::WriteBarrier { recv, val });
        }
    }

    pub fn prepend_insn(&mut self, block: BlockId, insn: Insn) -> InsnId {
        assert!(!matches!(insn, Insn::Param), "Cannot prepend a Param instruction");
        let id = self.new_insn(insn);
        self.blocks[block].insns.insert(0, id);
        id
    }

    pub fn push_comment(&mut self, block: BlockId, message: String) -> InsnId {
        self.push_insn(block, Insn::Comment { message })
    }

    pub fn load_pc(&mut self, block: BlockId) -> InsnId {
        self.push_insn(block, Insn::LoadPC)
    }

    pub fn load_ec(&mut self, block: BlockId) -> InsnId {
        self.push_insn(block, Insn::LoadEC)
    }

    pub fn load_sp(&mut self, block: BlockId) -> InsnId {
        self.push_insn(block, Insn::LoadSP)
    }

    pub fn load_self(&mut self, block: BlockId) -> InsnId {
        self.push_insn(block, Insn::LoadSelf)
    }

    pub fn get_ep(&mut self, block: BlockId, level: u32) -> InsnId {
        self.push_insn(block, Insn::GetEP { level })
    }

    pub fn load_field(&mut self, block: BlockId, recv: InsnId, id: FieldName, offset: i32, return_type: Type) -> InsnId {
        let num_bits = return_type.num_bits();
        self.push_insn(block, Insn::LoadField { recv, id, offset, return_type, num_bits })
    }

    pub fn load_string_length(&mut self, block: BlockId, str: InsnId) -> InsnId {
        self.load_field(block, str, FieldName::len, RUBY_OFFSET_RSTRING_LEN, types::CInt64)
    }

    /// Load `captured->code.iseq` from a `struct rb_captured_block *`.
    fn load_captured_code_iseq(&mut self, block: BlockId, captured: InsnId) -> InsnId {
        let offset: i32 = std::mem::offset_of!(rb_captured_block, code).try_into().unwrap();
        self.load_field(block, captured, FieldName::code_iseq, offset, types::Iseq)
    }

    /// Untag an ISEQ block handler into its `struct rb_captured_block *`:
    /// captured = block_handler & ~0x3
    fn untag_block_handler(&mut self, block: BlockId, block_handler: InsnId) -> InsnId {
        let untag_mask = self.push_insn(block, Insn::Const { val: Const::CInt64(!0x3) });
        self.push_insn(block, Insn::IntAnd { left: block_handler, right: untag_mask })
    }

    /// Dispatch `yield` to a known ISEQ block without guarding tag or ISEQ. When the enclosing method is
    /// inlined and the caller passed a literal block, [`Insn::PushInlineFrame`] wrote that exact
    /// block into this frame's EP from a compile-time constant, so both guards are unnecessary.
    /// An EP escape replaces that block with a Proc, which the caller covers with a NoEPEscape patch point.
    fn push_invoke_block_iseq_direct(&mut self, block: BlockId, block_iseq: IseqPtr, level: u32, args: Vec<InsnId>, state: InsnId) -> InsnId {
        let ep = self.get_ep(block, level);
        let block_handler = self.load_ep_env_field(block, ep, FieldName::VM_ENV_DATA_INDEX_SPECVAL, VM_ENV_DATA_INDEX_SPECVAL, types::CInt64);
        let captured = self.untag_block_handler(block, block_handler);
        let stack_argc = args.len();
        let args = self.setup_block_args(block, block_iseq, args, state);
        self.push_insn(block, Insn::InvokeBlockIseqDirect { iseq: block_iseq, captured, args, stack_argc, state })
    }

    /// Set up the arguments of a `yield` to the simple block `block_iseq` for its lead parameters.
    /// Like `vm_callee_setup_block_arg`, a sole Array argument is splatted, e.g. each pair yielded
    /// to `|key, value|`, padding missing elements with nil and dropping extra ones.
    fn setup_block_args(&mut self, block: BlockId, block_iseq: IseqPtr, args: Vec<InsnId>, state: InsnId) -> Vec<InsnId> {
        if !block_arg0_splat_p(block_iseq, args.len()) {
            return args;
        }
        let arg0 = args[0];
        // While building HIR, types are not inferred yet, but e.g. a literal's type is known.
        // A block param's type is not known until infer_types().
        let arg0_type = if matches!(self.insns[arg0], Insn::Param) {
            self.type_of(arg0)
        } else {
            self.type_of(arg0).intersection(self.infer_type(arg0))
        };
        let array = if arg0_type.is_subtype(types::Array) {
            arg0
        } else if !self.policy.no_side_exits && arg0_type.could_be(types::Array) {
            // A non-Array would be converted with `to_ary`. Leave that rare case to the interpreter.
            self.push_insn(block, Insn::GuardType { val: arg0, guard_type: types::Array, state, recompile: Some(Recompile) })
        } else {
            // Like vm_callee_setup_block_arg_arg0_check: `to_ary` if defined, otherwise the
            // argument is passed as is, which is the first element of `[arg0]`.
            self.push_insn(block, Insn::ExpandArrayToAry { val: arg0, state })
        };
        let length = self.push_insn(block, Insn::ArrayLength { array });
        let lead_num = unsafe { rb_get_iseq_body_param_lead_num(block_iseq) } as i64;
        (0..lead_num).map(|i| {
            let index = self.push_insn(block, Insn::Const { val: Const::CInt64(i) });
            self.push_insn(block, Insn::ArrayArefChecked { array, index, length })
        }).collect()
    }

    /// Dispatch `yield` to the profiled ISEQ blocks. If `monomorphic_iseq`, it guards on a single ISEQ
    /// and side-exit if it doesn't match. Otherwise, it also generates an ifunc handler and a fallback.
    fn dispatch_invoke_block_iseqs(
        &mut self,
        iseqs: &[IseqPtr],
        monomorphic_iseq: bool,
        block: BlockId,
        insn_idx: u32,
        level: u32,
        cd: *const rb_call_data,
        flags: u32,
        args: Vec<InsnId>,
        state: InsnId,
    ) -> (BlockId, InsnId) {
        assert!(!iseqs.is_empty());
        let ep = self.get_ep(block, level);
        let block_handler = self.load_ep_env_field(block, ep, FieldName::VM_ENV_DATA_INDEX_SPECVAL, VM_ENV_DATA_INDEX_SPECVAL, types::CInt64);

        // The handler must be an ISEQ block: VM_BH_ISEQ_BLOCK_P is `& 0x3 == 0x1`.
        let tag_mask = self.push_insn(block, Insn::Const { val: Const::CInt64(0x3) });
        let tag = self.push_insn(block, Insn::IntAnd { left: block_handler, right: tag_mask });

        // Monomorphic: guard the tag and the ISEQ, then invoke directly in-place.
        // No need for new HIR blocks.
        if iseqs.len() == 1 && monomorphic_iseq && !self.policy.no_side_exits {
            let block_iseq = iseqs[0];
            self.push_insn(block, Insn::GuardBitEquals { val: tag, expected: Const::CInt64(0x1), reason: Box::new(SideExitReason::InvokeBlockHandlerNotIseq), state, recompile: Some(Recompile) });
            let captured = self.untag_block_handler(block, block_handler);

            // Guard captured->code.iseq is the profiled block iseq. The ISEQ is a GC object that
            // can be moved by compaction, so bake it in as a `Const::Value` rather than a raw
            // `Const::CPtr` to let the GC mark it and update the pointer embedded in JIT code.
            let captured_iseq = self.load_captured_code_iseq(block, captured);
            self.push_insn(block, Insn::GuardBitEquals { val: captured_iseq, expected: Const::Value(VALUE::from(block_iseq)), reason: Box::new(SideExitReason::InvokeBlockIseqChanged), state, recompile: Some(Recompile) });

            let stack_argc = args.len();
            let args = self.setup_block_args(block, block_iseq, args, state);
            let result = self.push_insn(block, Insn::InvokeBlockIseqDirect { iseq: block_iseq, captured, args, stack_argc, state });
            return (block, result);
        }

        // Otherwise, compare the handler against each candidate and use the fallback if missed.
        let join_block = self.new_block(insn_idx);
        let join_param = self.push_insn(join_block, Insn::Param);
        let dispatch_block = self.new_block(insn_idx);
        let fallback_block = self.new_block(insn_idx);

        let iseq_tag = self.push_insn(block, Insn::Const { val: Const::CInt64(0x1) });
        let tag_matches = self.push_insn(block, Insn::IsBitEqual { left: tag, right: iseq_tag });
        self.push_insn(block, Insn::CondBranch {
            val: tag_matches,
            if_true: BranchEdge { target: dispatch_block, args: vec![] },
            if_false: BranchEdge { target: fallback_block, args: vec![] },
        });

        let captured = self.untag_block_handler(dispatch_block, block_handler);
        let captured_iseq = self.load_captured_code_iseq(dispatch_block, captured);

        let mut compare_block = dispatch_block;
        for &block_iseq in iseqs {
            // Use `Const::Value` so that the GC updates the ISEQ pointer on compaction. See above.
            let expected = self.push_insn(compare_block, Insn::Const { val: Const::Value(VALUE::from(block_iseq)) });
            let iseq_matches = self.push_insn(compare_block, Insn::IsBitEqual { left: captured_iseq, right: expected });
            let direct_block = self.new_block(insn_idx);
            let miss_block = self.new_block(insn_idx);
            self.push_insn(compare_block, Insn::CondBranch {
                val: iseq_matches,
                if_true: BranchEdge { target: direct_block, args: vec![] },
                if_false: BranchEdge { target: miss_block, args: vec![] },
            });
            let direct_args = self.setup_block_args(direct_block, block_iseq, args.clone(), state);
            let direct_result = self.push_insn(direct_block, Insn::InvokeBlockIseqDirect { iseq: block_iseq, captured, args: direct_args, stack_argc: args.len(), state });
            self.push_insn(direct_block, Insn::Jump(BranchEdge { target: join_block, args: vec![direct_result] }));
            compare_block = miss_block;
        }
        self.push_insn(compare_block, Insn::Jump(BranchEdge { target: fallback_block, args: vec![] }));

        let (fallback_block, fallback_result) = self.dispatch_invoke_block_fallback(
            fallback_block, insn_idx, level, Some((block_handler, tag)), cd, flags, args, state, InvokeBlockPolymorphicMiss,
        );
        self.push_insn(fallback_block, Insn::Jump(BranchEdge { target: join_block, args: vec![fallback_result] }));

        (join_block, join_param)
    }

    /// Dispatch IFUNC handler or generic fallback for `yield`, depending on the block handler tag.
    fn dispatch_invoke_block_fallback(
        &mut self,
        block: BlockId,
        insn_idx: u32,
        level: u32,
        loaded_block_handler: Option<(InsnId, InsnId)>,
        cd: *const rb_call_data,
        flags: u32,
        args: Vec<InsnId>,
        state: InsnId,
        reason: SendFallbackReason,
    ) -> (BlockId, InsnId) {
        if !can_direct_invoke_block(flags) {
            let result = self.push_insn(block, Insn::InvokeBlock { cd, args, state, reason });
            return (block, result);
        }

        // Load the block handler from the current frame's LEP.
        let (block_handler, tag_bits) = loaded_block_handler.unwrap_or_else(|| {
            let lep = self.get_ep(block, level);
            let block_handler = self.load_ep_env_field(block, lep, FieldName::VM_ENV_DATA_INDEX_SPECVAL, VM_ENV_DATA_INDEX_SPECVAL, types::CInt64);
            let tag_mask = self.push_insn(block, Insn::Const { val: Const::CInt64(0x3) });
            let tag_bits = self.push_insn(block, Insn::IntAnd { left: block_handler, right: tag_mask });
            (block_handler, tag_bits)
        });

        // Check the IFUNC tag: VM_BH_IFUNC_P is `& 0x3 == 0x3`
        let ifunc_tag = self.push_insn(block, Insn::Const { val: Const::CInt64(0x3) });
        let is_ifunc = self.push_insn(block, Insn::IsBitEqual { left: tag_bits, right: ifunc_tag });

        let join_block = self.new_block(insn_idx);
        let join_param = self.push_insn(join_block, Insn::Param);
        let ifunc_block = self.new_block(insn_idx);
        let generic_block = self.new_block(insn_idx);
        self.push_insn(block, Insn::CondBranch {
            val: is_ifunc,
            if_true: BranchEdge { target: ifunc_block, args: vec![] },
            if_false: BranchEdge { target: generic_block, args: vec![] },
        });

        let ifunc_result = self.push_insn(ifunc_block, Insn::InvokeBlockIfunc { cd, block_handler, args: args.clone(), state });
        self.push_insn(ifunc_block, Insn::Jump(BranchEdge { target: join_block, args: vec![ifunc_result] }));

        let generic_result = self.push_insn(generic_block, Insn::InvokeBlock { cd, args, state, reason });
        self.push_insn(generic_block, Insn::Jump(BranchEdge { target: join_block, args: vec![generic_result] }));

        (join_block, join_param)
    }

    // Add an instruction to an SSA block
    fn push_insn_id(&mut self, block: BlockId, insn_id: InsnId) -> InsnId {
        self.blocks[block].insns.push(insn_id);
        insn_id
    }

    /// Return the number of instructions
    pub fn num_insns(&self) -> usize {
        self.insns.len()
    }

    /// Return the deepest inlining nesting present in this function's frames.
    /// The top-level frame is depth 0, so a function that inlines nothing
    /// returns 0. Codegen uses this to size the per-function JITFrame slot
    /// region, which needs one slot per simultaneously live frame, i.e.
    /// `inlining_depth() + 1` slots. This is a measurement of what the function
    /// actually contains, not a configured limit.
    pub fn inlining_depth(&self) -> InlineDepth {
        self.insns.iter().filter_map(|insn| match insn {
            Insn::Snapshot { state } => Some(state.depth),
            _ => None,
        }).max().unwrap_or(0)
    }

    /// Return a resolved, freshly allocated FrameState at the given instruction index.
    pub fn frame_state(&self, insn_id: InsnId) -> FrameState {
        match self.find(insn_id) {
            Insn::Snapshot { state } => *state,
            insn => panic!("Unexpected non-Snapshot {insn} when looking up FrameState"),
        }
    }

    /// Return an unresolved FrameState reference at the given instruction index.
    pub fn frame_state_ref(&self, insn_id: InsnId) -> &FrameState {
        match self.find_ref(insn_id) {
            Insn::Snapshot { state } => state,
            insn => panic!("Unexpected non-Snapshot {insn} when looking up FrameState"),
        }
    }

    /// Return a FrameState's iseq at the given instruction index.
    pub fn frame_state_iseq(&self, insn_id: InsnId) -> *const rb_iseq_t {
        self.frame_state_ref(insn_id).iseq
    }

    /// Return a FrameState's interpreter instruction index.
    pub fn frame_state_insn_idx(&self, insn_id: InsnId) -> YarvInsnIdx {
        self.frame_state_ref(insn_id).insn_idx
    }

    /// Return the inlining depth recorded on the `Snapshot` at the given
    /// instruction index. This peeks the field directly so callers that only
    /// need the depth avoid cloning the whole `FrameState`, including its stack
    /// and locals, the way [`Function::frame_state`] does.
    fn frame_depth(&self, insn_id: InsnId) -> InlineDepth {
        let insn_id = self.union_find.borrow().find_const(insn_id);
        match &self.insns[insn_id] {
            Insn::Snapshot { state } => state.depth,
            insn => panic!("Unexpected non-Snapshot {insn} when looking up frame depth"),
        }
    }

    /// Return `self` of the frame that `state` belongs to. The top-level frame reads it from
    /// the CFP. An inlined frame's self is the one the inliner recorded when it pushed the frame.
    fn frame_self(&mut self, block: BlockId, state: InsnId) -> Option<InsnId> {
        match self.frame_state_ref(state).caller() {
            None => Some(self.load_self(block)),
            Some(caller) => self.inline_frame_selfs.get(&caller).copied(),
        }
    }

    /// Return whether the representative of `insn_id` is a `SendDirect` without
    /// cloning the instruction or resolving its operands.
    fn is_send_direct(&self, insn_id: InsnId) -> bool {
        matches!(self.find_ref(insn_id), Insn::SendDirect(..))
    }

    fn is_invoke_block_iseq_direct(&self, insn_id: InsnId) -> bool {
        matches!(self.find_ref(insn_id), Insn::InvokeBlockIseqDirect { .. })
    }

    fn new_block(&mut self, insn_idx: u32) -> BlockId {
        let id = BlockId::from(self.blocks.len());
        let block = Block {
            insn_idx,
            .. Block::default()
        };
        self.blocks.push(block);
        id
    }

    fn remove_block(&mut self, block_id: BlockId) {
        if BlockId::from(self.blocks.len() - 1) != block_id {
            panic!("Can only remove the last block");
        }
        self.blocks.pop();
    }

    /// Return an iterator over the successor blocks of `block`. NB: the iteration order is
    /// intentionally undefined and the same BlockId may be yielded multiple times.
    fn successors(&self, block: BlockId) -> impl Iterator<Item = BlockId> + '_ {
        // Read the terminator directly rather than through `find`, which clones the whole `Insn`.
        // `find` also resolves the id through union-find, but a terminator is never unioned: it
        // produces no value, and `make_equal_to` asserts `has_output()`. So the instruction stored
        // at this id is always the terminator itself, and reading it by reference matches what
        // `find` would return.
        let terminator = &self.insns[*self.blocks[block].insns.last().unwrap()];

        let (first, second, rest): (Option<BlockId>, Option<BlockId>, &[BlockId]) = match terminator {
            Insn::CondBranch { if_true, if_false, .. } => (Some(if_true.target), Some(if_false.target), &[]),
            Insn::CondBranchHasType(insn) => (Some(insn.if_true.target), Some(insn.if_false.target), &[]),
            Insn::CondBranchTest { if_true, if_false, .. } => (Some(if_true.target), Some(if_false.target), &[]),
            Insn::CondBranchFixnumCmp(insn) => (Some(insn.if_true.target), Some(insn.if_false.target), &[]),
            Insn::Jump(edge) => (Some(edge.target), None, &[]),
            Insn::Entries { targets } => (None, None, targets.as_slice()),

            // Terminators such as `Return`, `SideExit`, `Throw`, and
            // `Unreachable` have no successors. A block that does not end in a
            // terminator is malformed, but we still want to traverse a poorly
            // constructed CFG when debugging, so we treat it as having no
            // successors; the validation routines report the missing
            // terminator separately.
            _ => (None, None, &[]),
        };

        first.into_iter().chain(second).chain(rest.iter().copied())
    }

    /// Return a reference to the Block at the given index.
    pub fn block(&self, block_id: BlockId) -> &Block {
        &self.blocks[block_id]
    }

    /// Return a reference to the entry block.
    pub fn entry_block(&self) -> &Block {
        &self.blocks[self.entry_block]
    }

    /// Return the number of blocks
    pub fn num_blocks(&self) -> usize {
        self.blocks.len()
    }

    pub fn assume_single_ractor_mode(&mut self, block: BlockId, state: InsnId) -> bool {
        if unsafe { rb_jit_multi_ractor_p() } {
            false
        } else {
            self.push_insn(block, Insn::PatchPoint { invariant: Invariant::SingleRactorMode, state });
            true
        }
    }

    /// Assume that only the root box is active, so we can safely read from the prime classext.
    /// Returns true if safe to assume so and emits a PatchPoint.
    pub fn assume_root_box(&mut self, block: BlockId, state: InsnId) -> bool {
        if invariants::non_root_box_created() {
            false
        } else {
            self.push_insn(block, Insn::PatchPoint { invariant: Invariant::RootBoxOnly, state });
            true
        }
    }

    /// Assume that objects of a given class will have no singleton class.
    /// Returns true if safe to assume so and emits a PatchPoint.
    /// Returns false if we've already seen a singleton class for this class,
    /// to avoid an invalidation loop.
    pub fn assume_no_singleton_classes(&mut self, block: BlockId, klass: VALUE, state: InsnId) -> bool {
        if !klass.instance_can_have_singleton_class() {
            // This class can never have a singleton class, so no patchpoint needed.
            return true;
        }
        if klass.is_singleton_class() {
            // When a value has a singleton class, its effective class can't change anymore.
            // No patchpoint needed.
            return true;
        }
        if self.was_invalidated_for_singleton_class_creation && invariants::has_singleton_class_of(klass) {
            // A previous compilation of this ISEQ was invalidated for singleton class
            // creation. Avoid repeating the invalidation.
            return false;
        }
        self.push_insn(block, Insn::PatchPoint { invariant: Invariant::NoSingletonClass { klass }, state });
        true
    }

    /// Branch from `block` to the target of the literal equal to the Fixnum `key`, or to
    /// `else_block` if there is none, by binary search over `targets` sorted by literal.
    fn case_dispatch_binary_search(&mut self, block: BlockId, key: InsnId, targets: &[(VALUE, u32)], insn_idx_to_block: &HashMap<u32, BlockId>, else_block: BlockId, args: &[InsnId]) {
        let insn_idx = self.blocks[block].insn_idx;
        let edge = |target| BranchEdge { target, args: args.to_vec() };
        if let [(lit, target_idx)] = *targets {
            let lit = self.push_insn(block, Insn::Const { val: Const::Value(lit) });
            self.push_insn(block, Insn::CondBranchFixnumCmp(Box::new(CondBranchFixnumCmpData {
                op: FixnumCmpOp::Eq, left: key, right: lit,
                if_true: edge(insn_idx_to_block[&target_idx]), if_false: edge(else_block),
            })));
            return;
        }
        let (low, high) = targets.split_at(targets.len() / 2);
        let low_block = self.new_block(insn_idx);
        let high_block = self.new_block(insn_idx);
        let pivot = self.push_insn(block, Insn::Const { val: Const::Value(high[0].0) });
        self.push_insn(block, Insn::CondBranchFixnumCmp(Box::new(CondBranchFixnumCmpData {
            op: FixnumCmpOp::Lt, left: key, right: pivot,
            if_true: BranchEdge { target: low_block, args: vec![] },
            if_false: BranchEdge { target: high_block, args: vec![] },
        })));
        self.case_dispatch_binary_search(low_block, key, low, insn_idx_to_block, else_block, args);
        self.case_dispatch_binary_search(high_block, key, high, insn_idx_to_block, else_block, args);
    }

    pub fn assume_bop_not_redefined(&mut self, block: BlockId, klass: RedefinitionFlag, bop: ruby_basic_operators, state: InsnId) -> bool {
        if !unsafe { rb_BASIC_OP_UNREDEFINED_P(bop, klass) } {
            return false;
        }
        self.push_insn(block, Insn::PatchPoint { invariant: Invariant::BOPRedefined { klass, bop }, state });
        true
    }

    pub fn guard_bop_not_redefined(&mut self, block: BlockId, klass: RedefinitionFlag, bop: ruby_basic_operators, state: InsnId) -> bool {
        if self.assume_bop_not_redefined(block, klass, bop, state) {
            return true;
        }
        self.push_insn(block, Insn::SideExit { state, reason: Box::new(SideExitReason::PatchPoint(Invariant::BOPRedefined { klass, bop })), recompile: None });
        false
    }

    pub fn count(&mut self, block: BlockId, counter: Counter) {
        if get_option!(stats) {
            self.push_insn(block, Insn::IncrCounter(counter));
        }
    }

    fn count_send(&mut self, block: BlockId, send: InsnId, counter: Counter) {
        debug_assert!(self.insns[send].is_send());
        if get_option!(stats) {
            let counter = self.push_insn(block, Insn::IncrCounter(counter));
            self.send_counters.insert(counter, send);
        }
    }

    /// Do a shallow look up of the instruction ID in the union-find. Does inspect or rewrite any
    /// operands.
    pub fn find_id(&self, insn_id: InsnId) -> InsnId {
        self.union_find.borrow().find_const(insn_id)
    }

    /// Return a copy of the instruction where the instruction and its operands have been read from
    /// the union-find table (to find the current most-optimized version of this instruction). See
    /// [`UnionFind`] for more.
    ///
    /// This is _the_ function for reading [`Insn`]. Use frequently. Example:
    ///
    /// ```ignore
    /// match func.find(insn_id) {
    ///   IfTrue { val, target } if func.is_truthy(val) => {
    ///     let jump = self.new_insn(Insn::Jump(target));
    ///     func.make_equal_to(insn_id, jump);
    ///   }
    ///   _ => {}
    /// }
    /// ```
    ///
    /// You should prefer [`Function::resolve`] and [`ResolvedInsnId::insn`] when you want to read an
    /// instruction without cloning it.
    pub fn find(&self, insn_id: InsnId) -> Insn {
        macro_rules! find {
            ( $x:expr ) => {
                {
                    // TODO(max): Figure out why borrow_mut().find() causes `already borrowed:
                    // BorrowMutError`
                    self.union_find.borrow().find_const($x)
                }
            };
        }
        let insn_id = find!(insn_id);
        let mut result = self.insns[insn_id].clone();
        result.for_each_operand_mut(&mut |operand: &mut InsnId| {
            *operand = find!(*operand);
        });
        result
    }

    /// Return a reference to the instruction at `insn_id` (after resolving via union-find)
    /// without cloning it. Unlike [`ResolvedInsnId::insn`], this does not require the operands
    /// to have been resolved first, so the returned instruction's operands may be stale. Use it
    /// when the caller only inspects the opcode, or resolves the operands itself.
    pub fn find_ref(&self, insn_id: InsnId) -> &Insn {
        &self.insns[self.find_id(insn_id)]
    }

    /// Make the operands of the instruction at `find(insn_id)` point to the current representative
    /// of each operand.
    ///
    /// Meant to be used in tandem with [`ResolvedInsnId::insn`]. Example:
    ///
    /// ```ignore
    /// match func.resolve(insn_id).insn(func) {
    ///   ...
    /// }
    /// ```
    pub fn resolve(&mut self, insn_id: InsnId) -> ResolvedInsnId {
        let union_find = self.union_find.borrow();
        let insn_id = union_find.find_const(insn_id);
        self.insns[insn_id].for_each_operand_mut(&mut |operand: &mut InsnId| {
            *operand = union_find.find_const(*operand);
        });
        ResolvedInsnId(insn_id)
    }

    /// Update DynamicSendReason for the instruction at insn_id
    fn set_dynamic_send_reason(&mut self, insn_id: InsnId, dynamic_send_reason: SendFallbackReason) {
        use Insn::*;
        // Always set the reason: convert_no_profile_sends depends on it to identify
        // sends that should be converted to side exits for exit-based recompilation.
        match &mut self.insns[insn_id] {
            Send { reason, .. }
            | SendForward { reason, .. }
            | InvokeSuper { reason, .. }
            | InvokeSuperForward { reason, .. }
            | InvokeBlock { reason, .. }
            => {
                // Ignore the case where the instruction is intentionally a fallback for a
                // polymorphic send. We already know that case is a lost cause.
                if !matches!(*reason, SendFallbackReason::SendPolymorphicFallback | SendFallbackReason::SendMethodEntryMiss | SendFallbackReason::SendNameMiss) {
                    *reason = dynamic_send_reason;
                }
            }
            _ => unreachable!("unexpected instruction {} at {insn_id}", self.find(insn_id))
        }
    }

    /// Replace `insn` with the new instruction `replacement`, which will get appended to `insns`.
    fn make_equal_to(&mut self, insn: InsnId, replacement: InsnId) {
        assert!(self.insns[insn].has_output(),
                "Don't use make_equal_to for instruction with no output");
        assert!(self.insns[replacement].has_output(),
                "Can't replace instruction that has output with instruction that has no output");
        // Don't push it to the block
        self.union_find.borrow_mut().make_equal_to(insn, replacement);
    }

    pub fn type_of(&self, insn: InsnId) -> Type {
        assert!(self.insns[insn].has_output());
        self.insn_types[self.union_find.borrow_mut().find(insn)]
    }

    /// Check if the type of `insn` is a subtype of `ty`.
    pub fn is_a(&self, insn: InsnId, ty: Type) -> bool {
        self.type_of(insn).is_subtype(ty)
    }

    fn infer_type(&self, insn: InsnId) -> Type {
        assert!(self.insns[insn].has_output());
        match &self.insns[insn] {
            Insn::Param => unimplemented!("params should not be present in block.insns"),
            Insn::LoadArg { val_type, .. } => *val_type,
            Insn::SetGlobal { .. } | Insn::Jump(_) | Insn::Entries { .. } | Insn::EntryPoint { .. } | Insn::ResumeEntryPoint { .. }
            | Insn::Comment { .. }
            | Insn::CondBranch { .. } | Insn::CondBranchHasType { .. } | Insn::CondBranchTest { .. } | Insn::CondBranchFixnumCmp { .. }
            | Insn::Return { .. } | Insn::Throw { .. }
            | Insn::PatchPoint { .. } | Insn::SetIvar { .. } | Insn::SetClassVar { .. } | Insn::ArrayExtend { .. }
            | Insn::ArrayPush { .. } | Insn::SideExit { .. } | Insn::SetLocal { .. }
            | Insn::IncrCounter(_) | Insn::IncrCounterPtr { .. }
            | Insn::CheckInterrupts { .. } | Insn::BreakPoint | Insn::Unreachable
            | Insn::StoreField { .. } | Insn::WriteBarrier { .. } | Insn::HashAset { .. } | Insn::ArrayStore { .. }
            | Insn::PushInlineFrame { .. } | Insn::PopInlineFrame { .. } =>
                panic!("Cannot infer type of instruction with no output: {}. See Insn::has_output().", self.insns[insn]),
            Insn::Const { val: Const::Value(val) } => Type::from_value(*val),
            Insn::Const { val: Const::CBool(val) } => Type::from_cbool(*val),
            Insn::Const { val: Const::CInt8(val) } => Type::from_cint(types::CInt8, *val as i64),
            Insn::Const { val: Const::CInt16(val) } => Type::from_cint(types::CInt16, *val as i64),
            Insn::Const { val: Const::CInt32(val) } => Type::from_cint(types::CInt32, *val as i64),
            Insn::Const { val: Const::CInt64(val) } => Type::from_cint(types::CInt64, *val),
            Insn::Const { val: Const::CUInt8(val) } => Type::from_cint(types::CUInt8, *val as i64),
            Insn::Const { val: Const::CUInt16(val) } => Type::from_cint(types::CUInt16, *val as i64),
            Insn::Const { val: Const::CUInt32(val) } => Type::from_cint(types::CUInt32, *val as i64),
            Insn::Const { val: Const::CAttrIndex(val) } => Type::from_cint(types::CAttrIndex, *val as i64),
            Insn::Const { val: Const::CShape(val) } => Type::from_cint(types::CShape, val.0 as i64),
            Insn::Const { val: Const::CUInt64(val) } => Type::from_cint(types::CUInt64, *val as i64),
            Insn::Const { val: Const::CPtr(val) } => Type::from_cptr(*val),
            Insn::Const { val: Const::CDouble(val) } => Type::from_double(*val),
            Insn::Test { val } if self.type_of(*val).is_known_falsy() => Type::from_cbool(false),
            Insn::Test { val } if self.type_of(*val).is_known_truthy() => Type::from_cbool(true),
            Insn::Test { .. } => types::CBool,
            Insn::IsMethodCfunc { .. } => types::CBool,
            Insn::IsBitEqual { .. } => types::CBool,
            Insn::IsBitNotEqual { .. } => types::CBool,
            Insn::BoxBool { .. } => types::BoolExact,
            Insn::BoolNegate { val } if self.type_of(*val).is_known_falsy() => types::TrueClass,
            Insn::BoolNegate { val } if self.type_of(*val).is_known_truthy() => types::FalseClass,
            Insn::BoolNegate { .. } => types::BoolExact,
            Insn::BoxFixnum { .. } => types::Fixnum,
            Insn::UnboxFixnum { val } => self
                .type_of(*val)
                .fixnum_value()
                .map_or(types::CInt64, |fixnum| Type::from_cint(types::CInt64, fixnum)),
            Insn::FixnumAref { .. } => types::Fixnum,
            Insn::StringCopy { .. } => types::StringExact,
            Insn::StringIntern { .. } => types::Symbol,
            Insn::StringConcat { .. } => types::StringExact,
            Insn::StringCoderange { .. } => types::CInt64,
            Insn::StringGetbyte { .. } => types::Fixnum,
            Insn::StringByteslice { .. } => types::StringExact.union(types::NilClass),
            Insn::StringArefFixnum { .. } => types::StringExact.union(types::NilClass),
            Insn::StringArefOrd { .. } => types::BasicObject,
            Insn::StringSetbyteFixnum { .. } => types::Fixnum,
            Insn::StringAppend { .. } => types::StringExact,
            Insn::StringAppendCodepoint { .. } => types::StringExact,
            Insn::StringEqual { .. } => types::BoolExact,
            Insn::LoadFixnum { .. } => types::Fixnum,
            Insn::ToRegexp { .. } => types::RegexpExact,
            Insn::NewArray { .. } => types::ArrayExact,
            Insn::ArrayDup { .. } => types::ArrayExact,
            Insn::ArrayAref { .. } => types::BasicObject,
            Insn::ArrayArefChecked { .. } => types::BasicObject,
            Insn::ArrayPop { .. } => types::BasicObject,
            Insn::ArrayLength { .. } => types::CInt64,
            Insn::AdjustBounds { .. } => types::CInt64,
            Insn::HashAref { .. } => types::BasicObject,
            Insn::NewHash { .. } => types::HashExact,
            Insn::HashDup { .. } => types::HashExact,
            Insn::NewRange { .. } => types::RangeExact,
            Insn::NewRangeFixnum { .. } => types::RangeExact,
            Insn::ObjectAlloc { .. } => types::HeapBasicObject,
            Insn::ObjectAllocClass { class, .. } => Type::from_class(*class),
            Insn::CCallWithFrame(insn) => self.cfunc_call_return_type(insn.return_type, insn.block, insn.state),
            Insn::CCall { return_type, .. } => *return_type,
            Insn::CCallWithGC(insn) => insn.return_type,
            Insn::CCallVariadic(insn) => self.cfunc_call_return_type(insn.return_type, insn.block, insn.state),
            Insn::CheckMatch { .. } => types::BasicObject,
            Insn::GuardType { val, guard_type, .. } => self.type_of(*val).intersection(*guard_type),
            Insn::RefineType { val, new_type, .. } => self.type_of(*val).intersection(*new_type),
            Insn::GuardBitEquals { val, expected, .. } => self.type_of(*val).intersection(Type::from_const(*expected)),
            Insn::GuardMethodEntry { val, .. } => self.type_of(*val),
            Insn::GuardAnyBitSet { val, .. } => self.type_of(*val),
            Insn::GuardNoBitsSet { val, .. } => self.type_of(*val),
            Insn::GuardNotNull { val, .. } => self.type_of(*val),
            Insn::GuardLess { left, .. } => self.type_of(*left),
            Insn::GuardGreaterEq { left, .. } => self.type_of(*left),
            Insn::FixnumAdd  { .. } => types::Fixnum,
            Insn::FixnumSub  { .. } => types::Fixnum,
            Insn::FixnumMult { .. } => types::Fixnum,
            Insn::FixnumDiv { left, right, .. } => {
                let left = self.type_of(*left).fixnum_value();
                let right = self.type_of(*right).fixnum_value();

                // FIXNUM_MIN / -1 overflows to a Bignum, but no other combination does. If we know
                // that either operand does not match that case, we can safely assume Fixnum.
                if left.is_some_and(|left| left != RUBY_FIXNUM_MIN as i64)
                    || right.is_some_and(|right| right != -1)
                {
                    types::Fixnum
                } else {
                    types::Integer
                }
            }
            Insn::FixnumMod  { .. } => types::Fixnum,
            Insn::FloatAdd   { .. } => types::Float,
            Insn::FloatSub   { .. } => types::Float,
            Insn::FloatMul   { .. } => types::Float,
            Insn::FloatDiv   { .. } => types::Float,
            Insn::FloatToInt { .. } => types::Integer,
            Insn::FloatSqrt  { .. } => types::Float,
            Insn::FloatCmp   { .. } => types::BoolExact,
            // Every Fixnum converts to a double within the Flonum range
            Insn::FixnumToFloat { .. } => types::Flonum,
            Insn::FixnumEq   { .. } => types::BoolExact,
            Insn::FixnumLt   { .. } => types::BoolExact,
            Insn::FixnumLe   { .. } => types::BoolExact,
            Insn::FixnumGt   { .. } => types::BoolExact,
            Insn::FixnumGe   { .. } => types::BoolExact,
            Insn::FixnumAnd  { .. } => types::Fixnum,
            Insn::FixnumOr   { .. } => types::Fixnum,
            Insn::FixnumXor  { .. } => types::Fixnum,
            Insn::IntAdd { .. } => types::CInt64,
            Insn::IntLt { .. } => types::CBool,
            Insn::IntAnd { .. } => types::CInt64,
            Insn::IntOr { left, .. } => self.type_of(*left).unspecialized(),
            Insn::FixnumLShift { .. } => types::Fixnum,
            Insn::FixnumRShift { .. } => types::Fixnum,
            Insn::PutSpecialObject { .. } => types::BasicObject,
            Insn::SendDirect(_) => types::BasicObject,
            // A Send may still become a C method call that catches a `return`
            Insn::Send { block, state, .. } => self.cfunc_call_return_type(types::BasicObject, *block, *state),
            Insn::SendForward { .. } => types::BasicObject,
            Insn::InvokeSuper { .. } => types::BasicObject,
            Insn::InvokeSuperForward { .. } => types::BasicObject,
            Insn::InvokeBlock { .. } => types::BasicObject,
            Insn::InvokeBlockIfunc { .. } => types::BasicObject,
            Insn::InvokeProc { .. } => types::BasicObject,
            Insn::InvokeBlockIseqDirect { .. } => types::BasicObject,
            Insn::InvokeBuiltin { return_type, .. } => *return_type,
            Insn::Defined { pushval, .. } => Type::from_value(*pushval).union(types::NilClass),
            Insn::DefinedIvar { pushval, .. } => Type::from_value(*pushval).union(types::NilClass),
            Insn::GetConstant { .. } => types::BasicObject,
            Insn::GetConstantPath { .. } => types::BasicObject,
            Insn::IsBlockGiven { .. } => types::BoolExact,
            Insn::FixnumBitCheck { val, index } => match self.type_of(*val).fixnum_value() {
                // Known kw_bits, e.g. from an inlined call site with keyword arguments. Like
                // checkkeyword, true iff bit `index` is clear.
                Some(bits) => Type::from_value(if (bits >> index) & 1 == 0 { Qtrue } else { Qfalse }),
                None => types::BoolExact,
            },
            Insn::ArrayMax { .. } => types::BasicObject,
            Insn::ArrayMin { .. } => types::BasicObject,
            Insn::ArrayInclude { .. } => types::BoolExact,
            Insn::ArrayPackBuffer { .. } => types::String,
            Insn::DupArrayInclude { .. } => types::BoolExact,
            Insn::ArrayHash { .. } => types::Fixnum,
            Insn::GetGlobal { .. } => types::BasicObject,
            Insn::GetIvar { .. } => types::BasicObject,
            Insn::LoadPC => types::CPtr,
            Insn::LoadSP => types::CPtr,
            Insn::LoadEC => types::CPtr,
            Insn::GetEP { .. } => types::CPtr,
            Insn::GetCref { .. } => types::CPtr,
            Insn::LoadSelf => if self.self_is_heap_object { types::HeapBasicObject } else { types::BasicObject },
            &Insn::LoadField { return_type, .. } => return_type,
            Insn::LoadKlassCacheEntry { .. } => types::CUInt64,
            Insn::GetSpecialSymbol { .. } => types::StringExact.union(types::NilClass),
            Insn::GetSpecialNumber { .. } => types::StringExact.union(types::NilClass),
            Insn::GetClassVar { .. } => types::BasicObject,
            Insn::ToNewArray { .. } => types::ArrayExact,
            Insn::ToArray { .. } => types::ArrayExact,
            Insn::ExpandArrayToAry { .. } => types::Array,
            Insn::AnyToString { .. } => types::StringExact,
            Insn::FixnumToString { .. } => types::StringExact,
            Insn::IsBlockParamModified { .. } => types::CBool,
            Insn::GetBlockParam { .. } => types::BasicObject,
            Insn::SymToProc { .. } => types::BasicObject,
            // The type of Snapshot doesn't really matter; it's never materialized. It's used only
            // as a reference for FrameState, which we use to generate side-exit code.
            Insn::Snapshot { .. } => types::Any,
            Insn::IsA { .. } => types::BoolExact,
            Insn::IsInstanceOf { .. } => types::BoolExact,
        }
    }

    /// Set self.param_types. They are copied to the param types of jit_entry_blocks.
    fn set_param_types(&mut self) {
        let iseq = self.iseq;
        let params = unsafe { iseq.params() };
        let param_size = params.size.to_usize();
        let rest_param_idx = iseq_rest_param_idx(params);

        self.param_types.push(types::BasicObject); // self
        for local_idx in 0..param_size {
            let param_type = if Some(local_idx as i32) == rest_param_idx {
                types::ArrayExact // Rest parameters are always ArrayExact
            } else {
                types::BasicObject
            };
            self.param_types.push(param_type);
        }
    }

    /// Copy self.param_types to the param types of jit_entry_blocks.
    fn copy_param_types(&mut self) {
        for jit_entry_block in self.jit_entry_blocks.iter() {
            let entry_params = self.blocks[*jit_entry_block].params.iter();
            let param_types = self.param_types.iter();
            assert!(
                param_types.len() >= entry_params.len(),
                "param types should be initialized before type inference",
            );
            for (param, param_type) in std::iter::zip(entry_params, param_types) {
                // We know that function parameters are BasicObject or some subclass
                self.insn_types[*param] = *param_type;
            }
        }
    }

    fn infer_types(&mut self) {
        // Reset all types
        self.insn_types.fill(types::Empty);

        // Fill entry parameter types
        self.copy_param_types();

        // Pinned blocks may get incoming edges with any value later. Don't let optimizations
        // specialize code on the values of their existing incoming edges.
        for block in self.blocks.iter().filter(|block| block.pinned) {
            for &param in &block.params {
                self.insn_types[param] = types::BasicObject;
            }
        }

        // Assign `new_type` to `insn` if it differs from the recorded type.
        // Returns `true` if a write actually happened, `false` if the type
        // Macro instead of closure so the borrow checker sees individual field
        // accesses rather than an `&mut self` borrow that conflicts with
        // `&self.insns` held by an outer match.
        macro_rules! set_type {
            ($insn:expr, $new_type:expr) => {{
                let insn = $insn;
                let new_type = $new_type;
                let old_type = self.insn_types[self.union_find.borrow_mut().find(insn)];
                if old_type.bit_equal(new_type) {
                    false
                } else {
                    self.insn_types[insn] = new_type;
                    true
                }
            }};
        }

        let mut reachable = BlockSet::with_capacity(self.blocks.len());
        reachable.insert(self.entries_block);

        // Repeatedly walk the graph in RPO order, computing types until fixpoint. For each
        // iteration over the CFG, track the following two attributes to detect the fixpoint:
        //
        // 1. if new types were inferred
        // 2. if back edges were traversed
        //
        // For point (1), if no new types were inferred it means no new information is available.
        // Further repetitions will not change the result.
        //
        // For point (2), if the RPO walk does not traverse a back edge, type information can only
        // be propagated forwards. It follows that a node's type can only be inferred from its
        // predecessors. RPO ordering ensures all of a node's predecessors have been processed;
        // therefore, a single walk of the RPO ordering will reach the fixpoint.
        let rpo = self.reverse_post_order();
        // Map BlockId -> rpo index. Used to detect back edge traversal. If an edge targets a block
        // with rpo index <= the current rpo index it's a back edge. Note that `rpo_order` must be
        // of size `self.blocks.len()` to support all possible block IDs; however, `rpo` only
        // includes reachable blocks. Any blocks not present in `rpo` default to `usize::MAX`.
        let mut rpo_order = vec![usize::MAX; self.blocks.len()];
        for (idx, &block_id) in rpo.iter().enumerate() {
            rpo_order[block_id] = idx;
        }
        // Scratch buffer for the arg types of an edge, reused across edges
        let mut arg_types: Vec<Type> = Vec::new();
        loop {
            let mut changed = false;
            let mut traversed_back_edge = false;
            let mut num_instructions = 0;
            for (rpo_index, &block) in rpo.iter().enumerate() {
                if !reachable.get(block) { continue; }
                for i in 0..self.blocks[block].insns.len() {
                    let insn_id = self.blocks[block].insns[i];
                    if self.insns[insn_id].counts_against_inlining_budget() {
                        num_instructions += 1;
                    }
                    // Mark an edge reachable and flow the edge's arg types into the target's params.
                    macro_rules! mark_reachable {
                        ($edge:expr) => {{
                            let edge = $edge;
                            reachable.insert(edge.target);
                            arg_types.clear();
                            arg_types.extend(edge.args.iter().map(|a| self.type_of(*a)));
                            for (idx, &arg_type) in arg_types.iter().enumerate() {
                                let param = self.blocks[edge.target].params[idx];
                                changed |= set_type!(param, self.type_of(param).union(arg_type));
                            }
                            traversed_back_edge |= rpo_order[edge.target] <= rpo_index;
                        }};
                    }
                    // Instructions without output, including branch instructions, can't be targets
                    // of make_equal_to, so we don't need find() here.
                    let insn_type = match &self.insns[insn_id] {
                        Insn::CondBranch { val, if_true, if_false } => {
                            assert!(!self.type_of(*val).bit_equal(types::Empty));
                            if self.type_of(*val).could_be(Type::from_cbool(true)) {
                                mark_reachable!(if_true);
                            }
                            if self.type_of(*val).could_be(Type::from_cbool(false)) {
                                mark_reachable!(if_false);
                            }
                            continue;
                        }
                        Insn::CondBranchHasType(insn) => {
                            let CondBranchHasTypeData { val, expected, if_true, if_false } = &**insn;
                            let val_type = self.type_of(*val);
                            // If we're looking at
                            //   CondBranchHasType v, T, if_true, if_false
                            // then we have four cases:
                            //
                            // * if v could be a T, then if_true is reachable
                            //   * if v is a T, then if_false is not reachable
                            //   * if v is not a T, then we don't know anything about if_false and
                            //     have to assume it's reachable
                            // * if v could not be a T, then if_true is not reachable
                            //   * if v is a T, then v has the Empty type which means neither is reachable
                            //   * if v is not a T, then it has some other non-Empty type that
                            //     overlaps with T and therefore if_false is reachable
                            //
                            // If you explode this decision tree out, you end up with the collapsed
                            // tree of two sequential not-mutually-exclusive checks:
                            //
                            // * if v could be a T, then if_true is reachable
                            // * (not else!) if v is not a T, then if_false is reachable
                            if val_type.could_be(*expected) {
                                mark_reachable!(if_true);
                            }
                            if !val_type.is_subtype(*expected) {
                                mark_reachable!(if_false);
                            }
                            continue;
                        }
                        Insn::CondBranchTest { val, if_true, if_false } => {
                            let val_type = self.type_of(*val);
                            if val_type.could_be(types::Truthy) {
                                mark_reachable!(if_true);
                            }
                            if val_type.could_be(types::Falsy) {
                                mark_reachable!(if_false);
                            }
                            continue;
                        }
                        Insn::CondBranchFixnumCmp(insn) => {
                            let CondBranchFixnumCmpData { op, left, right, if_true, if_false } = &**insn;
                            let left_type = self.type_of(*left);
                            let right_type = self.type_of(*right);
                            // Like CondBranchHasType, an Empty operand makes neither edge reachable.
                            if !left_type.bit_equal(types::Empty) && !right_type.bit_equal(types::Empty) {
                                match (left_type.fixnum_value(), right_type.fixnum_value()) {
                                    (Some(l), Some(r)) => {
                                        if op.eval(l, r) { mark_reachable!(if_true); } else { mark_reachable!(if_false); }
                                    }
                                    _ => {
                                        mark_reachable!(if_true);
                                        mark_reachable!(if_false);
                                    }
                                }
                            }
                            continue;
                        }
                        &Insn::Jump(BranchEdge { target, ref args }) => {
                            reachable.insert(target);
                            arg_types.clear();
                            arg_types.extend(args.iter().map(|a| self.type_of(*a)));
                            for (idx, &arg_type) in arg_types.iter().enumerate() {
                                let param = self.blocks[target].params[idx];
                                changed |= set_type!(param, self.type_of(param).union(arg_type));
                            }
                            traversed_back_edge |= rpo_order[target] <= rpo_index;
                            continue;
                        }
                        Insn::Entries { targets } => {
                            for &target in targets {
                                reachable.insert(target);
                            }
                            continue;
                        }
                        insn if insn.has_output() => self.infer_type(insn_id),
                        _ => continue,
                    };
                    changed |= set_type!(insn_id, insn_type);
                }
            }
            if !changed || !traversed_back_edge {
                self.num_instructions = num_instructions;
                break;
            }
        }
    }

    /// Extract the original value out of guards and RefineType instructions. Because it drops
    /// the most recent type information, this should be used only for checking pointer eqality.
    fn chase_insn(&self, insn: InsnId) -> InsnId {
        let id = self.union_find.borrow().find_const(insn);
        match self.insns[id] {
            Insn::GuardType { val, .. }
            | Insn::GuardBitEquals { val, .. }
            | Insn::GuardAnyBitSet { val, .. }
            | Insn::GuardNoBitsSet { val, .. }
            | Insn::GuardNotNull { val, .. } => self.chase_insn(val),
            | Insn::RefineType { val, .. } => self.chase_insn(val),
            _ => id,
        }
    }

    /// Read (StructAref) or write (StructAset with one argument) the struct member at `index` of
    /// `recv`, a struct whose members are embedded iff `is_embedded`. All structs of a Struct class
    /// have the same length, so all of them are embedded or none of them is, and the embedding of
    /// one profiled instance applies to the others without a GuardShape.
    fn emit_struct_member_access(&mut self, block: BlockId, recv: InsnId, mid: ID, opt_type: OptimizedMethodType, index: i32, is_embedded: bool, args: &[InsnId], state: InsnId) -> InsnId {
        if let OptimizedMethodType::StructAset = opt_type {
            self.guard_not_frozen(block, recv, state);
        }

        let (target, offset) = if is_embedded {
            let offset = RUBY_OFFSET_RSTRUCT_AS_ARY + (SIZEOF_VALUE_I32 * index);
            (recv, offset)
        } else {
            let as_heap = self.load_field(block, recv, FieldName::as_heap, RUBY_OFFSET_RSTRUCT_AS_HEAP_PTR, types::CPtr);
            let offset = SIZEOF_VALUE_I32 * index;
            (as_heap, offset)
        };

        if let (OptimizedMethodType::StructAset, &[val]) = (opt_type, args) {
            self.push_insn(block, Insn::StoreField { recv: target, id: mid.into(), offset, val, num_bits: types::BasicObject.num_bits() });
            self.write_barrier(block, recv, val);
            val
        } else { // StructAref
            self.load_field(block, target, mid.into(), offset, types::BasicObject)
        }
    }

    /// Whether the keyword splat of a call with `flags` and `args` is passed to `iseq` as its last
    /// positional argument as is. The VM passes a non-empty keyword splat Hash to a method without
    /// keyword parameters as a positional argument, duplicating it unless the caller made a new
    /// Hash for the call (VM_CALL_KW_SPLAT_MUT). We only handle the Hash literals of braceless
    /// non-Symbol keys, e.g. `foo('k' => v)`, which are known to be non-empty Hashes.
    fn kw_splat_is_positional_hash(&self, iseq: IseqPtr, flags: u32, args: &[InsnId]) -> bool {
        if flags & (VM_CALL_KW_SPLAT | VM_CALL_KW_SPLAT_MUT) != (VM_CALL_KW_SPLAT | VM_CALL_KW_SPLAT_MUT)
            || flags & (VM_CALL_ARGS_SPLAT | VM_CALL_KWARG | VM_CALL_ARGS_BLOCKARG | VM_CALL_FORWARDING) != 0 {
            return false;
        }
        let params = unsafe { iseq.params() };
        // Keyword parameters, **kwrest, **nil, and ruby2_keywords handle the keywords differently.
        if !params.keyword.is_null() || params.flags.has_kwrest() != 0
            || params.flags.accepts_no_kwarg() != 0 || params.flags.ruby2_keywords() != 0
            || params.flags.forwardable() != 0 {
            return false;
        }
        matches!(args.last().map(|&hash| self.find_ref(hash)), Some(Insn::NewHash { elements, .. }) if !elements.is_empty())
    }

    /// The keywords and values of a keyword splat that is a new Hash literal with unique static
    /// Symbol keys, e.g. the one that a zsuper from a method with keyword parameters makes of
    /// them. Passing them as explicit keywords is the same as passing the Hash as a keyword splat.
    fn static_keyword_splat(&self, flags: u32, args: &[InsnId]) -> Option<Vec<(VALUE, InsnId)>> {
        if flags & (VM_CALL_KW_SPLAT | VM_CALL_KW_SPLAT_MUT) != (VM_CALL_KW_SPLAT | VM_CALL_KW_SPLAT_MUT)
            || flags & (VM_CALL_ARGS_SPLAT | VM_CALL_KWARG | VM_CALL_ARGS_BLOCKARG | VM_CALL_FORWARDING) != 0 {
            return None;
        }
        let Insn::NewHash { elements, .. } = self.find_ref(*args.last()?) else { return None };
        if elements.is_empty() {
            return None;
        }
        let mut pairs: Vec<(VALUE, InsnId)> = Vec::with_capacity(elements.len() / 2);
        for pair in elements.chunks(2) {
            let &[key, value] = pair else { return None };
            let key = self.type_of(key).ruby_object().filter(|key| key.static_sym_p())?;
            if pairs.iter().any(|&(other, _)| other == key) {
                return None;
            }
            pairs.push((key, value));
        }
        Some(pairs)
    }

    /// Return the profiled type of the HIR instruction at the given Snapshot, if it is known to be
    /// monomorphic or skewed polymorphic. This historical type
    /// record is not a guarantee and must be checked with a GuardType or similar.
    fn profiled_type_of_at(&self, insn: InsnId, state: InsnId) -> Option<ProfiledType> {
        match self.resolve_receiver_type_from_profile(insn, state) {
            ReceiverTypeResolution::Monomorphic { profiled_type }
            | ReceiverTypeResolution::SkewedPolymorphic { profiled_type } => Some(profiled_type),
            _ => None,
        }
    }

    /// Validate and normalize SendDirect arguments without emitting HIR.
    fn build_send_direct_args(&self, caller_args: &CallerArguments, caller_splat: Option<CallerSplat>, iseq: IseqPtr, has_block: bool) -> Result<SendDirectCall, SendDirectFailure> {
        can_direct_send(iseq, caller_args, has_block, caller_splat)?;
        // A forwardable callee takes the caller's arguments as is.
        if 0 != unsafe { iseq.params() }.flags.forwardable() {
            return Ok(SendDirectCall {
                args: caller_args.original.iter().copied().map(SendDirectArg::Existing).collect(),
                jit_entry_idx: 0,
            });
        }
        let args = Self::expand_caller_splat_args(caller_args, caller_splat);
        let (args, kw_bits) = Self::plan_send_direct_keyword_arguments(args, caller_args, iseq)
            .map_err(SendDirectFailure::new)?;
        let (mut args, jit_entry_idx) = Self::plan_send_direct_rest_parameter(args, iseq)
            .map_err(SendDirectFailure::new)?;
        // The hidden kw_bits local sits right after the keyword locals, so pass it
        // as an ordinary argument. The callee's JIT entry takes it like any other
        // parameter, and the arguments map 1:1 onto the callee's parameter locals.
        // The **kwrest argument comes last, but its local sits right after the kw_bits local.
        if callee_kw_bits_local_idx(iseq).is_some() {
            let kw_bits_arg = SendDirectArg::Constant(VALUE::fixnum_from_usize(kw_bits.to_usize()));
            if unsafe { iseq.params() }.flags.has_kwrest() != 0 {
                args.insert(args.len() - 1, kw_bits_arg);
            } else {
                args.push(kw_bits_arg);
            }
        }

        Ok(SendDirectCall {
            args,
            jit_entry_idx,
        })
    }

    /// Materialize a validated SendDirect call in the selected runtime path.
    ///
    /// `send_frame_state` is the frame state the SendDirect uses, which strips a profiled-nil or Proc block arg from the stack.
    /// `exit_state` is the pre-send frame state (block arg still on the stack). Any guard that side-exits before the call
    /// re-executes the `send` in the interpreter, so it must reconstruct the stack with the block arg present.
    fn emit_send_direct_args(&mut self, block: BlockId, call: SendDirectCall, original_args: &[InsnId], send_frame_state: InsnId, exit_state: InsnId) -> SendDirectArgs {
        let args: Vec<_> = call
            .args
            .into_iter()
            .map(|arg| self.emit_send_direct_arg(block, arg, exit_state))
            .collect();

        // If args were reordered or synthesized, create a new snapshot with the updated stack.
        let send_state = if args != original_args {
            let new_state = self.frame_state(send_frame_state).with_replaced_args(&args, original_args.len());
            self.push_insn(block, Insn::Snapshot { state: Box::new(new_state) })
        } else {
            send_frame_state
        };

        SendDirectArgs {
            state: send_state,
            args,
            jit_entry_idx: call.jit_entry_idx,
        }
    }

    fn emit_send_direct_arg(&mut self, block: BlockId, arg: SendDirectArg, state: InsnId) -> InsnId {
        match arg {
            SendDirectArg::Existing(value) => value,
            SendDirectArg::SplatElement { array, index } => {
                let index = self.push_insn(block, Insn::Const { val: Const::CInt64(i64::from(index)) });
                self.push_insn(block, Insn::ArrayAref { array, index })
            }
            SendDirectArg::Constant(value) => {
                self.push_insn(block, Insn::Const { val: Const::Value(value) })
            }
            SendDirectArg::KeywordHash(elements) => {
                let elements = elements
                    .into_iter()
                    .map(|arg| self.emit_send_direct_arg(block, arg, state))
                    .collect();
                self.push_insn(block, Insn::NewHash { elements, state })
            }
            SendDirectArg::RestArray(elements) => {
                let elements = elements
                    .into_iter()
                    .map(|arg| self.emit_send_direct_arg(block, arg, state))
                    .collect();
                self.push_insn(block, Insn::NewArray { elements, state })
            }
            SendDirectArg::HashDup(hash) => {
                self.push_insn(block, Insn::CCallWithGC(Box::new(CCallWithGCData {
                    cfunc: rb_hash_dup as *const u8,
                    recv: hash,
                    args: vec![],
                    name: ID!(rb_hash_dup),
                    owner: Qnil,
                    return_type: types::HashExact,
                    state,
                })))
            }
        }
    }

    /// Expand the caller splat for the selected length without emitting ArrayAref.
    /// Match vm_args.c's setup_parameters_complex: VM_CALL_ARGS_SPLAT stores the
    /// array separately and argument setup consumes its elements as positional args.
    fn expand_caller_splat_args(caller_args: &CallerArguments, caller_splat: Option<CallerSplat>) -> Vec<SendDirectArg> {
        let Some(splat) = caller_splat else {
            return caller_args.original.iter().copied().map(SendDirectArg::Existing).collect();
        };

        let mut args = Vec::with_capacity(caller_args.original.len() - 1 + splat.length as usize);
        args.extend(caller_args.original[..splat.arg_idx].iter().copied().map(SendDirectArg::Existing));
        args.extend((0..splat.length).map(|index| SendDirectArg::SplatElement { array: splat.array, index }));
        args.extend(caller_args.original[splat.arg_idx + 1..].iter().copied().map(SendDirectArg::Existing));
        args
    }

    /// Select caller-splat lengths for a callsite.
    fn caller_splat_lengths(&self, ci: *const rb_callinfo, recv: InsnId, state: InsnId, profiles: &ProfileOracle) -> Vec<SplatLength> {
        if self.policy.no_side_exits || unsafe { rb_vm_ci_flag(ci) } & VM_CALL_ARGS_SPLAT == 0 {
            return vec![];
        }
        let frame_state = self.frame_state_ref(state);
        let Some(splat_length_summary) = get_or_create_iseq_payload(frame_state.iseq).profile.get_splat_length_summary(frame_state.insn_idx) else {
            return vec![];
        };
        // A single observed length uses the existing guarded specialization without dispatch.
        if splat_length_summary.is_monomorphic() {
            return splat_length_summary.bucket(0).into_iter().collect();
        }
        // Only build length dispatch for polymorphic or skewed-polymorphic profiles.
        // Leave megamorphic profiles, including skewed ones, unspecialized.
        if !(splat_length_summary.is_polymorphic() || splat_length_summary.is_skewed_polymorphic()) {
            return vec![];
        }

        // This lookup only limits CFG expansion to ISEQ callees. type_specialize
        // still checks visibility and installs the method assumptions as before.
        let receiver = self.profile_summary(profiles, recv, state);
        let klass = if receiver.is_monomorphic() || receiver.is_skewed_polymorphic() {
            Some(receiver.bucket(0).class())
        } else {
            self.type_of(recv).runtime_exact_ruby_class()
        };
        let Some(klass) = klass else { return vec![] };
        let mut cme = unsafe { rb_callable_method_entry(klass, vm_ci_mid(ci)) };
        if cme.is_null() { return vec![]; }
        cme = unsafe { rb_check_overloaded_cme(cme, ci) };
        while unsafe { get_cme_def_type(cme) } == VM_METHOD_TYPE_ALIAS {
            cme = unsafe { rb_aliased_callable_method_entry(cme) };
        }
        if unsafe { get_cme_def_type(cme) } != VM_METHOD_TYPE_ISEQ {
            return vec![];
        }
        splat_length_summary.buckets().iter().flatten().copied().collect()
    }

    /// Split one ISEQ receiver arm by length. Misses retain the original splat
    /// operand in the shared fallback; only matched arms may expand its elements.
    fn dispatch_caller_splat(&mut self, mut block: BlockId, send: Insn, lengths: &[SplatLength], fallback_block: BlockId, join_block: BlockId) {
        let Insn::Send { cd, ref args, state, .. } = send else { unreachable!() };
        let ci = unsafe { (*cd).ci };
        let flags = unsafe { rb_vm_ci_flag(ci) };
        let insn_idx = self.frame_state_ref(state).insn_idx() as u32;
        // Unlike argument setup, this still sees trailing block/keyword-splat operands.
        let trailing = usize::from(flags & VM_CALL_ARGS_BLOCKARG != 0) + usize::from(flags & VM_CALL_KW_SPLAT != 0);
        let caller_args = CallerArguments::new(&args[..args.len() - trailing], ci);
        let array = args[caller_args.splat_arg_idx.unwrap()];
        let actual = self.push_insn(block, Insn::ArrayLength { array });
        for (index, &length) in lengths.iter().enumerate() {
            let expected = self.push_insn(block, Insn::Const { val: Const::CInt64(i64::from(length)) });
            let matches = self.push_insn(block, Insn::IsBitEqual { left: actual, right: expected });
            let matched_block = self.new_block(insn_idx);
            let next_block = if index + 1 == lengths.len() { fallback_block } else { self.new_block(insn_idx) };
            self.push_insn(block, Insn::CondBranch {
                val: matches,
                if_true: BranchEdge { target: matched_block, args: vec![] },
                if_false: BranchEdge { target: next_block, args: vec![] },
            });
            let mut selected_send = send.clone();
            if let Insn::Send { caller_splat_length, .. } = &mut selected_send {
                *caller_splat_length = Some(length);
            }
            let result = self.push_insn(matched_block, selected_send);
            self.push_insn(matched_block, Insn::Jump(BranchEdge { target: join_block, args: vec![result] }));
            block = next_block;
        }
    }

    /// Guard the caller-splat length selected for this runtime path.
    fn emit_caller_splat(
        &mut self,
        block: BlockId,
        caller_splat: CallerSplat,
        state: InsnId,
    ) {
        // Re-profile on length mismatches so recompilation can use the updated
        // distribution, including additional lengths observed at this call site.
        let length = self.push_insn(block, Insn::ArrayLength { array: caller_splat.array });
        self.push_insn(block, Insn::GuardBitEquals {
            val: length,
            expected: Const::CInt64(i64::from(caller_splat.length)),
            reason: Box::new(SideExitReason::CallerSplatLengthMismatch),
            state,
            recompile: Some(Recompile),
        });

        // An empty splat cannot end in a ruby2_keywords hash, so skip
        // that runtime check when the profiled length is zero.
        if caller_splat.length != 0 {
            // A ruby2_keywords hash changes how the VM interprets the final splat
            // element. Recompilation would produce the same length-based plan, so
            // side-exit without recompiling when one is present.
            let ruby2_keywords_splat = self.push_insn(block, Insn::CCall {
                cfunc: rb_jit_ruby2_keywords_splat_p as *const u8,
                recv: caller_splat.array,
                args: vec![],
                name: ID!(rb_jit_ruby2_keywords_splat_p),
                owner: Qnil,
                return_type: types::CInt64,
                elidable: false,
            });
            self.push_insn(block, Insn::GuardBitEquals {
                val: ruby2_keywords_splat,
                expected: Const::CInt64(0),
                reason: Box::new(SideExitReason::CallerSplatRuby2Keywords),
                state,
                recompile: None,
            });
        }
    }

    /// Reorder keyword arguments to match the callee's expected order, and synthesize
    /// default values for any optional keywords not provided by the caller.
    ///
    /// The output always contains all of the callee's keyword arguments (required + optional),
    /// so the returned vec may be larger than the input args.
    ///
    /// Returns Ok with (processed_args, kw_bits) if successful, or Err with the fallback reason if not.
    /// - kw_bits: bitmask indicating which optional keywords were NOT provided by the caller
    ///            (used by checkkeyword to determine if non-constant defaults need evaluation)
    fn plan_send_direct_keyword_arguments(
        args: Vec<SendDirectArg>,
        caller_args: &CallerArguments,
        iseq: IseqPtr,
    ) -> Result<(Vec<SendDirectArg>, u32), SendFallbackReason> {
        let keywords = &caller_args.keywords;
        let callee_keyword = unsafe { rb_get_iseq_body_param_keyword(iseq) };
        if callee_keyword.is_null() {
            if keywords.is_empty() {
                // Neither caller nor callee have keywords - nothing to do
                return Ok((args, 0));
            }

            let params = unsafe { iseq.params() };
            if caller_args.flags & VM_CALL_KW_SPLAT != 0 {
                // Caller **kw is one runtime Hash, not explicit keyword slots, so
                // there is no static key/value list to repack here.
                return Err(SendDirectKeywordMismatch);
            }

            if params.flags.accepts_no_kwarg() != 0 || params.flags.ruby2_keywords() != 0 {
                // These callee modes need VM keyword setup even without a keyword table:
                // **nil rejects keywords, and ruby2_keywords requires RHASH_PASS_AS_KEYWORDS.
                return Err(SendDirectKeywordMismatch);
            }

            // Match vm_args.c's setup_parameters_complex via args_kw_argv_to_hash:
            // explicit caller keywords passed to a method with no keyword table
            // become one final positional Hash before regular parameter setup.
            let caller_kw_count = keywords.len();
            let kw_args_start = args.len() - caller_kw_count;
            let mut processed_args = args;
            let keyword_values = processed_args.split_off(kw_args_start);
            let mut elements = Vec::with_capacity(caller_kw_count * 2);
            for (&keyword, value) in keywords.iter().zip(keyword_values) {
                elements.push(SendDirectArg::Constant(keyword));
                elements.push(value);
            }

            processed_args.push(SendDirectArg::KeywordHash(elements));
            return Ok((processed_args, 0));
        }

        // keywords may be empty if caller passes no keywords but callee has optional keywords
        let caller_kw_count = keywords.len();
        let callee_kw_count = unsafe { (*callee_keyword).num } as usize;

        // When there are 31+ keywords, CRuby uses a hash instead of a fixnum bitmask
        // for kw_bits. Fall back to VM dispatch for this rare case.
        if callee_kw_count >= VM_KW_SPECIFIED_BITS_MAX as usize {
            return Err(SendDirectTooManyKeywords);
        }

        let callee_kw_required = unsafe { (*callee_keyword).required_num } as usize;
        let callee_kw_table = unsafe { (*callee_keyword).table };
        let default_values = unsafe { (*callee_keyword).default_values };

        let has_kwrest = unsafe { iseq.params() }.flags.has_kwrest() != 0;

        // Without **kwrest, caller can't provide more keywords than callee expects.
        if !has_kwrest && caller_kw_count > callee_kw_count {
            return Err(SendDirectKeywordCountMismatch);
        }

        // The keyword arguments are the last arguments in the args vector.
        let kw_args_start = args.len() - caller_kw_count;

        // Build a mapping from caller keywords to their positions.
        let caller_kw_order: Vec<ID> = keywords.iter().map(|&sym| unsafe { rb_sym2id(sym) }).collect();

        // Verify all caller keywords are expected by callee (no unknown keywords).
        // Without **kwrest, unexpected keywords should raise ArgumentError at runtime.
        for &caller_id in &caller_kw_order {
            let mut found = false;
            for i in 0..callee_kw_count {
                let expected_id = unsafe { *callee_kw_table.add(i) };
                if caller_id == expected_id {
                    found = true;
                    break;
                }
            }
            if !found && !has_kwrest {
                // Caller is passing an unknown keyword - this will raise ArgumentError.
                // Fall back to VM dispatch to handle the error.
                return Err(SendDirectKeywordMismatch);
            }
        }

        // Move caller keyword values out of the positional prefix. Wrap them in
        // Option so reordering can take each value without cloning it.
        let mut processed_args = args;
        let keyword_values = processed_args.split_off(kw_args_start);
        let mut keyword_values: Vec<_> = keyword_values.into_iter().map(Some).collect();

        // Reorder keyword arguments to match callee expectation.
        // Track which optional keywords were not provided via kw_bits.
        let mut kw_bits: u32 = 0;
        let mut reordered_kw_args = Vec::with_capacity(callee_kw_count);
        for i in 0..callee_kw_count {
            let expected_id = unsafe { *callee_kw_table.add(i) };

            // Find where this keyword is in the caller's order
            let mut found = false;
            for (j, &caller_id) in caller_kw_order.iter().enumerate() {
                if caller_id == expected_id {
                    reordered_kw_args.push(keyword_values[j].take().unwrap());
                    found = true;
                    break;
                }
            }

            if !found {
                // Required keyword not provided by caller which will raise an ArgumentError.
                if i < callee_kw_required {
                    return Err(SendDirectMissingKeyword);
                }

                // Optional keyword not provided - use default value
                let default_idx = i - callee_kw_required;
                let default_value = unsafe { *default_values.add(default_idx) };

                if default_value == Qundef {
                    // Non-constant default (e.g., `def foo(a: compute())`).
                    // Set the bit so checkkeyword knows to evaluate the default at runtime.
                    // Push Qnil as a placeholder; the callee's checkkeyword will detect this
                    // and branch to evaluate the default expression.
                    kw_bits |= 1 << default_idx;
                    reordered_kw_args.push(SendDirectArg::Constant(Qnil));
                } else {
                    // Constant default value - use it directly
                    reordered_kw_args.push(SendDirectArg::Constant(default_value));
                }
            }
        }

        // Replace the keyword arguments with the reordered ones.
        processed_args.extend(reordered_kw_args);

        if has_kwrest {
            // Match vm_args.c: keywords the callee doesn't declare go to a new **kwrest Hash in
            // the caller's order (make_rest_kw_hash, args_kw_argv_to_hash). With no keywords
            // left, a named **kwrest gets a new empty Hash, but an anonymous `**` without other
            // keyword parameters gets nil (args_setup_kw_rest_parameter).
            let mut elements = vec![];
            for (j, value) in keyword_values.into_iter().enumerate() {
                if let Some(value) = value {
                    elements.push(SendDirectArg::Constant(keywords[j]));
                    elements.push(value);
                }
            }
            let params = unsafe { iseq.params() };
            if let Some(KwrestHash { hash, dup }) = caller_args.kwrest_hash {
                // Like ignore_keyword_hash_p(), a caller `**hash` is copied unless the caller made it
                // (VM_CALL_KW_SPLAT_MUT) or the callee only forwards it (anonymous `**` without keywords).
                assert!(elements.is_empty(), "the caller passes no other keywords with **hash");
                processed_args.push(if dup { SendDirectArg::HashDup(hash) } else { SendDirectArg::Existing(hash) });
            } else if elements.is_empty() && params.flags.anon_kwrest() != 0 && params.flags.has_kw() == 0 {
                processed_args.push(SendDirectArg::Constant(Qnil));
            } else {
                processed_args.push(SendDirectArg::KeywordHash(elements));
            }
        }
        Ok((processed_args, kw_bits))
    }

    /// Compute the positional optional entry index and pack positional arguments
    /// into a rest array when the callee has a *rest parameter.
    /// Mirrors vm_args.c's setup_parameters_complex / args_setup_rest_parameter:
    /// positional arguments between required/optional and post parameters become
    /// the callee's *rest array before entering the method body.
    ///
    /// The input args must already have keyword arguments normalized to the callee's
    /// keyword table order by plan_send_direct_keyword_arguments. This function only reshapes
    /// the positional section before those keyword slots.
    ///
    /// Returns Ok with (processed_args, jit_entry_idx) if successful, or Err with
    /// the fallback reason if direct send isn't possible.
    /// - processed_args: arguments to use for SendDirect after optional rest packing
    /// - jit_entry_idx: number of positional optional parameters provided by the caller
    fn plan_send_direct_rest_parameter(
        args: Vec<SendDirectArg>,
        iseq: IseqPtr,
    ) -> Result<(Vec<SendDirectArg>, u16), SendFallbackReason> {
        let params = unsafe { iseq.params() };
        let lead_num = params.lead_num as usize;
        let opt_num = params.opt_num as usize;
        let post_num = params.post_num as usize;
        let kw_num = callee_kw_num(iseq) + usize::from(params.flags.has_kwrest() != 0);

        let positional_argc = args.len().checked_sub(kw_num).ok_or(ArgcParamMismatch)?;
        let min_positional_argc = lead_num + post_num;
        if positional_argc < min_positional_argc { return Err(ArgcParamMismatch); }

        // For computing the optional positional entry point, only count positional
        // args and exclude the always-present lead and post slots. Do this before
        // rest packing changes the SendDirect argument count.
        // See: vm_args.c's setup_parameters_complex and args_setup_opt_parameters.
        let passed_opt_num = (positional_argc - min_positional_argc).min(opt_num);
        let jit_entry_idx = passed_opt_num.try_into().map_err(|_| OperandTooLarge)?;

        // Methods without *rest still need the jit_entry_idx computed above,
        // but their positional args do not need repacking.
        if params.flags.has_rest() == 0 {
            return Ok((args, jit_entry_idx));
        }

        // Rebuild [lead, filled opts, rest elements..., post, kw...] into the
        // argument shape expected by SendDirect:
        // [lead, filled opts, rest array, post, kw...].
        let rest_start = lead_num + passed_opt_num;
        let rest_end = positional_argc - post_num;
        let mut packed_args = args;
        let mut rest_elements = packed_args.split_off(rest_start);
        let suffix = rest_elements.split_off(rest_end - rest_start);
        packed_args.push(SendDirectArg::RestArray(rest_elements));
        packed_args.extend(suffix);

        Ok((packed_args, jit_entry_idx))
    }

    /// Resolve the receiver type for method dispatch optimization.
    ///
    /// Takes the receiver's Type, receiver HIR instruction, and ISEQ instruction index.
    /// First checks if the receiver's class is statically known, otherwise consults profile data.
    ///
    /// Returns:
    /// - `StaticallyKnown` if the receiver's exact class is known at compile-time
    /// - Result of [`Self::resolve_receiver_type_from_profile`] if we need to check profile data
    fn resolve_receiver_type(&self, recv: InsnId, recv_type: Type, state: InsnId) -> ReceiverTypeResolution {
        match self.resolve_receiver_type_from_profile(recv, state) {
            resolution@(ReceiverTypeResolution::NoProfile
                | ReceiverTypeResolution::Polymorphic
                | ReceiverTypeResolution::Megamorphic) => {
                // Use known type information as a fallback because it doesn't have shape
                // information (and we can generally eliminate duplicate guards).
                if let Some(class) = recv_type.runtime_exact_ruby_class() {
                    ReceiverTypeResolution::StaticallyKnown { class }
                } else {
                    resolution
                }
            }
            resolution => resolution,
        }
    }

    /// Whether the `&block_arg` of a send to `cme` can pass the current frame's block handler
    /// through: the method has a block param, and `block_arg` has only been profiled as nil or
    /// as the block param proxy that `getblockparamproxy` pushes for an ISEQ or ifunc block.
    fn is_forwarded_block_param(&self, block_arg: InsnId, state: InsnId, cme: *const rb_callable_method_entry_t, def_type: rb_method_type_t) -> bool {
        // A statically nil block arg is just stripped.
        if self.is_a(block_arg, types::NilClass) {
            return false;
        }
        match def_type {
            VM_METHOD_TYPE_ISEQ => {
                // Methods with &nil raise on a block, and methods that don't use one may warn.
                let params = unsafe { get_def_iseq_ptr((*cme).def).params() };
                if params.flags.accepts_no_block() != 0 || params.flags.use_block() == 0 {
                    return false;
                }
            }
            VM_METHOD_TYPE_CFUNC => {}
            _ => return false,
        }
        // getblockparamproxy only reads the block param of the method frame.
        let local_iseq = unsafe { rb_get_iseq_body_local_iseq(self.frame_state_iseq(state)) };
        if unsafe { local_iseq.params() }.flags.has_block() == 0 {
            return false;
        }
        let Some(profiles) = self.profiles.as_ref() else {
            return false;
        };
        let summary = self.profile_summary(profiles, block_arg, state);
        if summary.is_megamorphic() || summary.is_skewed_megamorphic() {
            return false;
        }
        let proxy_class = unsafe { rb_block_param_proxy }.class_of();
        let profiled: Vec<_> = summary.buckets().iter().filter(|profiled_type| !profiled_type.is_empty()).collect();
        let is_proxy = |profiled_type: &&ProfiledType| profiled_type.class() == proxy_class;
        if !profiled.iter().all(|profiled_type| profiled_type.is_nil() || is_proxy(profiled_type)) {
            return false;
        }
        // A send to an ISEQ that only saw nil strips the block arg instead, which keeps the
        // callee inlinable. Other sends have nothing to lose from the frame block.
        match def_type {
            VM_METHOD_TYPE_ISEQ => profiled.iter().any(is_proxy),
            _ => !profiled.is_empty(),
        }
    }

    /// Specialize `send(name, ...)` (Kernel#send or BasicObject#__send__) into direct calls of the
    /// ISEQ methods named by a constant `name` or by the static Symbols profiled for `name`. Profiled
    /// names are dispatched with IsBitEqual, falling back to the generic send on a miss.
    /// Returns the block to continue specializing in, or None if nothing was emitted.
    fn try_specialize_send_name(
        &mut self,
        block: BlockId,
        insn_id: InsnId,
        klass: VALUE,
        mut recv: InsnId,
        profiled_type: Option<ProfiledType>,
        send_cme: *const rb_callable_method_entry_t,
        state: InsnId,
    ) -> Option<BlockId> {
        let send_insn = self.resolve(insn_id).insn(self).clone();
        let Insn::Send { cd, block: send_block, ref args, caller_splat_length: None, reason, .. } = send_insn else { return None };
        let has_block = match send_block {
            None => false,
            Some(BlockHandler::BlockIseq(_)) => true,
            Some(_) => return None,
        };
        let ci = unsafe { (*cd).ci };
        if reason == SendNameMiss || args.is_empty() || unspecializable_call_type(unsafe { rb_vm_ci_flag(ci) }) {
            return None;
        }
        let name = args[0];
        let rest = &args[1..];
        let constant_name = self.type_of(name).ruby_object().filter(|name| name.static_sym_p());
        let names = match constant_name {
            Some(name) => vec![name],
            None => {
                let frame_state = self.frame_state(state);
                get_or_create_iseq_payload(frame_state.iseq).profile.get_send_symbols(frame_state.insn_idx)
            }
        };

        // Resolve each name to an ISEQ method that can be called directly with the rest of the arguments.
        // `send` ignores the method visibility.
        let caller_args = CallerArguments::new(rest, ci);
        let mut targets = vec![];
        for name in names {
            let mid = unsafe { rb_sym2id(name) };
            let mut cme = unsafe { rb_callable_method_entry(klass, mid) };
            if cme.is_null() { continue; }
            cme = unsafe { rb_check_overloaded_cme(cme, ci) };
            while unsafe { get_cme_def_type(cme) } == VM_METHOD_TYPE_ALIAS {
                cme = unsafe { rb_aliased_callable_method_entry(cme) };
            }
            if unsafe { get_cme_def_type(cme) } != VM_METHOD_TYPE_ISEQ { continue; }
            let iseq = unsafe { get_def_iseq_ptr((*cme).def) };
            // A forwardable callee would need the callinfo of the target method.
            if unsafe { iseq.params() }.flags.forwardable() != 0 { continue; }
            let Ok(call) = self.build_send_direct_args(&caller_args, None, iseq, has_block) else { continue };
            targets.push((name, mid, cme, iseq, call));
        }
        if targets.is_empty() || !self.assume_no_singleton_classes(block, klass, state) {
            return None;
        }

        self.push_insn(block, Insn::PatchPoint { invariant: Invariant::MethodRedefined { klass, method: unsafe { vm_ci_mid(ci) }, cme: send_cme }, state });
        if let Some(profiled_type) = profiled_type {
            recv = self.guard_type_recompile(block, recv, Type::from_profiled_type(profiled_type), state, Recompile);
        }
        // The callee frame doesn't have the name on the stack.
        let frame_state = self.frame_state(state).with_replaced_args(rest, args.len());
        let send_frame_state = self.push_insn(block, Insn::Snapshot { state: Box::new(frame_state) });

        let join_block = if constant_name.is_some() { None } else { Some(self.new_block(u32::MAX)) };
        let mut block = block;
        for (name, mid, cme, iseq, call) in targets {
            let call_block = if join_block.is_some() {
                let call_block = self.new_block(u32::MAX);
                let miss_block = self.new_block(u32::MAX);
                let expected = self.push_insn(block, Insn::Const { val: Const::Value(name) });
                let is_name = self.push_insn(block, Insn::IsBitEqual { left: args[0], right: expected });
                self.push_insn(block, Insn::CondBranch {
                    val: is_name,
                    if_true: BranchEdge { target: call_block, args: vec![] },
                    if_false: BranchEdge { target: miss_block, args: vec![] },
                });
                block = miss_block;
                call_block
            } else {
                block
            };
            self.push_insn(call_block, Insn::PatchPoint { invariant: Invariant::MethodRedefined { klass, method: mid, cme }, state });
            let SendDirectArgs { state: send_state, args: send_args, jit_entry_idx } =
                self.emit_send_direct_args(call_block, call, rest, send_frame_state, state);
            let result = self.try_inline_send_direct(call_block, Insn::SendDirect(Box::new(SendDirectData { recv, cd, cme, iseq, args: send_args, jit_entry_idx, state: send_state, exit_state: state, block: send_block })));
            match join_block {
                Some(join_block) => { self.push_insn(call_block, Insn::Jump(BranchEdge { target: join_block, args: vec![result] })); }
                None => { self.make_equal_to(insn_id, result); return Some(call_block); }
            }
        }
        let join_block = join_block.unwrap();
        let mut fallback = send_insn.clone();
        if let Insn::Send { reason, .. } = &mut fallback { *reason = SendNameMiss; }
        let fallback = self.push_insn(block, fallback);
        self.push_insn(block, Insn::Jump(BranchEdge { target: join_block, args: vec![fallback] }));
        let result = self.push_insn(join_block, Insn::Param);
        self.insn_types[result] = types::BasicObject;
        self.make_equal_to(insn_id, result);
        Some(join_block)
    }

    /// Compute the block handler that `foo(&block_arg)` passes when `block_arg` is the block
    /// param proxy or nil: the method frame's block handler for the proxy (what
    /// vm_caller_setup_arg_block() does), or no block for nil. Any other block arg side-exits
    /// to re-profile it. Returns the join block and the raw (CInt64) block handler.
    fn emit_forwarded_block_handler(&mut self, block: BlockId, block_arg: InsnId, state: InsnId) -> (BlockId, InsnId) {
        let proxy_block = self.new_block(u32::MAX);
        let nil_block = self.new_block(u32::MAX);
        let join_block = self.new_block(u32::MAX);
        let proxy = self.push_insn(block, Insn::Const { val: Const::Value(unsafe { rb_block_param_proxy }) });
        let is_proxy = self.push_insn(block, Insn::IsBitEqual { left: block_arg, right: proxy });
        self.push_insn(block, Insn::CondBranch {
            val: is_proxy,
            if_true: BranchEdge { target: proxy_block, args: vec![] },
            if_false: BranchEdge { target: nil_block, args: vec![] },
        });

        // The proxy is only pushed for an unmodified block param, so the block handler of the
        // method frame (the LEP) is still the block.
        let level = get_lvar_level(self.frame_state_iseq(state));
        let lep = self.get_ep(proxy_block, level);
        let frame_block = self.load_field(proxy_block, lep, FieldName::VM_ENV_DATA_INDEX_SPECVAL, SIZEOF_VALUE_I32 * VM_ENV_DATA_INDEX_SPECVAL, types::CInt64);
        self.push_insn(proxy_block, Insn::Jump(BranchEdge { target: join_block, args: vec![frame_block] }));

        // A nil block arg passes no block even if the method frame has one (`block = nil`).
        self.push_insn(nil_block, Insn::GuardBitEquals {
            val: block_arg,
            expected: Const::Value(Qnil),
            reason: Box::new(SideExitReason::BlockArgNotNil),
            state,
            recompile: Some(Recompile),
        });
        let none = self.push_insn(nil_block, Insn::Const { val: Const::CInt64(VM_BLOCK_HANDLER_NONE.into()) });
        self.push_insn(nil_block, Insn::Jump(BranchEdge { target: join_block, args: vec![none] }));

        let block_handler = self.push_insn(join_block, Insn::Param);
        self.insn_types[block_handler] = types::CInt64;
        (join_block, block_handler)
    }

    /// Call Array.__new_with_block (array.rb) for `Array.new(size) { |index| ... }` with a Fixnum
    /// `size`. Array#initialize would yield to the block from C, which pushes a frame and enters
    /// the JIT code of the block on every element. Array.__new_with_block yields from Ruby instead,
    /// so the inliner can inline it with the block like Array#map with a literal block.
    fn try_array_new_with_block(&mut self, block: BlockId, recv: InsnId, cd: *const rb_call_data, cme: *const rb_callable_method_entry_t, args: &[InsnId], blockiseq: IseqPtr, state: InsnId) -> Option<InsnId> {
        let &[size] = args else { return None };
        let mut init_cme: *const rb_callable_method_entry_t = std::ptr::null();
        if !unsafe { rb_zjit_ary_s_new_with_block_p(cme, &mut init_cme) } {
            return None;
        }
        // Array.new(array) { ... } copies the array, and Array.new(size) calls size.to_int.
        if !self.likely_a(size, types::Fixnum, state) {
            return None;
        }
        let array_singleton = unsafe { rb_cArray }.class_of();
        let helper_mid = unsafe { rb_intern(c"__new_with_block".as_ptr()) };
        let helper_cme = unsafe { rb_callable_method_entry(array_singleton, helper_mid) };
        if helper_cme.is_null() || unsafe { get_cme_def_type(helper_cme) } != VM_METHOD_TYPE_ISEQ {
            return None;
        }
        let iseq = unsafe { get_def_iseq_ptr((*helper_cme).def) };
        if unsafe { rb_jit_iseq_builtin_attrs(iseq) } & BUILTIN_ATTR_INLINE_BLOCK == 0 {
            return None;
        }
        let ci = unsafe { (*cd).ci };
        let Ok(call) = self.build_send_direct_args(&CallerArguments::new(&[size], ci), None, iseq, true) else { return None };

        self.push_insn(block, Insn::PatchPoint { invariant: Invariant::MethodRedefined { klass: unsafe { rb_cArray }, method: ID!(initialize), cme: init_cme }, state });
        self.push_insn(block, Insn::PatchPoint { invariant: Invariant::MethodRedefined { klass: array_singleton, method: helper_mid, cme: helper_cme }, state });
        let size = self.coerce_to(block, size, types::Fixnum, state);
        // Array.new raises for a negative or too big size. Side-exit to raise it from the C
        // method, so that the backtrace shows Array.new and Array#initialize, not the helper.
        let unboxed_size = self.push_insn(block, Insn::UnboxFixnum { val: size });
        let zero = self.push_insn(block, Insn::Const { val: Const::CInt64(0) });
        self.push_insn(block, Insn::GuardGreaterEq { left: unboxed_size, right: zero, reason: Box::new(SideExitReason::GuardGreaterEq), state });
        // ARY_MAX_SIZE in array.c
        let max_size = self.push_insn(block, Insn::Const { val: Const::CInt64(i64::MAX / SIZEOF_VALUE as i64 + 1) });
        self.push_insn(block, Insn::GuardLess { left: unboxed_size, right: max_size, reason: Box::new(SideExitReason::GuardLess), state });
        let SendDirectArgs { state: send_state, args: send_args, jit_entry_idx } =
            self.emit_send_direct_args(block, call, &[size], state, state);
        Some(self.try_inline_send_direct(block, Insn::SendDirect(Box::new(SendDirectData {
            recv, cd, cme: helper_cme, iseq, args: send_args, jit_entry_idx, state: send_state, exit_state: state,
            block: Some(BlockHandler::BlockIseq(blockiseq)),
        }))))
    }

    /// Specialize a send whose receiver classes vary but all resolve to one ISEQ method, e.g. a
    /// method of a superclass called on instances of many subclasses, or a singleton method of a
    /// base class called on many subclasses. Instead of a class guard, check at run time that the
    /// method cache of the receiver's class holds the same method entry, and call it directly.
    /// This is the method-guarded call that HotSpot and V8 use when a call site is megamorphic in
    /// receiver types but monomorphic in its target. A miss, including an uncached class, falls
    /// back to the original send, which fills the cache.
    fn try_send_direct_on_method_entry(&mut self, block: BlockId, insn_id: InsnId, summary: &TypeDistributionSummary, state: InsnId) -> Option<BlockId> {
        let send_insn = self.resolve(insn_id).insn(self).clone();
        let Insn::Send { recv, cd, block: send_block, ref args, caller_splat_length: None, reason, .. } = send_insn else { return None };
        let has_block = match send_block {
            None => false,
            Some(BlockHandler::BlockIseq(_)) => true,
            Some(_) => return None,
        };
        let ci = unsafe { (*cd).ci };
        let flags = unsafe { rb_vm_ci_flag(ci) };
        if reason == SendMethodEntryMiss || unspecializable_call_type(flags) {
            return None;
        }

        // Every profiled receiver class must resolve to the same method entry. The fallback of a
        // polymorphic dispatch only sees classes outside the profile, though. They are more likely
        // to inherit a method that several profiled classes share than one overridden by a single
        // class, e.g. Kernel#nil? rather than NilClass#nil?, so check for the most shared one.
        //
        // A module method resolves to a different method entry in each class that includes the
        // module, though. If the profiled classes agree on the method definition, check for that
        // instead, which is only valid for a method that can't tell its method entry apart.
        let mid = unsafe { vm_ci_mid(ci) };
        // Profiles of one class with different shapes or flags count as one class.
        let mut classes: Vec<VALUE> = vec![];
        for profiled_type in summary.buckets().iter().filter(|profiled_type| !profiled_type.is_empty()) {
            if !classes.contains(&profiled_type.class()) {
                classes.push(profiled_type.class());
            }
        }
        let mut cmes: Vec<(*const rb_callable_method_entry_t, VALUE, usize)> = vec![];
        let mut defs: Vec<(*const rb_method_definition_t, *const rb_callable_method_entry_t, VALUE, usize)> = vec![];
        // Receivers whose class is a singleton class aren't profiled, e.g. a logger extended with a
        // module. If the profile saw nothing else, check for the method entry that the call cache
        // of the call site holds, which the last receiver called.
        let mut lookups: Vec<(VALUE, *const rb_callable_method_entry_t)> = classes.iter()
            .map(|&klass| (klass, unsafe { rb_callable_method_entry(klass, mid) })).collect();
        if lookups.is_empty() && reason != SendPolymorphicFallback {
            let cme = unsafe { rb_zjit_call_data_cme(cd) };
            if cme.is_null() {
                return None;
            }
            lookups.push((unsafe { (*cme).owner }, cme));
        }
        for (klass, cme) in lookups {
            if cme.is_null() {
                return None;
            }
            match cmes.iter_mut().find(|(known, _, _)| *known == cme) {
                Some((_, _, count)) => *count += 1,
                None => cmes.push((cme, klass, 1)),
            }
            let def = unsafe { (*cme).def };
            match defs.iter_mut().find(|(known, _, _, _)| *known == def) {
                Some((_, _, _, count)) => *count += 1,
                None => defs.push((def, cme, klass, 1)),
            }
        }
        // The method entry or definition of the most classes, preferring the most frequent receiver class on a tie
        let best_cme = cmes.iter().rev().max_by_key(|(_, _, count)| *count).copied();
        let best_def = defs.iter().rev().max_by_key(|(_, _, _, count)| *count).copied();
        let ((lookup_cme, klass, _), match_def) = match (best_cme, best_def) {
            (Some(best_cme), _) if cmes.len() == 1 => (best_cme, false),
            (Some(best_cme), _) if reason == SendPolymorphicFallback && best_cme.2 >= 2 => (best_cme, false),
            (_, Some((_, cme, klass, count))) if defs.len() == 1 || (reason == SendPolymorphicFallback && count >= 2) => ((cme, klass, count), true),
            _ => return None,
        };
        match (unsafe { METHOD_ENTRY_VISI(lookup_cme) }, flags & VM_CALL_FCALL != 0) {
            (METHOD_VISI_PUBLIC, _) | (METHOD_VISI_PRIVATE, true) | (METHOD_VISI_PROTECTED, true) => {}
            _ => return None,
        }
        let mut cme = unsafe { rb_check_overloaded_cme(lookup_cme, ci) };
        while unsafe { get_cme_def_type(cme) } == VM_METHOD_TYPE_ALIAS {
            cme = unsafe { rb_aliased_callable_method_entry(cme) };
        }
        enum Target { Iseq(IseqPtr, SendDirectCall), Ivar(ID), Cfunc }
        let target = match unsafe { get_cme_def_type(cme) } {
            VM_METHOD_TYPE_ISEQ => {
                let iseq = unsafe { get_def_iseq_ptr((*cme).def) };
                // The frame of the call gets the expected method entry, so e.g. `super` would search the wrong class.
                if match_def && crate::codegen::iseq_may_observe_method_entry(iseq) {
                    return None;
                }
                let Ok(call) = self.build_send_direct_args(&CallerArguments::new(args, ci), None, iseq, has_block) else { return None };
                Target::Iseq(iseq, call)
            }
            _ if match_def && unsafe { get_cme_def_type(cme) } != VM_METHOD_TYPE_IVAR => return None,
            VM_METHOD_TYPE_BMETHOD if !has_block => {
                let procv = unsafe { rb_get_def_bmethod_proc((*cme).def) };
                let proc_block = unsafe { (*rb_jit_get_proc_ptr(procv)).block.as_ref() };
                if proc_block.type_() != block_type_iseq {
                    return None;
                }
                let iseq = unsafe { *proc_block.as_.captured.as_ref().code.iseq.as_ref() };
                let Ok(call) = self.build_send_direct_args(&CallerArguments::new(args, ci), None, iseq, has_block) else { return None };
                // A Proc that isn't shareable can only be called from the Ractor that defined it.
                if !procv.shareable_p() && !self.assume_single_ractor_mode(block, state) {
                    return None;
                }
                Target::Iseq(iseq, call)
            }
            VM_METHOD_TYPE_IVAR if !has_block && args.is_empty() => Target::Ivar(unsafe { get_cme_def_body_attr_id(cme) }),
            VM_METHOD_TYPE_CFUNC if !unspecializable_c_call_type(flags) && !unsafe { rb_zjit_method_tracing_currently_enabled() } => {
                let cfunc_argc = unsafe { get_mct_argc(get_cme_def_body_cfunc(cme)) };
                if cfunc_argc != -1 && usize::try_from(cfunc_argc) != Ok(args.len()) {
                    return None;
                }
                Target::Cfunc
            }
            _ => return None,
        };

        // Recompile when the method entry is invalidated, e.g. by a redefinition in a subclass,
        // which replaces the entry of the superclass. So the entry is valid wherever this code
        // runs, and a class whose method cache has it calls it. A class that doesn't have the
        // entry cached takes the fallback, which fills the cache.
        self.push_insn(block, Insn::PatchPoint { invariant: Invariant::MethodRedefined { klass, method: mid, cme: lookup_cme }, state });
        let mid_opnd = self.push_insn(block, Insn::Const { val: Const::Value(unsafe { rb_id2sym(mid) }) });
        // Qfalse is never the class of an object, so a new cache misses.
        let klass_cache = Box::new(KlassCache([Qfalse; KLASS_CACHE_SIZE]));
        let klass_cache_opnd = self.push_insn(block, Insn::Const { val: Const::CPtr(klass_cache.0.as_ptr() as *const u8) });
        self.klass_caches.borrow_mut().push(klass_cache);
        let cache_owner = self.push_insn(block, Insn::Const { val: Const::Value(VALUE::from(self.iseq)) });
        let expected_cme = self.push_insn(block, Insn::Const { val: Const::Value(VALUE::from(lookup_cme)) });
        let match_def_opnd = self.push_insn(block, Insn::Const { val: Const::CBool(match_def) });
        let call_block = self.new_block(u32::MAX);
        let miss_block = self.new_block(u32::MAX);
        let join_block = self.new_block(u32::MAX);
        let lookup_block = self.new_block(u32::MAX);

        // Check the cached class inline, so a hit makes no call. Immediates, which have no
        // class pointer to load, check it in rb_zjit_cached_cme().
        let mut cache_block = block;
        if !self.type_of(recv).is_subtype(types::HeapBasicObject) {
            cache_block = self.new_block(u32::MAX);
            self.push_insn(block, Insn::CondBranchHasType(Box::new(CondBranchHasTypeData {
                val: recv,
                expected: types::HeapBasicObject,
                if_true: BranchEdge { target: cache_block, args: vec![] },
                if_false: BranchEdge { target: lookup_block, args: vec![] },
            })));
        }
        let recv_klass = self.load_field(cache_block, recv, FieldName::RBASIC_KLASS, RUBY_OFFSET_RBASIC_KLASS, types::CUInt64);
        let cached_klass = self.push_insn(cache_block, Insn::LoadKlassCacheEntry { cache: klass_cache_opnd, klass: recv_klass });
        let is_cached = self.push_insn(cache_block, Insn::IsBitEqual { left: recv_klass, right: cached_klass });
        self.push_insn(cache_block, Insn::CondBranch {
            val: is_cached,
            if_true: BranchEdge { target: call_block, args: vec![] },
            if_false: BranchEdge { target: lookup_block, args: vec![] },
        });

        let recv_cme = self.push_insn(lookup_block, Insn::CCall {
            cfunc: rb_zjit_cached_cme as *const u8,
            recv,
            args: vec![mid_opnd, klass_cache_opnd, cache_owner, expected_cme, match_def_opnd],
            name: ID!(rb_zjit_cached_cme),
            owner: Qnil,
            // A method entry, or 0 if the class doesn't have it cached
            return_type: types::RubyValue,
            elidable: false,
        });
        let is_expected = self.push_insn(lookup_block, Insn::IsBitEqual { left: recv_cme, right: expected_cme });
        self.push_insn(lookup_block, Insn::CondBranch {
            val: is_expected,
            if_true: BranchEdge { target: call_block, args: vec![] },
            if_false: BranchEdge { target: miss_block, args: vec![] },
        });

        let result = match target {
            Target::Iseq(iseq, call) => {
                let SendDirectArgs { state: send_state, args: send_args, jit_entry_idx } =
                    self.emit_send_direct_args(call_block, call, args, state, state);
                self.try_inline_send_direct(call_block, Insn::SendDirect(Box::new(SendDirectData { recv, cd, cme, iseq, args: send_args, jit_entry_idx, state: send_state, exit_state: state, block: send_block })))
            }
            Target::Ivar(id) => self.push_insn(call_block, Insn::GetIvar { self_val: recv, id, ic: std::ptr::null(), state }),
            Target::Cfunc => self.emit_cfunc_call_on_method_entry(call_block, recv, cd, cme, send_block, args, state),
        };
        self.push_insn(call_block, Insn::Jump(BranchEdge { target: join_block, args: vec![result] }));

        let mut fallback = send_insn.clone();
        if let Insn::Send { reason, .. } = &mut fallback { *reason = SendMethodEntryMiss; }
        let fallback = self.push_insn(miss_block, fallback);
        self.push_insn(miss_block, Insn::Jump(BranchEdge { target: join_block, args: vec![fallback] }));

        let result = self.push_insn(join_block, Insn::Param);
        self.insn_types[result] = types::BasicObject;
        self.make_equal_to(insn_id, result);
        Some(join_block)
    }

    /// Call the C method `cme` for a receiver whose class is only known to resolve to it.
    fn emit_cfunc_call_on_method_entry(&mut self, block: BlockId, recv: InsnId, cd: *const rb_call_data, cme: *const rb_callable_method_entry_t, send_block: Option<BlockHandler>, args: &[InsnId], state: InsnId) -> InsnId {
        let cfunc = unsafe { get_cme_def_body_cfunc(cme) };
        let cfunc_argc = unsafe { get_mct_argc(cfunc) };
        let cfunc_ptr = unsafe { get_mct_func(cfunc) }.cast();
        let name = unsafe { (*cme).called_id };
        let props = ZJITState::get_method_annotations().get_cfunc_properties(cme).unwrap_or_default();
        let no_block = send_block.is_none();
        let elidable = no_block && props.elidable;
        let owner = unsafe { (*cme).owner };
        self.push_insn(block, Insn::PatchPoint { invariant: Invariant::NoTracePoint, state });
        if no_block {
            // Annotated methods expect a receiver of their owner's type, which a class guard gives a
            // profiled receiver. Here the receiver's class resolves to `cme`, so it is an instance of
            // the owner when the owner is a class.
            let tmp_block = self.new_block(u32::MAX);
            let inline_recv = if unsafe { RB_TYPE_P(owner, RUBY_T_CLASS) } {
                self.push_insn(tmp_block, Insn::RefineType { val: recv, new_type: Type::from_class_inexact(owner) })
            } else {
                recv
            };
            if let Some(replacement) = (props.inline)(self, tmp_block, inline_recv, args, state) {
                let insns = std::mem::take(&mut self.blocks[tmp_block].insns);
                self.blocks[block].insns.extend(insns);
                self.remove_block(tmp_block);
                if self.type_of(replacement).bit_equal(types::Any) {
                    self.insn_types[replacement] = self.infer_type(replacement);
                }
                return replacement;
            }
            if props.leaf && props.no_gc {
                let ccall = self.push_insn(block, Insn::CCall { cfunc: cfunc_ptr, recv, args: args.to_vec(), name, owner, return_type: props.return_type, elidable });
                self.insn_types[ccall] = self.infer_type(ccall);
                return ccall;
            }
        }
        let call = if cfunc_argc == -1 {
            Insn::CCallVariadic(Box::new(CCallVariadicData { cfunc: cfunc_ptr, recv, args: args.to_vec(), cme, name, state, exit_state: state, return_type: props.return_type, elidable, block: send_block }))
        } else {
            Insn::CCallWithFrame(Box::new(CCallWithFrameData { cd, cfunc: cfunc_ptr, recv, args: args.to_vec(), cme, name, state, exit_state: state, return_type: props.return_type, elidable, block: send_block }))
        };
        let ccall = self.push_insn(block, call);
        self.insn_types[ccall] = self.infer_type(ccall);
        ccall
    }

    fn profile_summary(&self, profiles: &ProfileOracle, recv: InsnId, state: InsnId) -> TypeDistributionSummary {
        let Some(entries) = profiles.get(state) else {
            return TypeDistributionSummary::empty();
        };
        let recv = self.chase_insn(recv);
        for (entry_insn, entry_type_summary) in entries {
            if self.chase_insn(*entry_insn) == recv {
                return entry_type_summary.clone();
            }
        }
        TypeDistributionSummary::empty()
    }

    fn polymorphic_summary(&self, profiles: &ProfileOracle, recv: InsnId, state: InsnId) -> Option<TypeDistributionSummary> {
        let Some(entries) = profiles.get(state) else {
            return None;
        };
        let recv = self.chase_insn(recv);
        for (entry_insn, entry_type_summary) in entries {
            if self.chase_insn(*entry_insn) == recv {
                // Don't split a send by receiver types that resolve methods by the same class
                if (entry_type_summary.is_polymorphic() || entry_type_summary.is_skewed_polymorphic())
                    && Self::single_class_ignoring_slot_size(entry_type_summary.buckets()).is_none() {
                    return Some(entry_type_summary.clone());
                }
                return None;
            }
        }
        None
    }

    /// Interpolate an Integer or a Module like vm_objtostring(): when its #to_s is the original
    /// Integer#to_s or Module#to_s (check_cfunc(), so a refined or redefined #to_s takes the send
    /// path), use rb_fix_to_s(), which returns a shared frozen string for 0..9, or the module's
    /// frozen name. Sending #to_s would allocate a new string.
    fn try_objtostring_cfunc(&mut self, block: BlockId, recv: InsnId, profiled_type: ProfiledType, cd: *const rb_call_data, state: InsnId) -> Option<InsnId> {
        let klass = profiled_type.class();
        let method_id = unsafe { rb_vm_ci_mid((*cd).ci) };
        if profiled_type.is_fixnum() {
            let cme = unsafe { rb_callable_method_entry(klass, method_id) };
            if !unsafe { rb_zjit_cme_is_cfunc(cme, rb_int_to_s as *const c_void) } || !self.assume_no_singleton_classes(block, klass, state) {
                return None;
            }
            self.gen_patch_points_for_optimized_ccall(block, klass, method_id, cme, state);
            let recv = self.push_insn(block, Insn::GuardType { val: recv, guard_type: Type::from_profiled_type(profiled_type), state, recompile: None });
            Some(self.push_insn(block, Insn::FixnumToString { val: recv, state }))
        } else if !self.policy.no_side_exits && !profiled_type.flags().is_immediate() && klass.is_subclass_of(unsafe { rb_cModule }) == ClassRelationship::Subclass {
            let cme = unsafe { rb_callable_method_entry(klass, method_id) };
            if !unsafe { rb_zjit_cme_is_cfunc(cme, rb_mod_to_s as *const c_void) } || !self.assume_no_singleton_classes(block, klass, state) {
                return None;
            }
            self.gen_patch_points_for_optimized_ccall(block, klass, method_id, cme, state);
            let recv = self.push_insn(block, Insn::GuardType { val: recv, guard_type: Type::from_profiled_type(profiled_type), state, recompile: None });
            // rb_mod_name() doesn't allocate. An anonymous module has no name, and its #to_s can
            // call #inspect, so it side-exits and recompiles, and the last version sends #to_s. A
            // temporary name can be a String subclass.
            let name = self.push_insn(block, Insn::CCall {
                cfunc: rb_mod_name as *const u8,
                recv,
                args: vec![],
                name: ID!(rb_mod_name),
                owner: Qnil,
                return_type: types::String.union(types::NilClass),
                elidable: true,
            });
            Some(self.push_insn(block, Insn::GuardType { val: name, guard_type: types::String, state, recompile: Some(Recompile) }))
        } else {
            None
        }
    }

    fn monomorphic_summary(&self, profiles: &ProfileOracle, recv: InsnId, state: InsnId) -> Option<ProfiledType> {
        let Some(entries) = profiles.get(state) else {
            return None;
        };
        let recv = self.chase_insn(recv);
        for (entry_insn, entry_type_summary) in entries {
            if self.chase_insn(*entry_insn) == recv {
                if entry_type_summary.is_monomorphic() {
                    return Some(entry_type_summary.bucket(0));
                }
                return None;
            }
        }
        None
    }

    /// Resolve the receiver type for method dispatch optimization from profile data.
    ///
    /// Returns:
    /// - `Monomorphic`/`SkewedPolymorphic` if we have usable profile data
    /// - `Polymorphic` if the receiver has multiple types
    /// - `Megamorphic`/`SkewedMegamorphic` if the receiver has too many types to optimize
    ///   (SkewedMegamorphic may be optimized in the future, but for now we don't)
    /// - `NoProfile` if we have no type information
    fn resolve_receiver_type_from_profile(&self, recv: InsnId, state: InsnId) -> ReceiverTypeResolution {
        let Some(profiles) = self.profiles.as_ref() else {
            return ReceiverTypeResolution::NoProfile;
        };
        let Some(entries) = profiles.get(state) else {
            return ReceiverTypeResolution::NoProfile;
        };
        let recv = self.chase_insn(recv);

        for (entry_insn, entry_type_summary) in entries {
            if self.chase_insn(*entry_insn) == recv {
                // Method lookup depends only on the class. Strings, Arrays, and Hashes of one class can be profiled
                // as different types when their slot sizes differ, but we don't need to split them.
                if entry_type_summary.is_polymorphic() || entry_type_summary.is_skewed_polymorphic() {
                    if let Some(profiled_type) = Self::single_class_ignoring_slot_size(entry_type_summary.buckets()) {
                        return ReceiverTypeResolution::Monomorphic { profiled_type };
                    }
                }
                if entry_type_summary.is_monomorphic() {
                    let profiled_type = entry_type_summary.bucket(0);
                    return ReceiverTypeResolution::Monomorphic { profiled_type };
                } else if entry_type_summary.is_skewed_polymorphic() {
                    let profiled_type = entry_type_summary.bucket(0);
                    return ReceiverTypeResolution::SkewedPolymorphic { profiled_type };
                } else if entry_type_summary.is_skewed_megamorphic() {
                    let profiled_type = entry_type_summary.bucket(0);
                    return ReceiverTypeResolution::SkewedMegamorphic { profiled_type };
                } else if entry_type_summary.is_polymorphic() {
                    return ReceiverTypeResolution::Polymorphic;
                } else if entry_type_summary.is_megamorphic() {
                    return ReceiverTypeResolution::Megamorphic;
                }
            }
        }

        ReceiverTypeResolution::NoProfile
    }

    /// If every profiled type is a String, Array, or Hash of the same class and flags, differing
    /// only in its shape ID (which depends on the slot size), return the first one.
    fn single_class_ignoring_slot_size(buckets: &[ProfiledType]) -> Option<ProfiledType> {
        let mut types = buckets.iter().filter(|profiled_type| !profiled_type.is_empty());
        let first = *types.next()?;
        if first.flags().is_immediate() || first.flags().is_t_object()
            || !Type::from_profiled_type(first).is_subtype(types::String.union(types::Array).union(types::Hash)) {
            return None;
        }
        types.all(|other| other.class() == first.class() && other.flags() == first.flags())
            .then_some(first)
    }

    pub fn assume_expected_cfunc(&mut self, block: BlockId, class: VALUE, method_id: ID, cfunc: *mut c_void, state: InsnId) -> bool {
        let cme = unsafe { rb_callable_method_entry(class, method_id) };
        if cme.is_null() { return false; }
        let def_type = unsafe { get_cme_def_type(cme) };
        if def_type != VM_METHOD_TYPE_CFUNC { return false; }
        if unsafe { get_mct_func(get_cme_def_body_cfunc(cme)) } != cfunc {
            return false;
        }
        self.gen_patch_points_for_optimized_ccall(block, class, method_id, cme, state);
        if !self.assume_no_singleton_classes(block, class, state) {
            return false;
        }
        true
    }

    /// Assume that instances of `klass` don't respond to `method`, so that probing for it with
    /// `rb_respond_to()` or `rb_check_funcall()` calls no Ruby method.
    /// * If the method is defined, return `false`.
    /// * If `respond_to?`, `respond_to_missing?`, or `method_missing`, which those probes consult
    ///   for an undefined method, is not the default definition, return `false`.
    /// * Otherwise, if the class has no singleton class descendants, cache the negative lookup in
    ///   a CME and emit MethodRedefined PatchPoints for it and for those hooks.
    pub fn assume_method_not_defined(&mut self, block: BlockId, klass: VALUE, method: ID, state: InsnId) -> bool {
        let cme = unsafe { rb_callable_method_entry_or_negative(klass, method) };
        if cme.is_null() { return false; }
        if !unsafe { rb_zjit_callable_method_entry_is_undefined(cme) } { return false; }
        let hooks = [ID!(respond_to), ID!(respond_to_missing), ID!(method_missing)];
        if !hooks.iter().all(|&hook| unsafe { rb_method_basic_definition_p(klass, hook) } != 0) {
            return false;
        }
        if !self.assume_no_singleton_classes(block, klass, state) { return false; }
        // Cache the negative lookup
        self.push_insn(block, Insn::PatchPoint { invariant: Invariant::MethodRedefined { klass, method, cme }, state });
        for hook in hooks {
            let cme = unsafe { rb_callable_method_entry(klass, hook) };
            self.push_insn(block, Insn::PatchPoint { invariant: Invariant::MethodRedefined { klass, method: hook, cme }, state });
        }
        true
    }

    /// Assume that `rb_check_array_type(nil)` returns nil without calling any Ruby method, i.e.
    /// NilClass has no #to_ary and the default #respond_to?, #respond_to_missing?, and #method_missing.
    fn assume_nil_has_no_to_ary(&mut self, block: BlockId, state: InsnId) -> bool {
        let klass = unsafe { rb_cNilClass };
        let to_ary_cme = unsafe { rb_callable_method_entry_or_negative(klass, ID!(to_ary)) };
        if unsafe { get_cme_def_type(to_ary_cme) } != VM_METHOD_TYPE_UNDEF {
            return false;
        }
        let basic_methods = [ID!(respond_to), ID!(respond_to_missing), ID!(method_missing)];
        if basic_methods.iter().any(|&method| unsafe { rb_method_basic_definition_p(klass, method) } == 0) {
            return false;
        }
        self.push_insn(block, Insn::PatchPoint { invariant: Invariant::MethodRedefined { klass, method: ID!(to_ary), cme: to_ary_cme }, state });
        for method in basic_methods {
            let cme = unsafe { rb_callable_method_entry(klass, method) };
            self.push_insn(block, Insn::PatchPoint { invariant: Invariant::MethodRedefined { klass, method, cme }, state });
        }
        true
    }

    pub fn likely_a(&self, val: InsnId, ty: Type, state: InsnId) -> bool {
        if self.type_of(val).is_subtype(ty) {
            return true;
        }
        if let Some(profiled_type) = self.profiled_type_of_at(val, state) {
            if Type::from_profiled_type(profiled_type).is_subtype(ty) {
                return true;
            }
        }
        // A polymorphic profile is still likely a `ty` if every type it saw is one, e.g. a
        // String and a String subclass for `ty` = String.
        self.profiled_type_union_at(val, state).is_some_and(|union| union.is_subtype(ty))
    }

    /// Union of the types in `insn`'s profile at `state`, if the profile saw all of its types
    /// (i.e. it is not megamorphic).
    fn profiled_type_union_at(&self, insn: InsnId, state: InsnId) -> Option<Type> {
        let summary = self.profile_summary(self.profiles.as_ref()?, insn, state);
        if !(summary.is_monomorphic() || summary.is_polymorphic() || summary.is_skewed_polymorphic()) {
            return None;
        }
        summary.buckets().iter().filter(|profiled_type| !profiled_type.is_empty())
            .map(|&profiled_type| Type::from_profiled_type(profiled_type))
            .reduce(|acc, ty| acc.union(ty))
    }

    /// Guard that `val` is a `guard_type`, unless it is already known to be one.
    pub fn coerce_to(&mut self, block: BlockId, val: InsnId, guard_type: Type, state: InsnId) -> InsnId {
        if self.is_a(val, guard_type) { return val; }
        self.guard_type_recompile(block, val, guard_type, state, Recompile)
    }

    pub fn guard_type_recompile(&mut self, block: BlockId, val: InsnId, guard_type: Type, state: InsnId, recompile: Recompile) -> InsnId {
        let result = self.push_insn(block, Insn::GuardType { val, guard_type, state, recompile: Some(recompile) });
        self.insn_types[result] = self.infer_type(result);
        result
    }

    fn count_complex_call_features(&mut self, block: BlockId, send: InsnId, ci_flags: c_uint, state: InsnId) {
        use Counter::*;
        if 0 != ci_flags & VM_CALL_ARGS_SPLAT {
            self.count_send(block, send, complex_arg_pass_caller_splat);
            self.count_caller_splat_profile(block, send, state);
        }
        if 0 != ci_flags & VM_CALL_ARGS_BLOCKARG  { self.count_send(block, send, complex_arg_pass_caller_blockarg);   }
        if 0 != ci_flags & VM_CALL_KWARG          { self.count_send(block, send, complex_arg_pass_caller_kwarg);      }
        if 0 != ci_flags & VM_CALL_KW_SPLAT       { self.count_send(block, send, complex_arg_pass_caller_kw_splat);   }
        if 0 != ci_flags & VM_CALL_TAILCALL       { self.count_send(block, send, complex_arg_pass_caller_tailcall);   }
        if 0 != ci_flags & VM_CALL_SUPER          { self.count_send(block, send, complex_arg_pass_caller_super);      }
        if 0 != ci_flags & VM_CALL_ZSUPER         { self.count_send(block, send, complex_arg_pass_caller_zsuper);     }
        if 0 != ci_flags & VM_CALL_FORWARDING     { self.count_send(block, send, complex_arg_pass_caller_forwarding); }
    }

    fn count_caller_splat_profile(&mut self, block: BlockId, send: InsnId, state: InsnId) {
        let (iseq, insn_idx) = {
            let frame_state = self.frame_state_ref(state);
            (frame_state.iseq, frame_state.insn_idx)
        };
        let summary = get_or_create_iseq_payload(iseq).profile.get_splat_length_summary(insn_idx);
        let counter = match summary {
            None => Counter::caller_splat_profile_no_profiles,
            Some(summary) if summary.is_monomorphic() => Counter::caller_splat_profile_monomorphic,
            Some(summary) if summary.is_polymorphic() => Counter::caller_splat_profile_polymorphic,
            Some(summary) if summary.is_skewed_polymorphic() => Counter::caller_splat_profile_skewed_polymorphic,
            Some(summary) if summary.is_megamorphic() => Counter::caller_splat_profile_megamorphic,
            Some(summary) if summary.is_skewed_megamorphic() => Counter::caller_splat_profile_skewed_megamorphic,
            Some(_) => unreachable!(),
        };
        self.count_send(block, send, counter);
    }

    pub fn try_inline_object_alloc(&mut self, block: BlockId, recv: InsnId, state: InsnId) -> Option<InsnId> {
        let recv_type = self.type_of(recv);
        if recv_type.is_subtype(types::Class) {
            if let Some(class) = recv_type.ruby_object() {
                // See class_get_alloc_func in object.c; if the class isn't initialized, is
                // a singleton class, or has a custom allocator, ObjectAlloc might raise an
                // exception or run arbitrary code.
                if class_has_leaf_allocator(class) {
                    return Some(self.push_insn(block, Insn::ObjectAllocClass { class, state }));
                }
            }
        }
        None
    }

    pub fn load_rbasic_flags(&mut self, block: BlockId, recv: InsnId) -> InsnId {
        // Technically this also includes the shape (_shape_id) because the (shape, flags) tuple is
        // a (u32, u32) inside a u64 at RUBY_OFFSET_RBASIC_FLAGS (offset 0). It's fine to load the
        // shape alongside the flags, but make sure not to *store* the shape accidentally by
        // writing a u64.
        self.load_field(block, recv, FieldName::RBASIC_FLAGS, RUBY_OFFSET_RBASIC_FLAGS, types::CUInt64)
    }

    fn load_ep_flags(&mut self, block: BlockId, ep: InsnId) -> InsnId {
        self.load_ep_env_field(block, ep, FieldName::VM_ENV_DATA_INDEX_FLAGS, VM_ENV_DATA_INDEX_FLAGS as i32, types::CUInt64)
    }

    fn load_ep_env_field(&mut self, block: BlockId, ep: InsnId, id: FieldName, index: i32, return_type: Type) -> InsnId {
        self.load_field(block, ep, id, SIZEOF_VALUE_I32 * index, return_type)
    }

    pub fn guard_not_frozen(&mut self, block: BlockId, recv: InsnId, state: InsnId) {
        let flags = self.load_rbasic_flags(block, recv);
        self.push_insn(block, Insn::GuardNoBitsSet { val: flags, mask: Const::CUInt64(RUBY_FL_FREEZE as u64), mask_name: Some(ID!(RUBY_FL_FREEZE)), reason: Box::new(SideExitReason::GuardNotFrozen), state });
    }

    pub fn guard_not_shared(&mut self, block: BlockId, recv: InsnId, state: InsnId) {
        let flags = self.load_rbasic_flags(block, recv);
        self.push_insn(block, Insn::GuardNoBitsSet { val: flags, mask: Const::CUInt64(RUBY_ELTS_SHARED as u64), mask_name: Some(ID!(RUBY_ELTS_SHARED)), reason: Box::new(SideExitReason::GuardNotShared), state });
    }

    /// `iseq` is the ISEQ that `ep_offset` is relative to, which is the ISEQ that
    /// produced the bytecode being translated. When `add_iseq_to_hir` runs for the
    /// top-level compile that is `self.iseq`, but when it runs as part of inlining
    /// it is the callee being inlined, not `self.iseq` (which is the outer caller).
    /// Decoding the offset against the wrong ISEQ trips `ep_offset_to_local_idx`'s
    /// `local_idx < local_table_size` assertion whenever the two ISEQs disagree on
    /// `local_table_size`, so callers thread the active ISEQ through explicitly.
    fn get_local_from_ep(
        &mut self,
        block: BlockId,
        iseq: IseqPtr,
        ep: InsnId,
        ep_offset: u32,
        level: u32,
        return_type: Type,
    ) -> InsnId {
        let local_id = get_local_var_id(iseq, level, ep_offset);
        let ep_offset = i32::try_from(ep_offset)
            .unwrap_or_else(|_| panic!("Could not convert ep_offset {ep_offset} to i32"));
        let offset = -(SIZEOF_VALUE_I32 * ep_offset);

        self.load_field(block, ep, local_id.into(), offset, return_type)
    }

    /// See `get_local_from_ep` for why `iseq` is threaded through explicitly rather
    /// than read from `self.iseq`.
    fn get_local_from_sp(
        &mut self,
        block: BlockId,
        iseq: IseqPtr,
        sp: InsnId,
        ep_offset: u32,
        return_type: Type,
    ) -> InsnId {
        let local_id = get_local_var_id(iseq, 0, ep_offset);
        let ep_offset = i32::try_from(ep_offset)
            .unwrap_or_else(|_| panic!("Could not convert ep_offset {ep_offset} to i32"));
        let offset = -(SIZEOF_VALUE_I32 * (ep_offset + 1));

        self.load_field(block, sp, local_id.into(), offset, return_type)
    }

    /// Try to inline a builtin call into HIR. When inlining fails and we really do emit the
    /// `InvokeBuiltin`, we also emit spills for locals so `Primitive.cexpr!` and friends can read
    /// all Ruby locals as C locals.
    fn try_inline_invoke_builtin(&mut self, block: BlockId, mut insn: Insn) -> InsnId {
        let Insn::InvokeBuiltin { bf, recv, ref args, state, leaf, .. } = insn else {
            panic!("try_inline_invoke_builtin called with non-InvokeBuiltin instruction");
        };
        let props = ZJITState::get_method_annotations().get_builtin_properties(bf).unwrap_or_default();
        // Try inlining the cfunc into HIR
        let tmp_block = self.new_block(u32::MAX);
        if let Some(replacement) = (props.inline)(self, tmp_block, recv, &args, state) {
            // Copy contents of tmp_block to block
            assert_ne!(block, tmp_block);
            let insns = std::mem::take(&mut self.blocks[tmp_block].insns);
            self.blocks[block].insns.extend(insns);
            self.count(block, Counter::inline_cfunc_optimized_send_count);
            if self.type_of(replacement).bit_equal(types::Any) {
                // Not set yet; infer type
                self.insn_types[replacement] = self.infer_type(replacement);
            }
            self.remove_block(tmp_block);
            return replacement;
        }
        // We're really calling the builtin, so put the locals it can read in memory.
        if !leaf {
            let pre_call_state = self.frame_state(state);
            let mut all_locals = LocalSet::with_capacity(pre_call_state.locals.len());
            all_locals.insert_all();
            let ep_escaped = iseq_ep_escaped(pre_call_state.iseq);
            if let Some(spilled_state) = self.spill_locals(block, &pre_call_state, all_locals, ep_escaped) {
                let Insn::InvokeBuiltin { state, .. } = &mut insn else { unreachable!() };
                *state = spilled_state;
            }
        }
        self.push_insn(block, insn)
    }

    /// Try trivially inlining the method. If we can't, emit a SendDirect instruction instead and
    /// leave it to the general-purpose inliner to handle.
    fn try_inline_send_direct(&mut self, block: BlockId, insn: Insn) -> InsnId {
        let Insn::SendDirect(data) = &insn else {
            panic!("try_inline_send_direct called with non-SendDirect instruction");
        };
        let recv = data.recv;
        let iseq = data.iseq;
        let cd = data.cd;
        let state = data.state;
        let args = &data.args;
        // The trivial inliner runs first to handle simple cases (constant returns,
        // parameter returns, etc.) without frame push/pop overhead. The general
        // inliner then handles more complex methods that require full inlining.
        let call_info = unsafe { (*cd).ci };
        let ci_flags = unsafe { vm_ci_flag(call_info) };
        // .send call is not currently supported for builtins
        if ci_flags & VM_CALL_OPT_SEND != 0 {
            return self.push_insn(block, insn);
        }
        let Some(value) = iseq_get_return_value(iseq, None, ci_flags) else {
            return self.push_insn(block, insn);
        };
        match value {
            IseqReturn::LocalVariable(idx) => {
                self.count(block, Counter::inline_iseq_optimized_send_count);
                args[idx as usize]
            }
            IseqReturn::Value(value) => {
                self.count(block, Counter::inline_iseq_optimized_send_count);
                self.push_insn(block, Insn::Const { val: Const::Value(value) })
            }
            IseqReturn::Receiver => {
                self.count(block, Counter::inline_iseq_optimized_send_count);
                recv
            }
            IseqReturn::InvokeLeafBuiltin(bf, return_type) => {
                self.count(block, Counter::inline_iseq_optimized_send_count);
                self.try_inline_invoke_builtin(block, Insn::InvokeBuiltin {
                    bf,
                    recv,
                    args: vec![recv],
                    state,
                    leaf: true,
                    return_type,
                })
            }
        }
    }

    /// Check protected visibility only after committing to an optimized send.
    fn guard_protected_send(&mut self, block: BlockId, defined_class: Option<VALUE>, state: InsnId) {
        let Some(defined_class) = defined_class else { return };
        let Some(caller_self) = self.frame_self(block, state) else {
            panic!("protected send specialized without the caller self");
        };
        // IsA constants cannot be internal ICLASS objects.
        let defined_class = if defined_class.builtin_type() == RUBY_T_ICLASS { defined_class.class_of() } else { defined_class };
        let class = self.push_insn(block, Insn::Const { val: Const::Value(defined_class) });
        let allowed = self.push_insn(block, Insn::IsA { val: caller_self, class });
        self.push_insn(block, Insn::GuardBitEquals {
            val: allowed,
            expected: Const::Value(Qtrue),
            reason: Box::new(SideExitReason::ProtectedCheckFailed),
            state,
            recompile: None,
        });
    }

    /// Rewrite eligible Send opcodes into SendDirect
    /// opcodes if we know the target ISEQ statically. This removes run-time method lookups and
    /// opens the door for inlining.
    /// Also try and inline constant caches, specialize object allocations, and more.
    fn type_specialize(&mut self) {
        let send_counters = std::mem::take(&mut self.send_counters);
        for block in self.reverse_post_order() {
            // Specializing an instruction may split `block`; the rest of the old instructions
            // are then pushed onto its join block.
            let mut block = block;
            let old_insns = std::mem::take(&mut self.blocks[block].insns);
            assert!(self.blocks[block].insns.is_empty());
            for insn_id in old_insns {
                // Retry dynamic sends without accumulating counters from previous attempts.
                // Keep counters for successful replacements, even if an inlined call's
                // return value resolves to another dynamic send.
                if send_counters.get(&insn_id).is_some_and(|&send|
                    self.find_id(send) == send && self.insns[send].is_send()
                ) {
                    continue;
                }
                let resolved = self.resolve(insn_id);
                if self.try_fuse_string_aref_ord(block, resolved.0) {
                    continue;
                }
                match resolved.insn(self) {
                    &Insn::Send { mut recv, cd, state, block: send_block, caller_splat_length, reason, .. } => {
                        let mut has_block = send_block.is_some();
                        // The fallback of a polymorphic dispatch sees receiver classes outside the profile.
                        if reason == SendPolymorphicFallback {
                            if let Some(summary) = self.profiles.as_ref().and_then(|profiles| self.polymorphic_summary(profiles, recv, state)) {
                                if let Some(next_block) = self.try_send_direct_on_method_entry(block, insn_id, &summary, state) {
                                    block = next_block;
                                    continue;
                                }
                            }
                        }
                        let (klass, profiled_type) = match self.resolve_receiver_type(recv, self.type_of(recv), state) {
                            ReceiverTypeResolution::StaticallyKnown { class } => (class, None),
                            ReceiverTypeResolution::Monomorphic { profiled_type }
                            | ReceiverTypeResolution::SkewedPolymorphic { profiled_type } => (profiled_type.class(), Some(profiled_type)),
                            resolution @ (ReceiverTypeResolution::SkewedMegamorphic { .. }
                            | ReceiverTypeResolution::Megamorphic
                            | ReceiverTypeResolution::Polymorphic) => {
                                // Polymorphic sends that weren't split by receiver class, e.g. `!=`, and
                                // megamorphic sends may still call one method.
                                if let Some(summary) = self.profiles.as_ref().map(|profiles| self.profile_summary(profiles, recv, state)) {
                                    if let Some(next_block) = self.try_send_direct_on_method_entry(block, insn_id, &summary, state) {
                                        block = next_block;
                                        continue;
                                    }
                                }
                                let reason = if matches!(resolution, ReceiverTypeResolution::Polymorphic) { SendPolymorphic } else { SendMegamorphic };
                                self.set_dynamic_send_reason(insn_id, reason);
                                self.push_insn_id(block, insn_id);
                                continue;
                            }
                            ReceiverTypeResolution::NoProfile => {
                                self.set_dynamic_send_reason(insn_id, SendNoProfiles);
                                self.push_insn_id(block, insn_id);
                                continue;
                            }
                        };
                        let ci = unsafe { (*cd).ci }; // info about the call site

                        let mut flags = unsafe { rb_vm_ci_flag(ci) };

                        let mid = unsafe { vm_ci_mid(ci) };
                        // Do method lookup
                        let mut cme = unsafe { rb_callable_method_entry(klass, mid) };
                        if cme.is_null() {
                            self.set_dynamic_send_reason(insn_id, SendNotOptimizedMethodType(MethodType::Null));
                            self.push_insn_id(block, insn_id); continue;
                        }
                        // Load an overloaded cme if applicable. See vm_search_cc().
                        // It allows you to use a faster ISEQ if possible.
                        cme = unsafe { rb_check_overloaded_cme(cme, ci) };
                        let visibility = unsafe { METHOD_ENTRY_VISI(cme) };
                        let protected_class = match (visibility, flags & VM_CALL_FCALL != 0) {
                            (METHOD_VISI_PUBLIC, _) => None,
                            (METHOD_VISI_PRIVATE, true) => None,
                            (METHOD_VISI_PROTECTED, true) => None,
                            (METHOD_VISI_PROTECTED, false) if self.frame_state_ref(state).caller().is_none_or(|caller| self.inline_frame_selfs.contains_key(&caller))
                                && !matches!(unsafe { get_cme_def_type(cme) }, VM_METHOD_TYPE_REFINED | VM_METHOD_TYPE_ALIAS) => {
                                // The VM checks the actual caller self, not the receiver or
                                // the ISEQ owner. In an inlined frame, that's the receiver or
                                // the captured self that pushed the frame, not the CFP self of
                                // this function. Protected aliases and refinements stay dynamic.
                                Some(unsafe { (*cme).defined_class })
                            }
                            _ => {
                                self.set_dynamic_send_reason(insn_id, SendNotOptimizedNeedPermission);
                                self.push_insn_id(block, insn_id); continue;
                            }
                        };
                        // Guard the lookup entry: re-aliasing invalidates it, not the resolved target.
                        let lookup_cme = cme;
                        let mut def_type = unsafe { get_cme_def_type(cme) };
                        while def_type == VM_METHOD_TYPE_ALIAS {
                            cme = unsafe { rb_aliased_callable_method_entry(cme) };
                            def_type = unsafe { get_cme_def_type(cme) };
                        }
                        // A ZSUPER entry, e.g. made by `private_class_method :new`, changes only the
                        // visibility of the method of the superclass. Call that like vm_call_zsuper(),
                        // which doesn't check its visibility, and guard it like a super target.
                        if def_type == VM_METHOD_TYPE_ZSUPER {
                            let superclass = unsafe { rb_class_get_superclass(RCLASS_ORIGIN((*cme).defined_class)) };
                            let target = if superclass.nil_p() || superclass == Qfalse || unsafe { RB_TYPE_P(superclass, RUBY_T_ICLASS) } {
                                std::ptr::null()
                            } else {
                                unsafe { rb_callable_method_entry(superclass, mid) }
                            };
                            if target.is_null() || matches!(unsafe { get_cme_def_type(target) }, VM_METHOD_TYPE_ZSUPER | VM_METHOD_TYPE_REFINED) {
                                self.set_dynamic_send_reason(insn_id, SendNotOptimizedMethodType(MethodType::Zsuper));
                                self.push_insn_id(block, insn_id); continue;
                            }
                            self.push_insn(block, Insn::PatchPoint { invariant: Invariant::MethodRedefined { klass: superclass, method: mid, cme: target }, state });
                            cme = target;
                            def_type = unsafe { get_cme_def_type(cme) };
                            while def_type == VM_METHOD_TYPE_ALIAS {
                                cme = unsafe { rb_aliased_callable_method_entry(cme) };
                                def_type = unsafe { get_cme_def_type(cme) };
                            }
                        }

                        if def_type == VM_METHOD_TYPE_OPTIMIZED && unsafe { get_cme_def_body_optimized_type(cme) } == OPTIMIZED_METHOD_TYPE_SEND {
                            if let Some(next_block) = self.try_specialize_send_name(block, insn_id, klass, recv, profiled_type, cme, state) {
                                block = next_block;
                                continue;
                            }
                        }

                        // Check if we can optimize `foo(&block)` to a direct send: `block` is nil
                        // (strip it and send without a block), `block` is monomorphically an
                        // exact-class Proc (pass it through as the callee frame's specval), or `block`
                        // is a static Symbol (pass it through as the specval as well).
                        // `state` keeps referring to the pre-send frame state (block arg still on the
                        // stack). Any guard that side-exits before the call re-executes the `send` in
                        // the interpreter, so it must reconstruct the stack with the block arg present.
                        // Only the direct-send frame setup uses `send_frame_state`, which has the
                        // block arg stripped from the stack.
                        let mut send_block = send_block;
                        let mut send_frame_state = state;
                        let mut args = match resolved.insn(self) {
                            Insn::Send { args, .. } => args.to_vec(),
                            _ => panic!("Expected Send instruction"),
                        };
                        let mut stripped_block_arg = false;
                        let iseq_callee = def_type == VM_METHOD_TYPE_ISEQ;
                        let specializable_cfunc = def_type == VM_METHOD_TYPE_CFUNC && !unspecializable_c_call_type(flags & !VM_CALL_ARGS_BLOCKARG);
                        // Caller splats with a profiled length are expanded below for ISEQ and C callees,
                        // also with a block arg.
                        let block_arg_flags = if caller_splat_length.is_some() && (def_type == VM_METHOD_TYPE_ISEQ || def_type == VM_METHOD_TYPE_CFUNC) {
                            VM_CALL_ARGS_BLOCKARG | VM_CALL_ARGS_SPLAT
                        } else {
                            VM_CALL_ARGS_BLOCKARG
                        };
                        // A `**kw` that is nil, e.g. from anonymous `**` or `...` forwarding without keywords,
                        // passes no keywords like vm_args.c's ignore_keyword_hash_p(), so strip it.
                        let mut stripped_kw_splat = false;
                        if flags & VM_CALL_KW_SPLAT != 0
                            && (def_type == VM_METHOD_TYPE_ISEQ || def_type == VM_METHOD_TYPE_CFUNC)
                            // Don't guard for a send that stays dynamic for other reasons anyway.
                            && !unspecializable_call_type(flags & !(VM_CALL_KW_SPLAT | block_arg_flags)) {
                            let kw_splat_idx = args.len() - 1 - usize::from(flags & VM_CALL_ARGS_BLOCKARG != 0);
                            let kw_splat = args[kw_splat_idx];
                            let statically_nil = self.is_a(kw_splat, types::NilClass);
                            // Unlike a block arg, a `**kw` that is sometimes nil is often a Hash otherwise, so
                            // speculate only on a monomorphic profile.
                            let profiled_nil = matches!(self.resolve_receiver_type_from_profile(kw_splat, state),
                                ReceiverTypeResolution::Monomorphic { profiled_type } if profiled_type.is_nil());
                            if statically_nil || profiled_nil {
                                if !statically_nil {
                                    self.push_insn(block, Insn::GuardBitEquals {
                                        val: kw_splat,
                                        expected: Const::Value(Qnil),
                                        reason: Box::new(SideExitReason::KwSplatNotNil),
                                        state,
                                        recompile: Some(Recompile),
                                    });
                                }
                                let original_argc = args.len();
                                args.remove(kw_splat_idx);
                                flags &= !(VM_CALL_KW_SPLAT | VM_CALL_KW_SPLAT_MUT);
                                stripped_kw_splat = true;
                                let new_state = self.frame_state(send_frame_state).with_replaced_args(&args, original_argc);
                                send_frame_state = self.push_insn(block, Insn::Snapshot { state: Box::new(new_state) });
                            }
                        }
                        // A `**hash` to a callee with only `**kwrest` becomes the kwrest Hash, so take it out of
                        // the arguments and pass it to the callee's kwrest parameter.
                        let mut kwrest_hash = None;
                        if flags & VM_CALL_KW_SPLAT != 0 && def_type == VM_METHOD_TYPE_ISEQ && !unspecializable_call_type(flags & !(VM_CALL_KW_SPLAT | VM_CALL_KW_SPLAT_MUT | block_arg_flags)) {
                            let params = unsafe { get_def_iseq_ptr((*cme).def).params() };
                            if params.flags.has_kwrest() != 0 && params.flags.has_kw() == 0 && params.flags.ruby2_keywords() == 0 && params.flags.forwardable() == 0 {
                                let kw_splat_idx = args.len() - 1 - usize::from(flags & VM_CALL_ARGS_BLOCKARG != 0);
                                let kw_splat = args[kw_splat_idx];
                                if let ReceiverTypeResolution::Monomorphic { profiled_type } = self.resolve_receiver_type_from_profile(kw_splat, state) {
                                    if profiled_type.class() == unsafe { rb_cHash } {
                                        let guarded = self.guard_type_recompile(block, kw_splat, Type::from_profiled_type(profiled_type), state, Recompile);
                                        let original_argc = args.len();
                                        args.remove(kw_splat_idx);
                                        kwrest_hash = Some(KwrestHash {
                                            hash: guarded,
                                            dup: flags & VM_CALL_KW_SPLAT_MUT == 0 && params.flags.anon_kwrest() == 0,
                                        });
                                        flags &= !(VM_CALL_KW_SPLAT | VM_CALL_KW_SPLAT_MUT);
                                        let new_state = self.frame_state(send_frame_state).with_replaced_args(&args, original_argc);
                                        send_frame_state = self.push_insn(block, Insn::Snapshot { state: Box::new(new_state) });
                                    }
                                }
                            }
                        }
                        // A block arg that is the block param proxy (or nil) from `getblockparamproxy`.
                        // Its frame block handler is passed through right before the call.
                        let mut forwarded_block_arg = None;
                        let forwarded_block_param = match (send_block, args.last()) {
                            (Some(BlockHandler::BlockArg), Some(&block_arg)) if self.is_forwarded_block_param(block_arg, state, cme, def_type) => Some(block_arg),
                            _ => None,
                        };
                        if let Some(block_arg) = forwarded_block_param {
                            if unspecializable_call_type(flags & !block_arg_flags) {
                                self.count_complex_call_features(block, insn_id, flags, state);
                                self.set_dynamic_send_reason(insn_id, ComplexArgPass);
                                self.push_insn_id(block, insn_id); continue;
                            }
                            let original_argc = args.len();
                            args.pop();
                            forwarded_block_arg = Some(block_arg);
                            send_block = None;
                            stripped_block_arg = true;
                            let new_state = self.frame_state(send_frame_state).with_replaced_args(&args, original_argc);
                            send_frame_state = self.push_insn(block, Insn::Snapshot { state: Box::new(new_state) });
                        } else if send_block == Some(BlockHandler::BlockArg) && (iseq_callee || specializable_cfunc) {
                            // Reject complex argument passing before emitting any block-arg guard;
                            // a guard in front of a send that stays dynamic gates nothing.
                            if iseq_callee && unspecializable_call_type(flags & !block_arg_flags) {
                                self.count_complex_call_features(block, insn_id, flags, state);
                                self.set_dynamic_send_reason(insn_id, ComplexArgPass);
                                self.push_insn_id(block, insn_id); continue;
                            }
                            // The block arg is the last element in args
                            if let Some(&block_arg) = args.last() {
                                let original_argc = args.len();
                                let statically_nil = self.is_a(block_arg, types::NilClass);
                                let block_arg_profiled_type = self.profiled_type_of_at(block_arg, state);
                                let profiled_nil = block_arg_profiled_type.map_or(false, |pt| pt.is_nil());
                                let statically_static_symbol = self.is_a(block_arg, types::StaticSymbol);
                                let profiled_static_symbol = block_arg_profiled_type.is_some_and(|pt| pt.is_static_symbol());
                                if statically_nil || profiled_nil {
                                    if !statically_nil {
                                        // Guard needed when relying on profiled type. Uses the original
                                        // `state` so a side exit re-executes the send with the block
                                        // arg still on the VM stack.
                                        //
                                        // Recompile on exit so a site that starts seeing non-nil
                                        // blocks re-profiles the block arg and drops this speculation
                                        // (falling back to a dynamic send) instead of paying the guard
                                        // side exit repeatedly. This matches the receiver GuardType
                                        // below.
                                        self.push_insn(block, Insn::GuardBitEquals {
                                            val: block_arg,
                                            expected: Const::Value(Qnil),
                                            reason: Box::new(SideExitReason::BlockArgNotNil),
                                            state,
                                            recompile: Some(Recompile),
                                        });
                                    }
                                    args.pop();
                                    send_block = None;
                                    has_block = false;
                                    stripped_block_arg = true;
                                } else if block_arg_profiled_type.is_some_and(|pt| pt.is_proc()) {
                                    let guarded = self.guard_type_recompile(
                                        block, block_arg,
                                        Type::from_profiled_type(block_arg_profiled_type.unwrap()),
                                        state, Recompile,
                                    );
                                    args.pop();
                                    send_block = Some(BlockHandler::BlockArgProc(guarded));
                                    stripped_block_arg = true;
                                } else if (statically_static_symbol || profiled_static_symbol)
                                    && symbol_to_proc_is_basic()
                                    && !invariants::non_root_box_created()
                                    && !self.policy.no_side_exits
                                    && !get_or_create_iseq_payload(self.frame_state(state).iseq).exited_for_block_arg_refinements
                                {
                                    args.pop();
                                    send_block = Some(BlockHandler::BlockArgSymbol(block_arg));
                                    stripped_block_arg = true;
                                } else if iseq_callee {
                                    self.set_dynamic_send_reason(insn_id, SendBlockArgNotNil);
                                    self.push_insn_id(block, insn_id); continue;
                                }
                                if stripped_block_arg {
                                    let new_state = self.frame_state(send_frame_state).with_replaced_args(&args, original_argc);
                                    send_frame_state = self.push_insn(block, Insn::Snapshot { state: Box::new(new_state) });
                                }
                            }
                        }

                        // If the call site info indicates that the `Function` has overly complex arguments, then do not optimize into a `SendDirect`.
                        // Optimized methods(`VM_METHOD_TYPE_OPTIMIZED`) and C methods handle their own argument constraints (e.g., kw_splat for Proc call).
                        // Mask out ARGS_BLOCKARG only if we've already handled the block arg above.
                        let mut flags_for_check = if stripped_block_arg { flags & !VM_CALL_ARGS_BLOCKARG } else { flags };
                        if def_type == VM_METHOD_TYPE_ISEQ {
                            // Caller splat specialization currently only supports ISEQ callees, so
                            // skip the generic splat rejection here and validate its profile below.
                            flags_for_check &= !VM_CALL_ARGS_SPLAT;
                        }
                        let kw_splat_as_positional = def_type == VM_METHOD_TYPE_ISEQ
                            && self.kw_splat_is_positional_hash(unsafe { get_def_iseq_ptr((*cme).def) }, flags, &args);
                        if kw_splat_as_positional {
                            flags_for_check &= !VM_CALL_KW_SPLAT;
                        }
                        if def_type != VM_METHOD_TYPE_OPTIMIZED && def_type != VM_METHOD_TYPE_CFUNC && unspecializable_call_type(flags_for_check) {
                            self.count_complex_call_features(block, insn_id, flags, state);
                            self.set_dynamic_send_reason(insn_id, ComplexArgPass);
                            self.push_insn_id(block, insn_id); continue;
                        }

                        if def_type == VM_METHOD_TYPE_ISEQ {
                            // TODO(max): Allow non-iseq; cache cme
                            // Only specialize positional-positional calls
                            // TODO(max): Handle other kinds of parameter passing
                            let iseq = unsafe { get_def_iseq_ptr((*cme).def) };
                            let mut caller_args = CallerArguments::new(&args, ci);
                            if forwarded_block_arg.is_some() {
                                // The forwarded block handler is passed like a literal block.
                                caller_args.flags &= !VM_CALL_ARGS_BLOCKARG;
                            }
                            // A forwardable callee takes the callinfo as is, so it can't skip the `**kw`.
                            if stripped_kw_splat && unsafe { iseq.params() }.flags.forwardable() == 0 {
                                caller_args.flags &= !(VM_CALL_KW_SPLAT | VM_CALL_KW_SPLAT_MUT);
                            }
                            if kwrest_hash.is_some() {
                                caller_args.flags &= !(VM_CALL_KW_SPLAT | VM_CALL_KW_SPLAT_MUT);
                                caller_args.kwrest_hash = kwrest_hash;
                            }
                            if kw_splat_as_positional {
                                caller_args.flags &= !(VM_CALL_KW_SPLAT | VM_CALL_KW_SPLAT_MUT);
                            }
                            let caller_splat = if let Some(arg_idx) = caller_args.splat_arg_idx {
                                // Count the profile shape for every caller-splat execution;
                                // complex_arg_pass_caller_splat separately tracks fallbacks.
                                self.count_caller_splat_profile(block, insn_id, state);
                                // A Send without a caller-splat expansion selected by
                                // `add_iseq_to_hir` stays dynamic.
                                let Some(length) = caller_splat_length else {
                                    self.count_send(block, insn_id, Counter::complex_arg_pass_caller_splat);
                                    self.set_dynamic_send_reason(insn_id, ComplexArgPass);
                                    self.push_insn_id(block, insn_id); continue;
                                };
                                Some(CallerSplat {
                                    arg_idx,
                                    array: caller_args.original[arg_idx],
                                    length,
                                })
                            } else {
                                None
                            };
                            let Ok(call) = self.build_send_direct_args(&caller_args, caller_splat, iseq, has_block || forwarded_block_arg.is_some())
                                .inspect_err(|failure| failure.record(self, block, insn_id, SendDirectFallbackContext::Send)) else {
                                self.push_insn_id(block, insn_id); continue;
                            };

                            // Check singleton class assumption first, before emitting other patchpoints
                            if !self.assume_no_singleton_classes(block, klass, state) {
                                self.set_dynamic_send_reason(insn_id, SingletonClassSeen);
                                self.push_insn_id(block, insn_id); continue;
                            }

                            if let Some(caller_splat) = caller_splat {
                                self.emit_caller_splat(block, caller_splat, state);
                                // Count caller-splat executions that take this optimized path.
                                // This is a feature-specific counter, not part of optimized_send_count.
                                self.count(block, Counter::caller_splat_optimized);
                            }

                            let mut send_block = self.gen_guards_for_symbol_block_arg(block, send_block, state);
                            // Add PatchPoint for method redefinition
                            self.push_insn(block, Insn::PatchPoint { invariant: Invariant::MethodRedefined { klass, method: mid, cme: lookup_cme }, state });

                            // Add GuardType for profiled receiver
                            if let Some(profiled_type) = profiled_type {
                                recv = self.push_insn(block, Insn::GuardType { val: recv, guard_type: Type::from_profiled_type(profiled_type), state, recompile: Some(Recompile) });
                                self.insn_types[recv] = self.infer_type(recv);
                            }
                            self.guard_protected_send(block, protected_class, state);

                            if let Some(block_arg) = forwarded_block_arg {
                                let (join_block, block_handler) = self.emit_forwarded_block_handler(block, block_arg, state);
                                block = join_block;
                                send_block = Some(BlockHandler::FrameBlock(block_handler));
                            }
                            let SendDirectArgs { state: send_state, args: send_args, jit_entry_idx } =
                                self.emit_send_direct_args(block, call, &args, send_frame_state, state);
                            let replacement = self.try_inline_send_direct(block, Insn::SendDirect(Box::new(SendDirectData { recv, cd, cme, iseq, args: send_args, jit_entry_idx, state: send_state, exit_state: state, block: send_block })));
                            self.make_equal_to(insn_id, replacement);
                        } else if !has_block && def_type == VM_METHOD_TYPE_BMETHOD {
                            let procv = unsafe { rb_get_def_bmethod_proc((*cme).def) };
                            let proc = unsafe { rb_jit_get_proc_ptr(procv) };
                            let proc_block = unsafe { (*proc).block.as_ref() };
                            // Target ISEQ bmethods. Can't handle for example, `define_method(:foo, &:foo)`
                            // which makes a `block_type_symbol` bmethod.
                            if proc_block.type_() != block_type_iseq {
                                self.set_dynamic_send_reason(insn_id, BmethodNonIseqProc);
                                self.push_insn_id(block, insn_id); continue;
                            }
                            let capture = unsafe { proc_block.as_.captured.as_ref() };
                            let iseq = unsafe { *capture.code.iseq.as_ref() };

                            let caller_args = CallerArguments::new(&args, ci);
                            let Ok(call) = self.build_send_direct_args(&caller_args, None, iseq, has_block)
                                .inspect_err(|failure| failure.record(self, block, insn_id, SendDirectFallbackContext::Send)) else {
                                self.push_insn_id(block, insn_id); continue;
                            };

                            // Patch points:
                            // Check for "defined with an un-shareable Proc in a different Ractor"
                            if !procv.shareable_p() && !self.assume_single_ractor_mode(block, state) {
                                // TODO(alan): Turn this into a ractor belonging guard to work better in multi ractor mode.
                                self.set_dynamic_send_reason(insn_id, SingleRactorModeRequired);
                                self.push_insn_id(block, insn_id); continue;
                            }
                            // Check singleton class assumption first, before emitting other patchpoints
                            if !self.assume_no_singleton_classes(block, klass, state) {
                                self.set_dynamic_send_reason(insn_id, SingletonClassSeen);
                                self.push_insn_id(block, insn_id); continue;
                            }
                            self.push_insn(block, Insn::PatchPoint { invariant: Invariant::MethodRedefined { klass, method: mid, cme: lookup_cme }, state });

                            if let Some(profiled_type) = profiled_type {
                                recv = self.guard_type_recompile(block, recv, Type::from_profiled_type(profiled_type), state, Recompile);
                            }
                            self.guard_protected_send(block, protected_class, state);

                            let SendDirectArgs { state: send_state, args: send_args, jit_entry_idx } =
                                self.emit_send_direct_args(block, call, &args, send_frame_state, state);
                            let replacement = self.try_inline_send_direct(block, Insn::SendDirect(Box::new(SendDirectData { recv, cd, cme, iseq, args: send_args, jit_entry_idx, state: send_state, exit_state: state, block: None })));
                            self.make_equal_to(insn_id, replacement);
                        } else if !has_block && def_type == VM_METHOD_TYPE_IVAR && args.is_empty() {
                            // Check singleton class assumption first, before emitting other patchpoints
                            if !self.assume_no_singleton_classes(block, klass, state) {
                                self.set_dynamic_send_reason(insn_id, SingletonClassSeen);
                                self.push_insn_id(block, insn_id); continue;
                            }

                            self.push_insn(block, Insn::PatchPoint { invariant: Invariant::MethodRedefined { klass, method: mid, cme: lookup_cme }, state });

                            let id = unsafe { get_cme_def_body_attr_id(cme) };
                            if let Some(profiled_type) = profiled_type {
                                recv = self.guard_type_recompile(block, recv, Type::from_profiled_type(profiled_type), state, Recompile);
                                self.guard_protected_send(block, protected_class, state);

                                let replacement = self.try_emit_optimized_getivar(block, recv, id, profiled_type, state).unwrap_or_else(|counter| {
                                    self.count(block, counter);
                                    self.push_insn(block, Insn::GetIvar { self_val: recv, id, ic: std::ptr::null(), state })
                                });
                                self.make_equal_to(insn_id, replacement);
                            } else {
                                self.guard_protected_send(block, protected_class, state);
                                // The class is statically known. Dispatch on the receiver shapes
                                // profiled for that class, falling back to a C call on a miss.
                                let profiled_types: Vec<_> = self.attr_receiver_profiles(recv, klass, state)
                                    .into_iter().filter(|profiled_type| !profiled_type.shape().is_complex()).collect();
                                if profiled_types.is_empty() {
                                    let resolution = self.resolve_receiver_type_from_profile(recv, state);
                                    self.count(block, Self::getivar_fallback_reason(resolution));
                                    let getivar = self.push_insn(block, Insn::GetIvar { self_val: recv, id, ic: std::ptr::null(), state });
                                    self.make_equal_to(insn_id, getivar);
                                } else {
                                    let recv = self.guard_heap(block, recv, state);
                                    let (join_block, result) = self.dispatch_getivar(&profiled_types, block, u32::MAX, recv, id, std::ptr::null(), state, false, Counter::getivar_fallback_shape_miss)
                                        .expect("dispatch_getivar without exits always returns a value");
                                    self.insn_types[result] = types::BasicObject;
                                    block = join_block;
                                    self.make_equal_to(insn_id, result);
                                }
                            }
                        } else if let (false, VM_METHOD_TYPE_ATTRSET, &[val]) = (has_block, def_type, args.as_slice()) {
                            // With a keyword argument, the operand is the keyword's value, but the
                            // method has to receive a Hash of the keywords.
                            if flags & VM_CALL_KWARG != 0 {
                                self.count_complex_call_features(block, insn_id, flags, state);
                                self.set_dynamic_send_reason(insn_id, ComplexArgPass);
                                self.push_insn_id(block, insn_id); continue;
                            }
                            self.push_insn(block, Insn::PatchPoint { invariant: Invariant::MethodRedefined { klass, method: mid, cme: lookup_cme }, state });
                            let id = unsafe { get_cme_def_body_attr_id(cme) };
                            if let Some(profiled_type) = profiled_type {
                                recv = self.guard_type_recompile(block, recv, Type::from_profiled_type(profiled_type), state, Recompile);
                            }
                            self.guard_protected_send(block, protected_class, state);
                            // Dispatch on every profiled shape of the class, including ones that need a
                            // shape transition, and call rb_ivar_set on a miss. The receiver may not be
                            // CFP self, so a shape guard exit could not be fixed by recompiling.
                            let mut specs = vec![];
                            let mut unoptimized_reason = None;
                            for profiled_type in self.attr_receiver_profiles(recv, klass, state) {
                                match self.prepare_optimized_setivar(id, profiled_type) {
                                    Ok(spec) => specs.push(spec),
                                    Err(counter) => { unoptimized_reason.get_or_insert(counter); }
                                }
                            }
                            let unoptimized_reason = unoptimized_reason.unwrap_or(Counter::setivar_fallback_no_profile);
                            if specs.is_empty() {
                                self.count(block, unoptimized_reason);
                                self.push_insn(block, Insn::SetIvar { self_val: recv, id, ic: std::ptr::null(), val, state });
                            } else {
                                let recv = self.guard_heap(block, recv, state);
                                block = self.dispatch_setivar(&specs, None, block, u32::MAX, recv, id, std::ptr::null(), val, state, false, Counter::setivar_fallback_shape_miss)
                                    .expect("dispatch_setivar without exits always continues");
                            }
                            self.make_equal_to(insn_id, val);
                        } else if !has_block && def_type == VM_METHOD_TYPE_OPTIMIZED {
                            let opt_type: OptimizedMethodType = unsafe { get_cme_def_body_optimized_type(cme) }.into();
                            match (opt_type, args.as_slice()) {
                                (OptimizedMethodType::Call, _) => {
                                    // rb_optimized_call doesn't drop a nil or empty keyword splat or convert it
                                    // to a Hash as the interpreter does, so keyword splats take the generic send.
                                    if flags & (VM_CALL_ARGS_SPLAT | VM_CALL_KWARG | VM_CALL_KW_SPLAT) != 0 {
                                        self.count_complex_call_features(block, insn_id, flags, state);
                                        self.set_dynamic_send_reason(insn_id, ComplexArgPass);
                                        self.push_insn_id(block, insn_id); continue;
                                    }
                                    // Check singleton class assumption first, before emitting other patchpoints
                                    if !self.assume_no_singleton_classes(block, klass, state) {
                                        self.set_dynamic_send_reason(insn_id, SingletonClassSeen);
                                        self.push_insn_id(block, insn_id); continue;
                                    }
                                    self.push_insn(block, Insn::PatchPoint { invariant: Invariant::MethodRedefined { klass, method: mid, cme: lookup_cme }, state });
                                    if let Some(profiled_type) = profiled_type {
                                        recv = self.guard_type_recompile(block, recv, Type::from_profiled_type(profiled_type), state, Recompile);
                                    }
                                    self.guard_protected_send(block, protected_class, state);
                                    let invoke_proc = self.push_insn(block, Insn::InvokeProc { recv, args: args.clone(), state });
                                    self.make_equal_to(insn_id, invoke_proc);
                                }
                                (OptimizedMethodType::StructAref, &[]) | (OptimizedMethodType::StructAset, &[_]) => {
                                    // A keyword argument is passed to the setter as a Hash, as for attr_writer
                                    if unspecializable_call_type(flags) || flags & VM_CALL_KWARG != 0 {
                                        self.count_complex_call_features(block, insn_id, flags, state);
                                        self.set_dynamic_send_reason(insn_id, ComplexArgPass);
                                        self.push_insn_id(block, insn_id); continue;
                                    }
                                    let Some(index) = struct_member_index(cme) else {
                                        self.set_dynamic_send_reason(insn_id, OperandTooLarge);
                                        self.push_insn_id(block, insn_id); continue;
                                    };
                                    // Get the profiled type to check if the fields is embedded or heap allocated.
                                    let Some(is_embedded) = self.profiled_type_of_at(recv, state).map(|t| t.flags().is_struct_embedded()) else {
                                        // No (monomorphic/skewed polymorphic) profile info
                                        self.set_dynamic_send_reason(insn_id, SendNoProfiles);
                                        self.push_insn_id(block, insn_id); continue;
                                    };
                                    // Check singleton class assumption first, before emitting other patchpoints
                                    if !self.assume_no_singleton_classes(block, klass, state) {
                                        self.set_dynamic_send_reason(insn_id, SingletonClassSeen);
                                        self.push_insn_id(block, insn_id); continue;
                                    }
                                    self.push_insn(block, Insn::PatchPoint { invariant: Invariant::MethodRedefined { klass, method: mid, cme: lookup_cme }, state });
                                    if let Some(profiled_type) = profiled_type {
                                        recv = self.guard_type_recompile(block, recv, Type::from_profiled_type(profiled_type), state, Recompile);
                                    }
                                    self.guard_protected_send(block, protected_class, state);
                                    let replacement = self.emit_struct_member_access(block, recv, mid, opt_type, index, is_embedded, &args, state);
                                    self.make_equal_to(insn_id, replacement);
                                },
                                _ => {
                                    self.set_dynamic_send_reason(insn_id, SendNotOptimizedMethodTypeOptimized(opt_type));
                                    self.push_insn_id(block, insn_id); continue;
                                },
                            };
                        } else if def_type == VM_METHOD_TYPE_CFUNC && !unsafe { rb_zjit_method_tracing_currently_enabled() } {
                            // Try to reduce a Send insn to a CCallWithFrame
                            fn reduce_send_to_ccall(
                                fun: &mut Function,
                                block: BlockId,
                                send_insn_id: InsnId,
                                mut recv: InsnId,
                                cd: *const rb_call_data,
                                send_block: Option<BlockHandler>,
                                forwarded_block_arg: Option<InsnId>,
                                stripped_block_arg: bool,
                                stripped_kw_splat: bool,
                                caller_splat_length: Option<SplatLength>,
                                mut args: Vec<InsnId>,
                                state: InsnId,
                                direct_state: InsnId,
                                recv_class: VALUE,
                                profiled_type: Option<ProfiledType>,
                                cme: *const rb_callable_method_entry_struct,
                                lookup_cme: *const rb_callable_method_entry_struct,
                                protected_class: Option<VALUE>,
                            ) -> Result<BlockId, ()> {
                                let call_info = unsafe { (*cd).ci };
                                let mut argc = unsafe { vm_ci_argc(call_info) };
                                let method_id = unsafe { rb_vm_ci_mid(call_info) };

                                let mut ci_flags = unsafe { vm_ci_flag(call_info) };
                                // A nil block arg is dropped, and a Proc or Symbol block arg or a forwarded frame block
                                // handler becomes the block handler, not an argument
                                if stripped_block_arg {
                                    ci_flags &= !VM_CALL_ARGS_BLOCKARG;
                                }
                                if stripped_kw_splat {
                                    // A nil `**kw` has been stripped from the arguments.
                                    ci_flags &= !(VM_CALL_KW_SPLAT | VM_CALL_KW_SPLAT_MUT);
                                    argc -= 1;
                                }
                                // Expand a caller splat by its profiled length like SendDirect does for ISEQ callees.
                                // The splat array is the last argument since C calls with keywords stay dynamic.
                                let caller_splat = match caller_splat_length {
                                    Some(length) if ci_flags & VM_CALL_ARGS_SPLAT != 0 => {
                                        ci_flags &= !VM_CALL_ARGS_SPLAT;
                                        argc = argc - 1 + length;
                                        args.last().map(|&array| CallerSplat { arg_idx: args.len() - 1, array, length })
                                    }
                                    _ => None,
                                };
                                let original_args_len = args.len();
                                // Guard the splat length and replace the splat with its elements once the call is committed.
                                let emit_caller_splat = |fun: &mut Function, block: BlockId, args: &mut Vec<InsnId>| {
                                    let Some(caller_splat) = caller_splat else { return };
                                    fun.emit_caller_splat(block, caller_splat, state);
                                    fun.count(block, Counter::caller_splat_optimized);
                                    let elements: Vec<_> = (0..caller_splat.length).map(|index| {
                                        let index = fun.push_insn(block, Insn::Const { val: Const::CInt64(i64::from(index)) });
                                        fun.push_insn(block, Insn::ArrayAref { array: caller_splat.array, index })
                                    }).collect();
                                    args.splice(caller_splat.arg_idx..=caller_splat.arg_idx, elements);
                                };
                                // The frame state of the call has the expanded arguments on the stack.
                                let replace_splat_state = |fun: &mut Function, block: BlockId, call_state: InsnId, args: &[InsnId]| {
                                    if caller_splat.is_none() { return call_state; }
                                    let new_state = fun.frame_state(call_state).with_replaced_args(args, original_args_len);
                                    fun.push_insn(block, Insn::Snapshot { state: Box::new(new_state) })
                                };
                                if unspecializable_c_call_type(ci_flags) {
                                    // Only count features NOT already counted in type_specialize.
                                    if !unspecializable_call_type(ci_flags) {
                                        fun.count_complex_call_features(block, send_insn_id, ci_flags, state);
                                    }
                                    fun.set_dynamic_send_reason(send_insn_id, ComplexArgPass);
                                    return Err(());
                                }

                                let has_block = forwarded_block_arg.is_some() || match send_block {
                                    Some(BlockHandler::BlockArg) => unreachable!("unsupported &block should have been filtered out"),
                                    Some(BlockHandler::FrameBlock(_)) => unreachable!("FrameBlock is built right before the call"),
                                    Some(BlockHandler::BlockIseq(_) | BlockHandler::BlockArgProc(_) | BlockHandler::BlockArgSymbol(_)) => true,
                                    None => false,
                                };
                                // Pass the block or the forwarded frame block handler. Splitting the
                                // block for the latter is deferred until the call is committed.
                                let emit_call_block = |fun: &mut Function, block: BlockId, send_block: Option<BlockHandler>| -> (BlockId, Option<BlockHandler>) {
                                    if let Some(block_arg) = forwarded_block_arg {
                                        let (join_block, block_handler) = fun.emit_forwarded_block_handler(block, block_arg, state);
                                        (join_block, Some(BlockHandler::FrameBlock(block_handler)))
                                    } else {
                                        (block, send_block)
                                    }
                                };

                                let cfunc = unsafe { get_cme_def_body_cfunc(cme) };
                                // Find the `argc` (arity) of the C method, which describes the parameters it expects
                                let cfunc_argc = unsafe { get_mct_argc(cfunc) };
                                let cfunc_ptr = unsafe { get_mct_func(cfunc) }.cast();
                                let name = unsafe { (*cme).called_id };

                                // Look up annotations
                                let props = ZJITState::get_method_annotations().get_cfunc_properties(cme);
                                if props.is_none() && get_option!(stats) {
                                    fun.count_not_annotated_cfunc(block, send_insn_id, cme);
                                }
                                let props = props.unwrap_or_default();
                                let return_type = props.return_type;
                                let elidable = !has_block && props.elidable;

                                match cfunc_argc {
                                    0.. => {
                                        // (self, arg0, arg1, ..., argc) form
                                        //
                                        // Bail on argc mismatch
                                        if argc != cfunc_argc as u32 {
                                            fun.set_dynamic_send_reason(send_insn_id, ArgcParamMismatch);
                                            return Err(());
                                        }

                                        // Check singleton class assumption first, before emitting other patchpoints
                                        if !fun.assume_no_singleton_classes(block, recv_class, state) {
                                            fun.set_dynamic_send_reason(send_insn_id, SingletonClassSeen);
                                            return Err(());
                                        }

                                        // Commit to the replacement. Put PatchPoint.
                                        let send_block = fun.gen_guards_for_symbol_block_arg(block, send_block, state);
                                        fun.gen_patch_points_for_optimized_ccall(block, recv_class, method_id, lookup_cme, state);

                                        if let Some(profiled_type) = profiled_type {
                                            // Guard receiver class
                                            recv = fun.guard_type_recompile(block, recv, Type::from_profiled_type(profiled_type), state, Recompile);
                                        }
                                        fun.guard_protected_send(block, protected_class, state);
                                        emit_caller_splat(fun, block, &mut args);

                                        // Try inlining the cfunc into HIR. Only inline if we don't have a block argument
                                        if !has_block {
                                            let tmp_block = fun.new_block(u32::MAX);
                                            if let Some(replacement) = (props.inline)(fun, tmp_block, recv, &args, state) {
                                                // Copy contents of tmp_block to block
                                                assert_ne!(block, tmp_block);
                                                let insns = std::mem::take(&mut fun.blocks[tmp_block].insns);
                                                fun.blocks[block].insns.extend(insns);
                                                fun.count(block, Counter::inline_cfunc_optimized_send_count);
                                                fun.make_equal_to(send_insn_id, replacement);
                                                if fun.type_of(replacement).bit_equal(types::Any) {
                                                    // Not set yet; infer type
                                                    fun.insn_types[replacement] = fun.infer_type(replacement);
                                                }
                                                fun.remove_block(tmp_block);
                                                return Ok(block);
                                            }

                                            // Only allow leaf calls if we don't have a block argument
                                            if props.leaf && props.no_gc {
                                                fun.count(block, Counter::inline_cfunc_optimized_send_count);
                                                let owner = unsafe { (*cme).owner };
                                                let ccall = fun.push_insn(block, Insn::CCall { cfunc: cfunc_ptr, recv, args, name, owner, return_type, elidable });
                                                fun.insn_types[ccall] = fun.infer_type(ccall);
                                                fun.make_equal_to(send_insn_id, ccall);
                                                return Ok(block);
                                            }
                                        }

                                        // Emit a call
                                        if get_option!(stats) {
                                            fun.count_not_inlined_cfunc(block, cme);
                                        }
                                        let (block, call_block) = emit_call_block(fun, block, send_block);
                                        let direct_state = replace_splat_state(fun, block, direct_state, &args);
                                        let ccall = fun.push_insn(block, Insn::CCallWithFrame(Box::new(CCallWithFrameData {
                                            cd,
                                            cfunc: cfunc_ptr,
                                            recv,
                                            args,
                                            cme,
                                            name,
                                            state: direct_state,
                                            exit_state: state,
                                            return_type,
                                            elidable,
                                            block: call_block,
                                        })));
                                        fun.insn_types[ccall] = fun.infer_type(ccall);
                                        fun.make_equal_to(send_insn_id, ccall);
                                        Ok(block)
                                    }
                                    // Variadic method
                                    -1 => {
                                        // The method gets a pointer to the first argument
                                        // func(int argc, VALUE *argv, VALUE recv)

                                        // Check singleton class assumption first, before emitting other patchpoints
                                        if !fun.assume_no_singleton_classes(block, recv_class, state) {
                                            fun.set_dynamic_send_reason(send_insn_id, SingletonClassSeen);
                                            return Err(());
                                        }

                                        let send_block = fun.gen_guards_for_symbol_block_arg(block, send_block, state);
                                        fun.gen_patch_points_for_optimized_ccall(block, recv_class, method_id, lookup_cme, state);

                                        if let Some(profiled_type) = profiled_type {
                                            // Guard receiver class
                                            recv = fun.guard_type_recompile(block, recv, Type::from_profiled_type(profiled_type), state, Recompile);
                                        }
                                        fun.guard_protected_send(block, protected_class, state);
                                        emit_caller_splat(fun, block, &mut args);

                                        // Array.new(size) { |index| ... } on Array itself
                                        if let Some(BlockHandler::BlockIseq(blockiseq)) = send_block {
                                            if forwarded_block_arg.is_none() && recv_class == unsafe { rb_cArray }.class_of() {
                                                if let Some(result) = fun.try_array_new_with_block(block, recv, cd, cme, &args, blockiseq, state) {
                                                    fun.make_equal_to(send_insn_id, result);
                                                    return Ok(block);
                                                }
                                            }
                                        }

                                        // Try inlining the cfunc into HIR. Only inline if we don't have a block argument
                                        if !has_block {
                                            let tmp_block = fun.new_block(u32::MAX);
                                            if let Some(replacement) = (props.inline)(fun, tmp_block, recv, &args, state) {
                                                // Copy contents of tmp_block to block
                                                assert_ne!(block, tmp_block);
                                                let insns = std::mem::take(&mut fun.blocks[tmp_block].insns);
                                                fun.blocks[block].insns.extend(insns);
                                                fun.count(block, Counter::inline_cfunc_optimized_send_count);
                                                fun.make_equal_to(send_insn_id, replacement);
                                                if fun.type_of(replacement).bit_equal(types::Any) {
                                                    // Not set yet; infer type
                                                    fun.insn_types[replacement] = fun.infer_type(replacement);
                                                }
                                                fun.remove_block(tmp_block);
                                                return Ok(block);
                                            }

                                            // Only allow inline calls if they are leaf, don't allocate, and don't have a block argument
                                            if props.leaf && props.no_gc {
                                                fun.count(block, Counter::inline_cfunc_optimized_send_count);
                                                let owner = unsafe { (*cme).owner };
                                                let ccall = fun.push_insn(block, Insn::CCall { cfunc: cfunc_ptr, recv, args, name, owner, return_type, elidable });
                                                fun.insn_types[ccall] = fun.infer_type(ccall);
                                                fun.make_equal_to(send_insn_id, ccall);
                                                return Ok(block);
                                            }
                                        }

                                        // No inlining; emit a call
                                        if get_option!(stats) {
                                            fun.count_not_inlined_cfunc(block, cme);
                                        }

                                        let (block, call_block) = emit_call_block(fun, block, send_block);
                                        let direct_state = replace_splat_state(fun, block, direct_state, &args);
                                        let ccall = fun.push_insn(block, Insn::CCallVariadic(Box::new(CCallVariadicData {
                                            cfunc: cfunc_ptr,
                                            recv,
                                            args,
                                            cme,
                                            name: method_id,
                                            state: direct_state,
                                            exit_state: state,
                                            return_type,
                                            elidable,
                                            block: call_block,
                                        })));
                                        fun.insn_types[ccall] = fun.infer_type(ccall);
                                        fun.make_equal_to(send_insn_id, ccall);
                                        Ok(block)
                                    }
                                    -2 => {
                                        // (self, args_ruby_array)
                                        fun.set_dynamic_send_reason(send_insn_id, SendCfuncArrayVariadic);
                                        Err(())
                                    }
                                    _ => unreachable!("unknown cfunc kind: argc={argc}")
                                }
                            }

                            if let Ok(join_block) = reduce_send_to_ccall(self, block, insn_id, recv, cd, send_block, forwarded_block_arg, stripped_block_arg, stripped_kw_splat, caller_splat_length, args, state, send_frame_state, klass, profiled_type, cme, lookup_cme, protected_class) {
                                block = join_block;
                                continue;
                            }

                            self.push_insn_id(block, insn_id);
                        } else {
                            self.set_dynamic_send_reason(insn_id, SendNotOptimizedMethodType(MethodType::from(def_type)));
                            self.push_insn_id(block, insn_id); continue;
                        }
                    }
                    &Insn::IsMethodCfunc { val, cd, cfunc, state } if self.type_of(val).ruby_object_known() => {
                        let class = self.type_of(val).ruby_object().unwrap();
                        let cd_owner = self.frame_state_iseq(state);
                        let cme = unsafe { rb_zjit_vm_search_method(cd_owner.into(), cd as *mut rb_call_data, class) };
                        let is_expected_cfunc = unsafe { rb_zjit_cme_is_cfunc(cme, cfunc as *const c_void) };
                        let method = unsafe { rb_vm_ci_mid((*cd).ci) };
                        self.push_insn(block, Insn::PatchPoint { invariant: Invariant::MethodRedefined { klass: class, method, cme }, state });
                        let replacement = self.push_insn(block, Insn::Const { val: Const::CBool(is_expected_cfunc) });
                        self.insn_types[replacement] = self.infer_type(replacement);
                        self.make_equal_to(insn_id, replacement);
                    }
                    &Insn::ObjectAlloc { val, state } => {
                        if let Some(replacement) = self.try_inline_object_alloc(block, val, state) {
                            self.insn_types[replacement] = self.infer_type(replacement);
                            self.make_equal_to(insn_id, replacement);
                        } else {
                            self.push_insn_id(block, insn_id);
                        }
                    }
                    &Insn::NewRange { low, high, flag, state } => {
                        // range_init skips the `<=>` check when both low and high are Fixnum or nil
                        let fixnum_or_nil = |fun: &Self, val: InsnId| {
                            if fun.likely_a(val, types::Fixnum, state) {
                                Some(types::Fixnum)
                            } else if fun.likely_a(val, types::NilClass, state) {
                                Some(types::NilClass)
                            } else {
                                None
                            }
                        };
                        if let (Some(low_type), Some(high_type)) = (fixnum_or_nil(self, low), fixnum_or_nil(self, high)) {
                            let low_fix = self.coerce_to(block, low, low_type, state);
                            let high_fix = self.coerce_to(block, high, high_type, state);
                            let replacement = self.push_insn(block, Insn::NewRangeFixnum { low: low_fix, high: high_fix, flag, state });
                            self.make_equal_to(insn_id, replacement);
                            self.insn_types[replacement] = self.infer_type(replacement);
                        } else {
                            self.push_insn_id(block, insn_id);
                        };
                    }
                    &Insn::InvokeSuper { recv, cd, blockiseq, state, .. } => {
                        // Helper to emit common guards for super call optimization.
                        fn emit_super_call_guards(
                            fun: &mut Function,
                            block: BlockId,
                            super_cme: *const rb_callable_method_entry_t,
                            current_cme: *const rb_callable_method_entry_t,
                            mid: ID,
                            state: InsnId,
                            local_iseq: IseqPtr,
                        ) {
                            fun.push_insn(block, Insn::PatchPoint {
                                invariant: Invariant::MethodRedefined {
                                    klass: unsafe { (*super_cme).defined_class },
                                    method: mid,
                                    cme: super_cme
                                },
                                state
                            });

                            // Get the EP of the ISeq of the containing method, or "local level", skipping over block-level EPs.
                            // Equivalent of GET_LEP() macro. The iseq is the FrameState's, not the
                            // outer compilation's, so that an inlined super call walks from the
                            // callee's CFP rather than the caller's.
                            let level = get_lvar_level(local_iseq);
                            let lep = fun.get_ep(block, level);
                            // Load ep[VM_ENV_DATA_INDEX_ME_CREF]
                            let me_cref = fun.load_field(block, lep, FieldName::VM_ENV_DATA_INDEX_ME_CREF, SIZEOF_VALUE_I32 * VM_ENV_DATA_INDEX_ME_CREF, types::RubyValue);
                            // Guard that it holds the expected CME
                            fun.push_insn(block, Insn::GuardMethodEntry { val: me_cref, expected: Const::Value(current_cme.into()), state });

                            let block_handler = fun.load_field(block, lep, FieldName::VM_ENV_DATA_INDEX_SPECVAL, SIZEOF_VALUE_I32 * VM_ENV_DATA_INDEX_SPECVAL, types::RubyValue);
                            fun.push_insn(block, Insn::GuardBitEquals {
                                val: block_handler,
                                expected: Const::Value(VALUE(VM_BLOCK_HANDLER_NONE as usize)),
                                reason: Box::new(SideExitReason::UnhandledBlockArg),
                                state,
                                recompile: Some(Recompile),
                            });
                        }

                        // Don't handle calls with literal blocks (e.g., super { ... })
                        if !blockiseq.is_null() {
                            self.push_insn_id(block, insn_id);
                            self.set_dynamic_send_reason(insn_id, SuperCallWithBlock);
                            continue;
                        }

                        let (frame_state_iseq, frame_state_insn_idx) = {
                            let frame_state = self.frame_state_ref(state);
                            (frame_state.iseq, frame_state.insn_idx)
                        };

                        // Don't handle super in a block since that needs a loop to find the running CME.
                        if frame_state_iseq != unsafe { rb_get_iseq_body_local_iseq(frame_state_iseq) } {
                            self.push_insn_id(block, insn_id);
                            self.set_dynamic_send_reason(insn_id, SuperFromBlock);
                            continue;
                        }

                        let ci = unsafe { (*cd).ci };
                        let flags = unsafe { rb_vm_ci_flag(ci) };
                        assert!(flags & VM_CALL_FCALL != 0);

                        // The keyword splat of a zsuper from a method with keyword parameters is a
                        // Hash literal of the keywords, which we pass as explicit keywords.
                        let static_kw_splat = match resolved.insn(self) {
                            Insn::InvokeSuper { args, .. } => self.static_keyword_splat(flags, args),
                            _ => unreachable!("expected InvokeSuper insn"),
                        };
                        // Reject calls with complex argument handling. Keyword arguments are
                        // supported only for ISEQ targets, which are checked below.
                        let flags_for_check = if static_kw_splat.is_some() { flags & !(VM_CALL_KW_SPLAT | VM_CALL_KW_SPLAT_MUT) } else { flags };
                        if unspecializable_call_type(flags_for_check) {
                            self.push_insn_id(block, insn_id);
                            self.set_dynamic_send_reason(insn_id, SuperComplexArgsPass);
                            continue;
                        }
                        let has_kwarg = flags & VM_CALL_KWARG != 0 || static_kw_splat.is_some();

                        // Get the profiled CME from the current method.
                        if self.profiles.is_none() {
                            self.push_insn_id(block, insn_id);
                            self.set_dynamic_send_reason(insn_id, SuperNoProfiles);
                            continue;
                        }

                        // Use frame_state_iseq so that an inlined super call looks up its
                        // profiled CME against the callee's payload rather than the outer
                        // compilation's. The runtime guard walks from the live CFP, which is
                        // the callee's CFP for inlined code, so the profile lookup must agree.
                        let local_payload = get_or_create_iseq_payload(frame_state_iseq);
                        let Some(current_cme) = local_payload.profile.get_super_method_entry(frame_state_insn_idx) else {
                            self.push_insn_id(block, insn_id);

                            // The absence of the super CME could be due to a missing profile, but
                            // if we've made it this far the value would have been deleted, indicating
                            // that the call is at least polymorphic and possibly megamorphic.
                            self.set_dynamic_send_reason(insn_id, SuperPolymorphic);
                            continue;
                        };

                        if local_payload.profile.super_saw_block(frame_state_insn_idx) {
                            self.push_insn_id(block, insn_id);
                            self.set_dynamic_send_reason(insn_id, SuperCallWithBlock);
                            continue;
                        }

                        // Get defined_class and method ID from the profiled CME.
                        let current_defined_class = unsafe { (*current_cme).defined_class };
                        let mid = unsafe { get_def_original_id((*current_cme).def) };

                        // The superclass of a refinement's iclass can be another refinement activated by the caller.
                        if unsafe { rb_zjit_iclass_for_refinement_p(current_defined_class) } {
                            self.push_insn_id(block, insn_id);
                            self.set_dynamic_send_reason(insn_id, SuperFromRefinement);
                            continue;
                        }

                        // Compute superclass: RCLASS_SUPER(RCLASS_ORIGIN(defined_class))
                        let superclass = unsafe { rb_class_get_superclass(RCLASS_ORIGIN(current_defined_class)) };
                        // RCLASS_SUPER() is 0 for BasicObject.
                        if !superclass.test() {
                            self.push_insn_id(block, insn_id);
                            self.set_dynamic_send_reason(insn_id, SuperClassNotFound);
                            continue;
                        }

                        // Look up the super method.
                        let mut super_cme = unsafe { rb_callable_method_entry(superclass, mid) };
                        if super_cme.is_null() {
                            self.push_insn_id(block, insn_id);
                            self.set_dynamic_send_reason(insn_id, SuperTargetNotFound);
                            continue;
                        }

                        // As with Send, depend on the lookup entry rather than its alias target.
                        let lookup_cme = super_cme;
                        let mut def_type = unsafe { get_cme_def_type(super_cme) };
                        while def_type == VM_METHOD_TYPE_ALIAS {
                            super_cme = unsafe { rb_aliased_callable_method_entry(super_cme) };
                            def_type = unsafe { get_cme_def_type(super_cme) };
                        }

                        let args = match resolved.insn(self) {
                            Insn::InvokeSuper { args, .. } => args.to_vec(),
                            _ => unreachable!("expected InvokeSuper insn"),
                        };

                        if def_type == VM_METHOD_TYPE_ISEQ {
                            // Check if the super method's parameters support direct send.
                            // If not, we can't do direct dispatch.
                            let super_iseq = unsafe { get_def_iseq_ptr((*super_cme).def) };
                            // TODO: pass Option<blockiseq> to build_send_direct_args when we start specializing `super { ... }`.
                            let keyword_args: Vec<InsnId>;
                            // A forwardable callee takes the callinfo as is, so it needs the Hash.
                            let static_kw_splat = static_kw_splat.as_ref()
                                .filter(|_| unsafe { super_iseq.params() }.flags.forwardable() == 0);
                            let caller_args = if let Some(pairs) = static_kw_splat {
                                // Replace the Hash with its values, passed as explicit keywords.
                                keyword_args = args[..args.len() - 1].iter().copied().chain(pairs.iter().map(|&(_, value)| value)).collect();
                                CallerArguments {
                                    original: &keyword_args,
                                    flags: (flags & !(VM_CALL_KW_SPLAT | VM_CALL_KW_SPLAT_MUT)) | VM_CALL_KWARG,
                                    keywords: pairs.iter().map(|&(key, _)| key).collect(),
                                    kwarg_count: pairs.len(),
                                    splat_arg_idx: None,
                                    kwrest_hash: None,
                                }
                            } else {
                                CallerArguments::new(&args, ci)
                            };
                            let Ok(call) = self.build_send_direct_args(&caller_args, None, super_iseq, false)
                                .inspect_err(|failure| failure.record(self, block, insn_id, SendDirectFallbackContext::Super)) else {
                                self.push_insn_id(block, insn_id); continue;
                            };

                            emit_super_call_guards(self, block, lookup_cme, current_cme, mid, state, frame_state_iseq);

                            let SendDirectArgs { state: send_state, args: send_args, jit_entry_idx } =
                                self.emit_send_direct_args(block, call, &args, state, state);
                            // Use SendDirect with the super method's CME and ISEQ.
                            let replacement = self.try_inline_send_direct(block, Insn::SendDirect(Box::new(SendDirectData {
                                recv,
                                cd,
                                cme: super_cme,
                                iseq: super_iseq,
                                args: send_args,
                                jit_entry_idx,
                                state: send_state,
                                exit_state: state,
                                block: None,
                            })));
                            self.make_equal_to(insn_id, replacement);

                        } else if has_kwarg {
                            // A C function or struct member gets keyword arguments as a Hash.
                            self.push_insn_id(block, insn_id);
                            self.set_dynamic_send_reason(insn_id, SuperComplexArgsPass);
                            continue;
                        } else if def_type == VM_METHOD_TYPE_CFUNC {
                            let cfunc = unsafe { get_cme_def_body_cfunc(super_cme) };
                            let cfunc_argc = unsafe { get_mct_argc(cfunc) };
                            let cfunc_ptr = unsafe { get_mct_func(cfunc) }.cast();

                            let props = ZJITState::get_method_annotations().get_cfunc_properties(super_cme);
                            if props.is_none() && get_option!(stats) {
                                self.count_not_annotated_cfunc(block, insn_id, super_cme);
                            }
                            let props = props.unwrap_or_default();

                            match cfunc_argc {
                                // C function with fixed argument count.
                                0.. => {
                                    // Check argc matches
                                    if args.len() != cfunc_argc as usize {
                                        self.push_insn_id(block, insn_id);
                                        self.set_dynamic_send_reason(insn_id, ArgcParamMismatch);
                                        continue;
                                    }
                                    emit_super_call_guards(self, block, lookup_cme, current_cme, mid, state, frame_state_iseq);

                                    // Try inlining the cfunc into HIR
                                    let tmp_block = self.new_block(u32::MAX);
                                    if let Some(replacement) = (props.inline)(self, tmp_block, recv, &args, state) {
                                        // Copy contents of tmp_block to block
                                        assert_ne!(block, tmp_block);
                                        let insns = std::mem::take(&mut self.blocks[tmp_block].insns);
                                        self.blocks[block].insns.extend(insns);
                                        self.count(block, Counter::inline_cfunc_optimized_send_count);
                                        self.make_equal_to(insn_id, replacement);
                                        if self.type_of(replacement).bit_equal(types::Any) {
                                            // Not set yet; infer type
                                            self.insn_types[replacement] = self.infer_type(replacement);
                                        }
                                        self.remove_block(tmp_block);
                                        continue;
                                    }

                                    // Use CCallWithFrame for the C function.
                                    let name = unsafe { (*super_cme).called_id };
                                    let owner = unsafe { (*super_cme).owner };
                                    let return_type = props.return_type;
                                    let elidable = props.elidable;
                                    // Filter for a leaf and GC free function
                                    let ccall = if props.leaf && props.no_gc {
                                        self.count(block, Counter::inline_cfunc_optimized_send_count);
                                        self.push_insn(block, Insn::CCall { cfunc: cfunc_ptr, recv, args, name, owner, return_type, elidable })
                                    } else {
                                        if get_option!(stats) {
                                            self.count_not_inlined_cfunc(block, super_cme);
                                        }
                                        self.push_insn(block, Insn::CCallWithFrame(Box::new(CCallWithFrameData {
                                            cd,
                                            cfunc: cfunc_ptr,
                                            recv,
                                            args,
                                            cme: super_cme,
                                            name,
                                            state,
                                            exit_state: state,
                                            return_type,
                                            elidable,
                                            block: None,
                                        })))
                                    };
                                    self.make_equal_to(insn_id, ccall);
                                }

                                // Variadic C function: func(int argc, VALUE *argv, VALUE recv)
                                -1 => {
                                    emit_super_call_guards(self, block, lookup_cme, current_cme, mid, state, frame_state_iseq);

                                    // Try inlining the cfunc into HIR
                                    let tmp_block = self.new_block(u32::MAX);
                                    if let Some(replacement) = (props.inline)(self, tmp_block, recv, &args, state) {
                                        // Copy contents of tmp_block to block
                                        assert_ne!(block, tmp_block);
                                        let insns = std::mem::take(&mut self.blocks[tmp_block].insns);
                                        self.blocks[block].insns.extend(insns);
                                        self.count(block, Counter::inline_cfunc_optimized_send_count);
                                        self.make_equal_to(insn_id, replacement);
                                        if self.type_of(replacement).bit_equal(types::Any) {
                                            // Not set yet; infer type
                                            self.insn_types[replacement] = self.infer_type(replacement);
                                        }
                                        self.remove_block(tmp_block);
                                        continue;
                                    }

                                    // Use CCallVariadic for the variadic C function.
                                    let name = unsafe { (*super_cme).called_id };
                                    let owner = unsafe { (*super_cme).owner };
                                    let return_type = props.return_type;
                                    let elidable = props.elidable;
                                    // Filter for a leaf and GC free function
                                    let ccall = if props.leaf && props.no_gc {
                                        self.count(block, Counter::inline_cfunc_optimized_send_count);
                                        self.push_insn(block, Insn::CCall { cfunc: cfunc_ptr, recv, args, name, owner, return_type, elidable })
                                    } else {
                                        if get_option!(stats) {
                                            self.count_not_inlined_cfunc(block, super_cme);
                                        }
                                        self.push_insn(block, Insn::CCallVariadic(Box::new(CCallVariadicData {
                                            cfunc: cfunc_ptr,
                                            recv,
                                            args,
                                            cme: super_cme,
                                            name,
                                            state,
                                            exit_state: state,
                                            return_type,
                                            elidable,
                                            block: None,
                                        })))
                                    };
                                    self.make_equal_to(insn_id, ccall);
                                }

                                // Array-variadic: (self, args_ruby_array).
                                -2 => {
                                    self.push_insn_id(block, insn_id);
                                    self.set_dynamic_send_reason(insn_id, SuperNotOptimizedMethodType(MethodType::Cfunc));
                                    continue;
                                }
                                _ => unreachable!("unknown cfunc argc: {}", cfunc_argc)
                            }
                        } else if let Some(opt_type) = (def_type == VM_METHOD_TYPE_OPTIMIZED)
                            .then(|| OptimizedMethodType::from(unsafe { get_cme_def_body_optimized_type(super_cme) }))
                            .filter(|&opt_type| matches!(opt_type, OptimizedMethodType::StructAref | OptimizedMethodType::StructAset)
                                && args.len() == usize::from(opt_type == OptimizedMethodType::StructAset)) {
                            // `super` into a Struct or Data member, e.g. a member reader overridden in a
                            // subclass. The receiver passing the method entry guard is an instance of
                            // the struct class that defines the member, so it has the member at `index`.
                            let Some(index) = struct_member_index(super_cme) else {
                                self.push_insn_id(block, insn_id);
                                self.set_dynamic_send_reason(insn_id, OperandTooLarge);
                                continue;
                            };
                            let Some(is_embedded) = self.profiled_type_of_at(recv, state).map(|t| t.flags().is_struct_embedded()) else {
                                self.push_insn_id(block, insn_id);
                                self.set_dynamic_send_reason(insn_id, SuperNoProfiles);
                                continue;
                            };
                            emit_super_call_guards(self, block, lookup_cme, current_cme, mid, state, frame_state_iseq);
                            let replacement = self.emit_struct_member_access(block, recv, mid, opt_type, index, is_embedded, &args, state);
                            self.make_equal_to(insn_id, replacement);
                        } else {
                            // Other method types (not ISEQ, CFUNC, or struct members)
                            self.push_insn_id(block, insn_id);
                            self.set_dynamic_send_reason(insn_id, SuperNotOptimizedMethodType(MethodType::from(def_type)));
                            continue;
                        }
                    }
                    Insn::SendForward { .. } => {
                        if let Err(reason) = self.try_specialize_send_forward(block, insn_id) {
                            self.set_dynamic_send_reason(insn_id, reason);
                            self.push_insn_id(block, insn_id);
                        }
                    }
                    _ => { self.push_insn_id(block, insn_id); }
                }
            }
        }
        crate::stats::trace_compile_phase("infer_types", || self.infer_types());
    }

    /// Compile `str[idx].ord` with a Fixnum `idx` to StringArefOrd, which reads the byte at `idx`
    /// instead of allocating a String for String#ord when that's the codepoint, like the
    /// Ragel-generated lexers in the mail gem do for every input byte. This happens before `ord`
    /// is specialized on its own because a receiver guard or a patch point at the `ord` send would
    /// keep the one-character String alive for its side exit. Everything here exits to the state
    /// before `str[idx]` instead, where the interpreter can redo the allocation.
    fn try_fuse_string_aref_ord(&mut self, block: BlockId, insn_id: InsnId) -> bool {
        let Insn::Send { recv, cd, block: None, ref args, caller_splat_length: None, state: ord_state, .. } = self.insns[insn_id] else { return false };
        if !args.is_empty() {
            return false;
        }
        let ci = unsafe { (*cd).ci };
        if unsafe { vm_ci_mid(ci) } != ID!(ord) || unspecializable_call_type(unsafe { rb_vm_ci_flag(ci) }) {
            return false;
        }
        let aref_id = self.union_find.borrow().find_const(recv);
        let Insn::StringArefFixnum { string, index, state } = self.insns[aref_id] else { return false };
        // Exiting to the state before `str[idx]` re-executes everything in between, so `ord` has to
        // be the next YARV instruction.
        let aref_state = self.frame_state(state);
        let ord_state = self.frame_state(ord_state);
        let aref_opcode = unsafe { rb_zjit_insn_to_bare_insn(rb_iseq_opcode_at_pc(aref_state.iseq, aref_state.pc)) } as usize;
        if aref_state.iseq != ord_state.iseq || aref_state.insn_idx + insn_len(aref_opcode) as usize != ord_state.insn_idx {
            return false;
        }
        // Only snapshots, patch points and stats counters may come between `str[idx]` and `ord`.
        // Drop the NoEPEscape patch point after `str[idx]`, whose side exit would keep the String
        // alive. StringArefFixnum doesn't run Ruby code, so the EP can't escape there.
        let Some(aref_pos) = self.blocks[block].insns.iter().position(|&insn| insn == aref_id) else { return false };
        let in_between = &self.blocks[block].insns[aref_pos + 1..];
        if !in_between.iter().all(|&insn| matches!(self.insns[insn], Insn::Snapshot { .. } | Insn::PatchPoint { .. } | Insn::IncrCounter(_) | Insn::IncrCounterPtr { .. })) {
            return false;
        }
        let in_between: Vec<InsnId> = in_between.iter().copied()
            .filter(|&insn| !matches!(self.insns[insn], Insn::PatchPoint { invariant: Invariant::NoEPEscape(_), .. }))
            .collect();
        self.blocks[block].insns.truncate(aref_pos + 1);
        self.blocks[block].insns.extend(in_between);
        // `str[idx]` returns nil or a String (not a subclass) without a singleton class
        let string_ord = ZJITState::get_method_annotations().string_ord;
        if !self.assume_expected_cfunc(block, unsafe { rb_cString }, ID!(ord), string_ord, state) {
            return false;
        }
        let result = self.push_insn(block, Insn::StringArefOrd { string, index, state });
        self.make_equal_to(insn_id, result);
        true
    }

    /// Specialize `bar(...)` in a `def foo(...)` into a direct send of the call that entered `foo`.
    ///
    /// The forwarded arguments are not HIR values of this function: the caller left them in the
    /// frame, below `foo`'s locals, and the `...` local holds the callinfo that says how many there
    /// are and how they were passed. `vm_caller_setup_fwd_args` combines that callinfo with the one
    /// of the `bar(...)` site at run time. This does the same at compile time using the profiled
    /// callinfo, guarded on its identity, so the merged call can be specialized like a plain send.
    /// Like a polymorphic inline cache keyed on the forwarded argument shape, a site that sees
    /// several callinfos stays dynamic.
    fn try_specialize_send_forward(&mut self, block: BlockId, insn_id: InsnId) -> Result<(), SendFallbackReason> {
        let Insn::SendForward { mut recv, cd, blockiseq, ref args, state, .. } = *self.resolve(insn_id).insn(self) else { unreachable!() };
        let args = args.to_vec();
        let site_ci = unsafe { (*cd).ci };
        let site_flags = unsafe { rb_vm_ci_flag(site_ci) };
        // Leading positional arguments (`bar(a, ...)`) are fine. A literal block or other argument
        // kinds at the site would need merging the VM does not do statically either.
        if !blockiseq.is_null()
            || site_flags & VM_CALL_FORWARDING == 0
            || site_flags & (VM_CALL_ARGS_SPLAT | VM_CALL_KW_SPLAT | VM_CALL_KWARG | VM_CALL_ARGS_BLOCKARG | VM_CALL_OPT_SEND) != 0 {
            return Err(SendForwardComplexArgs);
        }

        // The forwarded arguments are read from the method frame relative to its EP. Only handle
        // `bar(...)` in the method body itself, whose frame is never inlined (see `can_inline`), and
        // whose EP has not escaped to the heap.
        let frame_iseq = self.frame_state_ref(state).iseq;
        if self.frame_state_ref(state).caller().is_some()
            || unsafe { rb_get_iseq_body_local_iseq(frame_iseq) } != frame_iseq
            || unsafe { frame_iseq.params() }.flags.forwardable() == 0
            || iseq_ep_escaped(frame_iseq) {
            return Err(SendForwardComplexArgs);
        }

        // The callinfo of the call that entered this frame, which `sendforward` reads off the stack.
        let &ci_opnd = args.last().unwrap();
        let ci_summary = self.profiles.as_ref()
            .map(|profiles| self.profile_summary(profiles, ci_opnd, state))
            .unwrap_or_else(TypeDistributionSummary::empty);
        if !ci_summary.is_monomorphic() {
            return Err(SendForwardPolymorphicCallInfo);
        }
        // Only packed callinfos are profiled, so that the guard below is a comparison with an immediate.
        let caller_ci_value = ci_summary.bucket(0).class();
        assert!(caller_ci_value.special_const_p(), "only packed callinfos should be profiled");
        let caller_ci: *const rb_callinfo = caller_ci_value.as_ptr();
        let caller_flags = unsafe { rb_vm_ci_flag(caller_ci) };
        if caller_flags & (VM_CALL_ARGS_SPLAT | VM_CALL_KW_SPLAT | VM_CALL_ARGS_BLOCKARG | VM_CALL_FORWARDING) != 0 {
            return Err(SendForwardComplexArgs);
        }

        let (klass, profiled_type) = match self.resolve_receiver_type(recv, self.type_of(recv), state) {
            ReceiverTypeResolution::StaticallyKnown { class } => (class, None),
            ReceiverTypeResolution::Monomorphic { profiled_type }
            | ReceiverTypeResolution::SkewedPolymorphic { profiled_type } => (profiled_type.class(), Some(profiled_type)),
            ReceiverTypeResolution::Polymorphic => return Err(SendPolymorphic),
            ReceiverTypeResolution::SkewedMegamorphic { .. } | ReceiverTypeResolution::Megamorphic => return Err(SendMegamorphic),
            ReceiverTypeResolution::NoProfile => return Err(SendNoProfiles),
        };

        let mid = unsafe { vm_ci_mid(site_ci) };
        let mut cme = unsafe { rb_callable_method_entry(klass, mid) };
        if cme.is_null() {
            return Err(SendNotOptimizedMethodType(MethodType::Null));
        }
        match (unsafe { METHOD_ENTRY_VISI(cme) }, site_flags & VM_CALL_FCALL != 0) {
            (METHOD_VISI_PUBLIC, _) | (METHOD_VISI_PRIVATE, true) | (METHOD_VISI_PROTECTED, true) => {}
            _ => return Err(SendNotOptimizedNeedPermission),
        }
        let lookup_cme = cme;
        while unsafe { get_cme_def_type(cme) } == VM_METHOD_TYPE_ALIAS {
            cme = unsafe { rb_aliased_callable_method_entry(cme) };
        }
        let def_type = unsafe { get_cme_def_type(cme) };
        if def_type != VM_METHOD_TYPE_ISEQ {
            return Err(SendNotOptimizedMethodType(MethodType::from(def_type)));
        }
        let iseq = unsafe { get_def_iseq_ptr((*cme).def) };
        // A forwardable target would take a callinfo describing the merged arguments in its `...`
        // local, and there is no such callinfo to give it.
        let params = unsafe { iseq.params() };
        if params.flags.forwardable() != 0 {
            return Err(SendForwardComplexArgs);
        }

        // Load the forwarded arguments from where vm_adjust_stack_forwarding() copies them from:
        // the caller wrote them right below the locals of this frame (see vm_call_iseq_forwardable()).
        let ep = self.get_ep(block, 0);
        let caller_argc = unsafe { vm_ci_argc(caller_ci) } as usize;
        let local_size = num_locals(frame_iseq) + caller_argc;
        let site_args = &args[..args.len() - 1];
        let mut merged_args = site_args.to_vec();
        for arg_idx in 0..caller_argc {
            let offset = -SIZEOF_VALUE_I32 * local_size_and_idx_to_ep_offset(local_size, arg_idx);
            merged_args.push(self.load_field(block, ep, FieldName::forwarded_arg, offset, types::BasicObject));
        }
        // The merged callinfo of vm_caller_setup_fwd_args(): the caller's arguments and keywords
        // after the site's leading positional arguments, called with the site's FCALL-ness.
        let keywords = ci_keywords(caller_ci);
        let caller_args = CallerArguments {
            original: &merged_args,
            flags: (caller_flags & !(VM_CALL_ARGS_SIMPLE | VM_CALL_FCALL)) | (site_flags & VM_CALL_FCALL),
            kwarg_count: keywords.len(),
            keywords,
            splat_arg_idx: None,
            kwrest_hash: None,
        };
        // `sendforward` passes on this frame's block handler, which is only known at run time.
        // Pass it through when the target may take a block. Otherwise, guard that there is none:
        // a target with `&nil` would raise and one that ignores blocks might warn.
        let pass_block = params.flags.use_block() != 0 && params.flags.accepts_no_block() == 0;
        let call = self.build_send_direct_args(&caller_args, None, iseq, pass_block).map_err(|failure| failure.reason)?;
        if !self.assume_no_singleton_classes(block, klass, state) {
            return Err(SingletonClassSeen);
        }

        // Commit to the direct send. A guard miss re-executes the `sendforward` in the interpreter.
        self.push_insn(block, Insn::GuardBitEquals {
            val: ci_opnd,
            expected: Const::Value(caller_ci_value),
            reason: Box::new(SideExitReason::GuardForwardedCallInfo),
            state,
            recompile: Some(Recompile),
        });
        self.push_insn(block, Insn::PatchPoint { invariant: Invariant::MethodRedefined { klass, method: mid, cme: lookup_cme }, state });
        if let Some(profiled_type) = profiled_type {
            recv = self.guard_type_recompile(block, recv, Type::from_profiled_type(profiled_type), state, Recompile);
        }
        let block_handler = self.load_ep_env_field(block, ep, FieldName::VM_ENV_DATA_INDEX_SPECVAL, VM_ENV_DATA_INDEX_SPECVAL, types::CInt64);
        let send_block = if pass_block {
            Some(BlockHandler::FrameBlock(block_handler))
        } else {
            self.push_insn(block, Insn::GuardBitEquals {
                val: block_handler,
                expected: Const::CInt64(VM_BLOCK_HANDLER_NONE.into()),
                reason: Box::new(SideExitReason::UnhandledBlockArg),
                state,
                recompile: Some(Recompile),
            });
            None
        };
        let send_frame_state = {
            let new_state = self.frame_state(state).with_replaced_args(&merged_args, args.len());
            self.push_insn(block, Insn::Snapshot { state: Box::new(new_state) })
        };
        let SendDirectArgs { state: send_state, args: send_args, jit_entry_idx } =
            self.emit_send_direct_args(block, call, &merged_args, send_frame_state, state);
        let replacement = self.try_inline_send_direct(block, Insn::SendDirect(Box::new(SendDirectData {
            recv, cd, cme, iseq, args: send_args, jit_entry_idx, state: send_state, exit_state: state, block: send_block,
        })));
        self.make_equal_to(insn_id, replacement);
        Ok(())
    }

    /// Check whether a callee ISEQ can be inlined.
    fn can_inline(callee_iseq: IseqPtr) -> bool {
        // Inline callees with required, optional, post-required positional, keyword, and
        // block parameters, including callees that dispatch to a passed block with `yield`.
        // Double-splat (kwrest) and forwardable params stay out of the general
        // inliner for now. SendDirect argument emission normalizes rest params to a
        // packed Array, so the inliner can map that Array to the rest local.
        let params = unsafe { callee_iseq.params() };
        if params.flags.forwardable() != 0
            || params.flags.has_kwrest() != 0
        {
            incr_counter!(inline_reject_complex_params);
            return false;
        }

        // Reject callees whose environment pointer can escape (e.g., via binding).
        // TODO (nirvdrum 2026-04-15) The interaction between inlined frames and EP escape hasn't been verified.
        if iseq_ep_escaped(callee_iseq) {
            incr_counter!(inline_reject_ep_escapes);
            return false;
        }

        true
    }

    /// Whether the function has spent its inlining budget. See [`Self::should_inline`].
    fn over_inline_budget(&self) -> bool {
        let budget = get_option!(inline_budget);
        budget != INLINE_BUDGET_UNLIMITED && self.num_instructions > budget
    }

    /// Whether the call at `state`, or an inlined call that encloses it, didn't run while the
    /// interpreter profiled the ISEQ before this compile. The callee's code would most likely
    /// never run, so inlining it would only cost compile time and memory.
    ///
    /// `yield`s are not judged by their profile: an inlined method's `yield` was profiled with
    /// the blocks of all its callers, e.g. `Array#each` may have been profiled on empty Arrays.
    fn is_unprofiled_call_path(&self, state: InsnId, callee_iseq: IseqPtr) -> bool {
        // With --zjit-call-threshold=1, nothing is profiled.
        if unsafe { crate::options::rb_zjit_profile_threshold } == 0 {
            return false;
        }
        // These are cheaper to inline than to call. See should_inline().
        if unsafe { rb_jit_iseq_builtin_attrs(callee_iseq) } & BUILTIN_ATTR_ALWAYS_INLINE != 0 {
            return false;
        }
        let mut frame = Some(state);
        while let Some(snapshot) = frame {
            let state = self.frame_state_ref(snapshot);
            let opcode = unsafe { rb_iseq_bare_opcode_at_pc(state.iseq, state.pc) } as ruby_vminsn_type;
            if get_or_create_iseq_payload(state.iseq).profile.num_call_samples(state.insn_idx, opcode) == Some(0) {
                return true;
            }
            frame = state.caller;
        }
        false
    }

    /// Decide whether an inlinable callee ISEQ is worth inlining into this
    /// function based on heuristics.
    fn should_inline(&self, callee_iseq: IseqPtr, cme: *const rb_callable_method_entry_t, ignore_size_threshold: bool, ignore_budget: bool) -> bool {
        let threshold = get_option!(inline_threshold);
        if threshold == 0 {
            return false;
        }

        // User-supplied denylist of qualified method names (e.g. `User#name` or
        // `Foo.bar`). Lets us isolate the inliner's contribution from individual
        // problem methods without committing to a heuristic. Anonymous code paths
        // (blocks, procs without a stable method binding) can't be expressed in this
        // format, so they aren't matched and fall through to the rest of the checks.
        // `cme` is null for an inlined block (see `try_inline_block`), so this skips the
        // denylist for blocks. Otherwise it comes from a `SendDirect` and is safe to deref.
        if !cme.is_null() {
            let deny = unsafe { crate::options::OPTIONS.as_ref() }.map(|o| &o.inline_deny);
            if deny.is_some_and(|d| !d.is_empty()) {
                let owner = unsafe { (*cme).owner };
                let method_id = unsafe { get_def_original_id((*cme).def) };
                let qualified = qualified_method_name(owner, method_id);
                if deny.unwrap().contains(&qualified) {
                    incr_counter!(inline_reject_denied);
                    return false;
                }
            }
        }

        // Builtins marked `Primitive.attr! :always_inline` skip the size heuristics below:
        // they are small wrappers (e.g. BasicObject#!=) where the frame push costs more
        // than the body, so they should be inlined even in callers that have exhausted
        // their budget. `can_inline` still gates them on correctness.
        let builtin_attrs = unsafe { rb_jit_iseq_builtin_attrs(callee_iseq) };
        if builtin_attrs & BUILTIN_ATTR_ALWAYS_INLINE != 0 {
            return true;
        }

        // Per-caller cumulative budget. Once that count crosses the budget, every further callee
        // is rejected and the optimization fixed-point loop reaches its terminal iteration. See
        // `Options::inline_budget` for the full unit/semantics caveat.
        if !ignore_budget && self.over_inline_budget() {
            incr_counter!(inline_reject_budget_exceeded);
            return false;
        }

        // Only inline small callees into lukewarm ISEQs. Iterators with a literal block are
        // still inlined since that's how a loop in a lukewarm ISEQ gets fast.
        let threshold = if self.policy.lukewarm { threshold.min(LUKEWARM_INLINE_THRESHOLD) } else { threshold };

        // Check callee bytecode size against threshold.
        let callee_size = unsafe { get_iseq_encoded_size(callee_iseq) } as usize;
        if !ignore_size_threshold && callee_size > threshold {
            incr_counter!(inline_reject_too_large);
            return false;
        }

        true
    }

    /// Inline method calls by replacing eligible SendDirect instructions with the
    /// callee's HIR body. Returns true if any inlining occurred.
    fn inline_methods(&mut self) -> bool {
        // Bail early if inlining is disabled.
        if get_option!(inline_threshold) == 0 {
            return false;
        }

        let mut did_inline = false;

        // Worklist of blocks left to scan for inlinable SendDirects. Seeded with
        // the function's current RPO so we visit every existing block, and
        // extended with each continuation block we create below. Inlining a SendDirect
        // splits its block: pre-Send instructions stay in `block` and the post-Send
        // tail moves to a fresh `continuation`. That tail may contain further
        // SendDirects that were present before this call started, so queueing
        // `continuation` ensures they get a chance to inline as well.
        //
        // The callee body blocks emitted by add_iseq_to_hir are deliberately
        // NOT enqueued: any Sends they contain are next-level work that only becomes
        // inlinable after a later type_specialize pass promotes them to SendDirect.
        // The exception is a callee with a literal block that may throw, whose `yield`s
        // inline the block in this pass. See inlined_block_throw_targets.
        let mut worklist: VecDeque<BlockId> = self.reverse_post_order().into_iter().collect();

        // Caller Snapshots of the frames inlined in this pass, whose return blocks no other
        // optimization has touched yet. See inlined_block_throw_targets.
        let mut inlined_this_pass: HashSet<InsnId> = HashSet::default();

        while let Some(block) = worklist.pop_front() {
            // Walk this block looking for an inlinable SendDirect. Under the
            // basic-block invariant, the terminator is the last instruction in
            // the block and SendDirect is never a terminator (it has an
            // output), so every SendDirect lives in the block body and its
            // position can be found by a linear scan. We commit at most one
            // inline per block visit; the post-Send tail that moves to the
            // continuation is rescanned when that continuation comes off the
            // worklist. The cursor below advances past SendDirects we reject
            // (denylist, compile failure, no-return callee) so that a later,
            // inlinable SendDirect in the same block still gets a chance.
            let mut search_start = 0;
            loop {
                let Some(offset) = self.blocks[block].insns[search_start..].iter()
                    .position(|&id| self.is_send_direct(id) || self.is_invoke_block_iseq_direct(id))
                else {
                    break;
                };
                let send_pos = search_start + offset;

                let send_insn_id = self.blocks[block].insns[send_pos];
                let send = self.resolve(send_insn_id);
                let (inline_call, cme, iseq, jit_entry_idx, call_block, state, exit_state, args_len) = match send.insn(self) {
                    Insn::SendDirect(data) => {
                        let SendDirectData { recv, cme, iseq, jit_entry_idx, block, state, exit_state, .. } = **data;
                        (InlineCall::Send { recv }, cme, iseq, jit_entry_idx, block, state, exit_state, data.args.len())
                    }
                    // `can_direct_invoke_block_iseq` only accepts blocks with lead parameters, so it uses
                    // JIT entry 0 (no optional arguments). A stack overflow exists with `state` to rerun the `yield`.
                    // `args_len` is the number of `yield` arguments on the stack, which is 1 when the block splats
                    // its sole Array argument into `args`.
                    &Insn::InvokeBlockIseqDirect { iseq, captured, stack_argc, state, .. } =>
                        (InlineCall::InvokeBlock { captured }, ptr::null(), iseq, 0, None, state, state, stack_argc),
                    _ => unreachable!("position {send_insn_id} is not a SendDirect or InvokeBlockIseqDirect"),
                };
                // TODO(max): If we accept BlockArg here, we need to change the folding of Defined
                // in HIR construction for the defined opcode to check the send flags of the method
                // being inlined, too.
                assert!(!matches!(call_block, Some(BlockHandler::BlockArg)), "BlockArg in SendDirect");

                // For an inlined block, find where its `break` and non-local `return` can go.
                let throw_targets = match inline_call {
                    InlineCall::InvokeBlock { .. } if crate::codegen::block_iseq_may_throw(iseq) => {
                        self.inlined_block_throw_targets(&inlined_this_pass, InlineFramePop { iseq, argc: args_len, state })
                    }
                    _ => None,
                };
                // A block may also yield to a literal block of an inlined method frame that may throw,
                // e.g. the block of `paths.each { |path| yield path }`. Inlining it lets the inliner
                // inline that block next, whose `return` can then skip a `throw`.
                let yields_to_throwing_block = matches!(inline_call, InlineCall::InvokeBlock { .. })
                    && iseq_or_blocks_may_yield(iseq)
                    && self.yielded_block_local_frame(iseq, self.frame_state_ref(state), None)
                        .and_then(|(frame, _)| frame.blockiseq)
                        .is_some_and(crate::codegen::block_iseq_may_throw);

                // Apply the cheap optimization heuristics (size, budget, denylist)
                // before can_inline's more expensive elibility checks. This allows
                // oversized callees to bail out early. Both guards must pass.
                // Inlining a block whose `break` or `return` can skip a `throw` saves an expensive
                // interpreter re-entry, so skip the size and budget heuristics for it, and for a block
                // that yields to such a block. This is bounded by the number of `yield`s to literal
                // blocks in the inlined methods, since each of them inlines its own copy of the block.
                let skip_heuristics = throw_targets.is_some() || yields_to_throwing_block;
                // A modestly sized method that yields to the literal block is an iterator too. Its
                // `yield` sees the blocks of all its callers, but inlined, it calls this one. Skip the
                // size heuristic for it, and if the literal block may throw, the budget as well.
                let yields_literal_block = matches!(call_block, Some(BlockHandler::BlockIseq(_)))
                    && unsafe { get_iseq_encoded_size(iseq) } as usize <= ITERATOR_INLINE_MAX_CALLEE_SIZE
                    && crate::codegen::iseq_may_yield(iseq);
                let throw_yielder = yields_literal_block
                    && matches!(call_block, Some(BlockHandler::BlockIseq(blockiseq)) if crate::codegen::block_iseq_may_throw(blockiseq));
                // A method that yields to a literal block with a non-local `return` from one of its own blocks,
                // e.g. `routes.each { |r| yield r }`, lets the `return` become a jump once the blocks are
                // inlined too. Skip both heuristics for it, like for the block itself.
                let nested_return_yielder = matches!(call_block, Some(BlockHandler::BlockIseq(blockiseq)) if block_iseq_may_throw_tag(blockiseq, RUBY_TAG_RETURN, false))
                    && !crate::codegen::iseq_may_yield(iseq) && iseq_or_blocks_may_yield(iseq);
                // The inliner doesn't know how to yield to a block handler loaded from the frame.
                let frame_block = matches!(call_block, Some(BlockHandler::FrameBlock(_)));
                // A big caller like a parser's dispatch method spends its budget on its own body, but
                // inlining a tiny callee, e.g. one that forwards to another method, costs about nothing.
                let tiny_past_budget = self.over_inline_budget()
                    && self.tiny_inlines_past_budget < MAX_TINY_INLINES_PAST_BUDGET
                    && unsafe { get_iseq_encoded_size(iseq) } as usize <= TINY_INLINE_MAX_CALLEE_SIZE;
                if !frame_block && self.is_unprofiled_call_path(state, iseq) {
                    incr_counter!(inline_reject_unprofiled);
                    search_start = send_pos + 1;
                    continue;
                }
                if frame_block || (!skip_heuristics && !self.should_inline(iseq, cme, yields_literal_block || nested_return_yielder, throw_yielder || nested_return_yielder || tiny_past_budget)) || !Self::can_inline(iseq) {
                    search_start = send_pos + 1;
                    continue;
                }

                // Snapshot the caller's HIR length so we can roll back if compiling
                // the callee fails or its body has no return paths. add_iseq_to_hir
                // appends to the caller in place, so on rejection we truncate the
                // instruction, type, and block tables back to these lengths,
                // discarding the partial translation. Union-find needs no snapshot:
                // HIR construction only appends instructions and never calls
                // make_equal_to or find, so the forwarding table is untouched between
                // here and the rejection points below. The original block isn't
                // touched until we commit to the inline below, so rejection paths
                // only need to advance the search cursor without restoring it.
                let pre_insns_len = self.insns.len();
                let pre_insn_types_len = self.insn_types.len();
                let pre_blocks_len = self.blocks.len();

                // Pick the callee body entry matching how many optional parameters
                // the caller actually filled. Entry index `k` is where execution
                // begins when `lead_num + k + post_num + kw_num` arguments are
                // passed: it runs the default-init code for the remaining
                // `opt_num - k` optionals (if any) before falling through into the
                // post-default body. SendDirect argument planning records the matching
                // `jit_entry_idx` before packing the caller args, so do not recover the optional
                // positional count from args.len() here.
                let callee_params = unsafe { iseq.params() };
                let lead_num = callee_params.lead_num as usize;
                let opt_num = callee_params.opt_num as usize;
                let post_num = callee_params.post_num as usize;
                let kw_num = callee_kw_num(iseq);
                let rest_slots = usize::from(callee_params.flags.has_rest() != 0);
                let passed_opt_num = jit_entry_idx as usize;

                // Create the continuation block before translating the callee so it
                // can serve as the return_block argument; the callee's leaves become
                // Jumps to this block directly during translation. The continuation
                // is included in the pre-state snapshot above so a rollback also
                // discards it. Execution resumes in the caller at the instruction
                // following the call, so label the block with that index rather than
                // the enclosing block's start.
                let call_state = self.frame_state(state);
                let continuation = self.new_block(call_state.insn_idx() as u32 + insn_len(call_state.get_opcode() as usize));

                // Inlining works top-down: a method's own calls only become inlinable in a
                // later fixed-point iteration, except for its `yield`s to a literal block that
                // may throw (see the worklist above). So, the call site's depth is known here.
                // The callee sits one level deeper (caller_depth + 1).
                let caller_depth = self.frame_depth(state);

                // The callee's perspective of the stack is with the receiver and arguments popped off.
                // Unlike a method call, `yield` has no receiver on the stack.
                let recv_slots = usize::from(matches!(inline_call, InlineCall::Send { .. }));
                let caller_stack_size = call_state.stack_size() - args_len - recv_slots;
                let post_send_caller = self.new_insn(Insn::Snapshot { state: Box::new(call_state.with_stack_size(caller_stack_size)) });
                let mode = AddIseqMode::Inlined {
                    return_block: continuation,
                    caller: post_send_caller,
                    depth: caller_depth + 1,
                    jit_entry_idx: passed_opt_num,
                    block: call_block,
                    throw_targets,
                };
                let add_result = match add_iseq_to_hir(self, iseq, mode) {
                    Ok(r) => r,
                    Err(_) => {
                        self.insns.truncate(pre_insns_len);
                        self.insn_types.truncate(pre_insn_types_len);
                        self.blocks.truncate(pre_blocks_len);
                        incr_counter!(inline_reject_compile_failure);
                        search_start = send_pos + 1;
                        continue;
                    }
                };

                // Bump the rough estimate of new instructions added by inlining this function
                self.num_instructions += self.insns.len() - pre_insns_len;

                // Past the point of no return: commit the inlining.
                match inline_call {
                    InlineCall::Send { .. } => incr_counter!(inline_method_count),
                    InlineCall::InvokeBlock { .. } => incr_counter!(inline_block_count),
                }
                if tiny_past_budget {
                    self.tiny_inlines_past_budget += 1;
                    incr_counter!(inline_tiny_past_budget_count);
                }
                did_inline = true;
                let blockiseq = match call_block {
                    Some(BlockHandler::BlockIseq(blockiseq)) => Some(blockiseq),
                    _ => None,
                };
                let throwing_blockiseq = blockiseq.filter(|&blockiseq| crate::codegen::block_iseq_may_throw(blockiseq));
                let pop = InlineFramePop { iseq, argc: args_len, state };
                self.inlined_frames.insert(post_send_caller, InlinedFrame { blockiseq, return_block: continuation, pop });
                inlined_this_pass.insert(post_send_caller);
                // A non-local `return` from a literal block in the callee may jump to
                // `continuation` once the block is inlined in a later pass.
                if matches!(inline_call, InlineCall::Send { .. }) && iseq_has_literal_block_with_return(iseq) {
                    self.blocks[continuation].pinned = true;
                }

                let args = match send.insn(self) {
                    Insn::SendDirect(data) => data.args.to_vec(),
                    Insn::InvokeBlockIseqDirect { args, .. } => args.clone(),
                    _ => unreachable!("position {send_insn_id} is not a SendDirect or InvokeBlockIseqDirect"),
                };

                // Split the original block at the SendDirect's position. Pre-Send
                // instructions stay in `block`; the SendDirect itself is consumed
                // (we alias its uses to the continuation's return-value Param
                // below); everything after, including the original terminator,
                // moves onto the continuation. We split before adding new
                // instructions to either block so that the param-initialization
                // constants land in `block` at the correct position (after the
                // pre-Send body, before the PushLightweightFrame and Jump we add
                // last).
                let tail = self.blocks[block].insns.split_off(send_pos);
                debug_assert!(self.is_send_direct(tail[0]) || self.is_invoke_block_iseq_direct(tail[0]));

                let omitted_opt_num = opt_num - passed_opt_num;
                // SendDirect passes the hidden kw_bits local as the argument after the keywords.
                let kw_bits_slots = usize::from(callee_kw_bits_local_idx(iseq).is_some());
                let param_args_end = lead_num + opt_num + rest_slots + post_num + kw_num + kw_bits_slots;
                let callee_entry_body_block = add_result.body_entry_block
                    .expect("inlined compilation always produces a body entry block");

                // Map callee body entry params to caller values:
                //
                // The callee's body entry block has params: [self, local0, local1, ..., stack0, stack1, ...]
                // The first param is self (recv); the rest follow the callee's local
                // table order (lead, opt, post, kw, then any hidden kw_bits slot, then
                // non-parameter locals). The caller pushes args without gaps, so we map
                // locals to args by category:
                //
                //   * lead locals (indices 0..lead_num) and filled optional locals
                //     (lead_num..lead_num + passed_opt_num) take args in order.
                //   * unfilled optional locals (lead_num + passed_opt_num..lead_num + opt_num)
                //     are nil-initialized; the body's default-init code overwrites them.
                //   * post-required, keyword, and hidden kw_bits locals
                //     (lead_num + opt_num..param_args_end) take the trailing args, but
                //     their position in the local table leaves a gap of
                //     (opt_num - passed_opt_num) above the args' compact layout, so we
                //     shift the arg index down by that amount. Keyword args follow this
                //     same arithmetic because SendDirect argument planning already
                //     reordered them into callee table order with defaults filled in.
                //     The kw_bits arg is a fixnum constant, so `checkkeyword` in the
                //     inlined body lowers to a `FixnumBitCheck` against a constant.
                //   * any remaining non-parameter locals are nil-initialized.
                let callee_body_params: Vec<InsnId> = self.blocks[callee_entry_body_block].params.clone();

                // First param is self. A block's self is the self captured when the block was created.
                let recv = match inline_call {
                    InlineCall::Send { recv } => recv,
                    InlineCall::InvokeBlock { captured } => {
                        let offset: i32 = std::mem::offset_of!(rb_captured_block, self_).try_into().unwrap();
                        self.load_field(block, captured, FieldName::captured_self, offset, types::BasicObject)
                    }
                };
                self.inline_frame_selfs.insert(post_send_caller, recv);
                if matches!(inline_call, InlineCall::Send { .. }) && unsafe { rb_zjit_iseq_method_unrefined_p(cme) } {
                    self.unrefined_inline_method_frames.insert(post_send_caller);
                }
                if !callee_body_params.is_empty() {
                    self.make_equal_to(callee_body_params[0], recv);
                }

                // Next params are locals.
                let num_locals = callee_body_params.len() - 1; // -1 for self
                for (i, &param_id) in callee_body_params[1..].iter().enumerate() {
                    if i < lead_num + passed_opt_num {
                        // Lead local or filled optional: arg index matches local index.
                        self.make_equal_to(param_id, args[i]);
                    } else if i < lead_num + opt_num {
                        // Unfilled optional: nil-initialized; default-init code will overwrite.
                        let nil = self.push_insn(block, Insn::Const { val: Const::Value(Qnil) });
                        self.make_equal_to(param_id, nil);
                    } else if i < param_args_end {
                        // Post-required, keyword, or kw_bits local: the arg sits compactly
                        // after the filled optionals, so shift the arg index down by the gap
                        // of unfilled optionals between the optional and post regions.
                        self.make_equal_to(param_id, args[i - omitted_opt_num]);
                    } else if i < num_locals {
                        // Non-parameter local: nil-initialized.
                        let nil = self.push_insn(block, Insn::Const { val: Const::Value(Qnil) });
                        self.make_equal_to(param_id, nil);
                    }
                }

                // Clear the callee body entry block's params since we've aliased
                // them via make_equal_to rather than passing them as branch
                // arguments. This keeps validation happy (the Jump passes 0 args).
                self.blocks[callee_entry_body_block].params.clear();

                // Set up the continuation block: a single Param merges all return
                // values jumped in from the callee's leaves, then PopLightweightFrame
                // unwinds the inlined frame before any post-call code runs. The
                // tail collected above (post-Send instructions plus the original
                // terminator) is grafted on after, skipping the SendDirect at
                // tail[0] which is being consumed.
                let return_val_param = self.push_insn(continuation, Insn::Param);
                self.push_insn(continuation, Insn::PopInlineFrame {
                    iseq,
                    argc: args_len,
                    state,
                });

                // Start at 1 to skip over the SendDirect at position 0.
                for &id in &tail[1..] {
                    self.push_insn_id(continuation, id);
                }

                // The original SendDirect result is now the continuation's return value param.
                self.make_equal_to(send_insn_id, return_val_param);

                // Keep the caller FrameState that inlined callee Snapshots point at
                // as a distinct Snapshot instead of rewriting the consumed SendDirect.
                self.push_insn_id(block, post_send_caller);

                // Insert PushLightweightFrame and jump to callee body entry.
                let captured = if let InlineCall::InvokeBlock { captured } = inline_call { Some(captured) } else { None };
                self.push_insn(block, Insn::PushInlineFrame {
                    iseq, cme, recv, num_args: args_len.try_into().unwrap(), block: call_block, state, exit_state, captured,
                });
                self.count(block, if captured.is_some() { Counter::inline_block_optimized_send_count } else { Counter::inline_iseq_optimized_send_count });
                self.push_insn(block, Insn::Jump(BranchEdge {
                    target: callee_entry_body_block,
                    args: vec![],
                }));

                // Append the callee's profile entries. The callee body was emitted directly into
                // this Function, so its Snapshot and operand InsnIds already live in caller space.
                if let Some(caller_profiles) = self.profiles.as_mut() {
                    caller_profiles.append(&add_result.profiles);
                } else {
                    self.profiles = Some(add_result.profiles);
                }

                // The post-Send tail now lives in `continuation` and may itself
                // contain further inlinable SendDirects. Queue it for scanning
                // so we handle every SendDirect at the current level in this
                // single inline_methods call.
                worklist.push_back(continuation);

                // The callee's `yield`s to a literal block are InvokeBlockIseqDirect already.
                // If the block may throw, inline it in this pass, while no other optimization
                // has touched `continuation`, so that its `break` can jump to `continuation`. Do the
                // same for a block that yields to a block that may throw, to inline that block too.
                if throwing_blockiseq.is_some() || yields_to_throwing_block {
                    worklist.extend((pre_blocks_len..self.blocks.len()).map(BlockId::from).filter(|&b| b != continuation));
                }

                // Done with this block: the rest of it is in `continuation`.
                break;
            }
        }

        if did_inline {
            self.infer_types();
        }

        did_inline
    }

    /// Find the inlined method frame that a `yield` in the frame of `state` yields to, i.e. the frame
    /// of its local method, and the FrameState it's suspended at. A block frame on the way must have
    /// been inlined at a `yield` to a literal block of an inlined method frame, whose caller is the
    /// block's parent frame, e.g. the block of `paths.each { |path| yield path }` in an inlined method.
    /// Like the EP walk of `yield`, each block frame goes one level up to its parent frame.
    ///
    /// If `pops` is given, the frames from `state`'s frame up to the method frame (exclusive) are
    /// pushed to it, innermost first, and unwinding any of them must not run an ensure clause.
    fn inlined_local_frame(&self, state: &FrameState, mut pops: Option<&mut Vec<InlineFramePop>>) -> Option<(InlinedFrame, FrameState)> {
        let frame = *self.inlined_frames.get(&state.caller()?)?;
        if frame.pop.iseq != state.iseq {
            return None;
        }
        match unsafe { rb_get_iseq_body_type(state.iseq) } {
            ISEQ_TYPE_METHOD => return Some((frame, state.clone())),
            ISEQ_TYPE_BLOCK => {}
            _ => return None,
        }
        if let Some(pops) = pops.as_deref_mut() {
            if self.frame_runs_ensure(state) {
                return None;
            }
            pops.push(frame.pop);
        }
        self.yielded_block_local_frame(state.iseq, self.frame_state_ref(frame.pop.state), pops)
    }

    /// Find the inlined method frame that a `yield` in the block `block_iseq` yields to, when the
    /// block is pushed by the `yield` suspended at `yield_state`. See inlined_local_frame.
    fn yielded_block_local_frame(&self, block_iseq: IseqPtr, yield_state: &FrameState, mut pops: Option<&mut Vec<InlineFramePop>>) -> Option<(InlinedFrame, FrameState)> {
        // A bmethod frame is a block frame too, but it's pushed by a call, and its parent frame is
        // the one that made the Proc.
        if u32::try_from(unsafe { rb_zjit_insn_to_bare_insn(yield_state.get_opcode()) }) != Ok(YARVINSN_invokeblock) {
            return None;
        }
        let (yielder, yielder_state) = self.inlined_local_frame(yield_state, pops.as_deref_mut())?;
        if yielder.blockiseq != Some(block_iseq) {
            return None;
        }
        if let Some(pops) = pops.as_deref_mut() {
            if self.frame_runs_ensure(&yielder_state) {
                return None;
            }
            pops.push(yielder.pop);
        }
        // The yielder's caller passed the block as a literal block, so it's the block's parent frame.
        self.inlined_local_frame(self.frame_state_ref(yielder.pop.state), pops)
    }

    /// Return true if unwinding the frame of `state` at the instruction it's suspended at would run
    /// an ensure clause
    fn frame_runs_ensure(&self, state: &FrameState) -> bool {
        let epc = u32::try_from(state.insn_idx()).unwrap() + insn_len(usize::try_from(state.get_opcode()).unwrap());
        unsafe { rb_zjit_iseq_ensure_covers_p(state.iseq, epc) }
    }

    /// Find where a `break` or non-local `return` from an inlined block can go without a `throw`.
    /// It involves these control frames (`rb_control_frame_t`, not native frames):
    ///
    /// * the block frame, which is about to be inlined
    /// * if the `yield` is in a block of the method, e.g. `paths.each { |path| yield path }`, the
    ///   frames of the blocks in between. They must be inlined too.
    /// * the method frame that yields to the block. It must have been inlined with the block as its
    ///   literal block. For a `break`, it must have been inlined in this `inline_methods` pass, so
    ///   its return block can still take new edges.
    /// * the block's local frame, which called the method
    ///
    /// Like vm_throw_start() and vm_exec_handle_exception(), a `break` pops the method frame and
    /// resumes the local frame after the call, and a `return` pops the method frame and returns
    /// from the local frame. Both pop the frames in between first, see inlined_block_unwind_pops.
    /// This gives up when popping a frame would run an ensure clause.
    fn inlined_block_throw_targets(&self, inlined_this_pass: &HashSet<InsnId>, block_pop: InlineFramePop) -> Option<InlinedBlockThrowTargets> {
        let yield_state = self.frame_state_ref(block_pop.state);
        let mut pops = vec![];
        let (yielder, yielder_state) = self.inlined_local_frame(yield_state, Some(&mut pops))?;
        if yielder.blockiseq != Some(block_pop.iseq) || self.frame_runs_ensure(&yielder_state) {
            return None;
        }

        // `break` resumes the local frame after the call, which is where `return_block` starts, if
        // the catch table says it's not an orphan `break`.
        let local_state = self.frame_state_ref(yielder.pop.state);
        let call_epc = self.blocks[yielder.return_block].insn_idx;
        // A `throw` fires b_return and return for the frames it unwinds, as their `leave` would. A jump
        // or a direct return fires nothing, so keep the `throw` when a TracePoint may listen for them.
        let mut unwound = [block_pop.iseq, yielder.pop.iseq, local_state.iseq].into_iter().chain(pops.iter().map(|pop| pop.iseq));
        if unwound.any(|iseq| unsafe { rb_zjit_iseq_return_traced_p(iseq) }) {
            return None;
        }
        let break_target = (inlined_this_pass.contains(&yielder_state.caller()?)
            && unsafe { rb_zjit_iseq_break_lands_p(local_state.iseq, block_pop.iseq, call_epc) })
            .then_some(yielder.return_block);

        // `return` returns from the local frame if it's a method frame whose ensure clause doesn't
        // cover the call. A local frame without a caller is not an inlined frame, so it's the frame
        // of the ISEQ that this function compiles. If the local frame is inlined, we jump to its
        // return block, which must be pinned so that it's not optimized assuming its existing
        // incoming edges. It also must still be reachable: dead code elimination doesn't keep
        // values that only unreachable blocks use.
        let (can_return, local_return_block) = match local_state.caller() {
            None => (true, None),
            Some(local_caller) => match self.inlined_frames.get(&local_caller) {
                Some(local) if self.blocks[local.return_block].pinned && self.reverse_post_order().contains(&local.return_block) => {
                    (true, Some(local.return_block))
                }
                _ => (false, None),
            },
        };
        let return_yielder_pop = (can_return
            && unsafe { rb_get_iseq_body_type(local_state.iseq) } == ISEQ_TYPE_METHOD
            && !unsafe { rb_zjit_iseq_ensure_covers_p(local_state.iseq, call_epc) })
            .then_some(yielder.pop);

        // The block needs a `throw` that becomes a jump or a Return, or there is nothing to skip
        let throw_has_target = |throw_state: u32| match throw_state & VM_THROW_STATE_MASK {
            RUBY_TAG_BREAK => break_target.is_some(),
            RUBY_TAG_RETURN => return_yielder_pop.is_some(),
            _ => false,
        };
        if !iseq_any_throw(block_pop.iseq, |throw_state, epc| throw_has_target(throw_state) && block_throw_unwinds(block_pop.iseq, throw_state, epc)) {
            return None;
        }
        Some(InlinedBlockThrowTargets { block_pop, break_target, return_yielder_pop, local_return_block })
    }

    /// The frames that a `break` or non-local `return` from the block inlined with `targets` pops
    /// before the method frame that yielded to the block: the block frame, then the frames between
    /// the `yield` and the method frame, innermost first.
    fn inlined_block_unwind_pops(&self, targets: &InlinedBlockThrowTargets) -> Vec<InlineFramePop> {
        let mut pops = vec![targets.block_pop];
        self.inlined_local_frame(self.frame_state_ref(targets.block_pop.state), Some(&mut pops))
            .expect("checked by inlined_block_throw_targets");
        pops
    }

    fn load_shape(&mut self, block: BlockId, recv: InsnId) -> InsnId {
        self.load_field(block, recv, FieldName::shape_id, unsafe { rb_shape_id_offset() }, types::CShape)
    }

    fn guard_shape(&mut self, block: BlockId, val: InsnId, expected: ShapeId, state: InsnId, recompile: Option<Recompile>) -> InsnId {
        self.push_insn(block, Insn::GuardBitEquals {
            val,
            expected: Const::CShape(expected),
            reason: Box::new(SideExitReason::GuardShape(expected)),
            state,
            recompile,
        })
    }

    fn load_ivar_c_call(&mut self, block: BlockId, recv: InsnId, ivar_index: attr_index_t) -> InsnId {
        // rb_ivar_get_at can raise Ractor::IsolationError on classes and modules.
        let ivar_index_insn = self.push_insn(block, Insn::Const { val: Const::CAttrIndex(ivar_index) });
        self.push_insn(block, Insn::CCall {
            cfunc: rb_ivar_get_at_no_ractor_check as *const u8,
            recv,
            args: vec![ivar_index_insn],
            name: ID!(rb_ivar_get_at_no_ractor_check),
            owner: Qnil,
            return_type: types::BasicObject,
            elidable: true })
    }

    fn load_ivar_embedded(&mut self, block: BlockId, recv: InsnId, id: ID, ivar_index: attr_index_t) -> InsnId {
        // See ROBJECT_FIELDS() from include/ruby/internal/core/robject.h
        let offset = ROBJECT_OFFSET_AS_ARY
            + (SIZEOF_VALUE * ivar_index.to_usize()) as i32;
        self.load_field(block, recv, id.into(), offset, types::BasicObject)
    }

    /// Guard that `recv` is a heap allocated object
    fn guard_heap(&mut self, block: BlockId, recv: InsnId, state: InsnId) -> InsnId {
        self.push_insn(block, Insn::GuardType { val: recv, guard_type: types::HeapBasicObject, state, recompile: None })
    }

    fn load_ivar(&mut self, block: BlockId, self_val: InsnId, recv_type: ProfiledType, id: ID) -> InsnId {
        // Too-complex shapes use hash tables; rb_shape_get_iv_index doesn't support them.
        // Callers must filter these out before calling load_ivar.
        assert!(!recv_type.shape().is_complex(), "load_ivar called with too-complex shape");
        let mut ivar_index: attr_index_t = 0;
        if ! unsafe { rb_shape_get_iv_index(recv_type.shape().0, id, &mut ivar_index) } {
            // If there is no IVAR index, then the ivar was undefined when we
            // entered the compiler.  That means we can just return nil for this
            // shape + iv name
            return self.push_insn(block, Insn::Const { val: Const::Value(Qnil) });
        }

        let layout = recv_type.shape().layout();
        // Callers must take the SingleRactorMode patch point before specializing a class read.
        debug_assert!(layout != ShapeLayout::RClass || !unsafe { rb_jit_multi_ractor_p() });

        match layout {
            ShapeLayout::RClass | ShapeLayout::Extended => {
                let offset = if layout == ShapeLayout::RClass {
                    RCLASS_OFFSET_PRIME_FIELDS_OBJ
                } else {
                    TDATA_OFFSET_FIELDS_OBJ
                };

                let fields_obj = self.load_field(block, self_val, FieldName::fields_obj, offset, types::IMemo);
                // All fields objects are embedded
                self.load_ivar_embedded(block, fields_obj, id, ivar_index)
            },
            ShapeLayout::RObject => {
                self.load_ivar_embedded(block, self_val, id, ivar_index)
            },
            ShapeLayout::Other => {
                // Non-T_OBJECT, non-class/module, non-typed-data: fall back to C call
                self.load_ivar_c_call(block, self_val, ivar_index)
            }
        }
    }

    /// Profiled heap receiver types of `class` at `state`, de-duplicated by shape, for
    /// shape-specializing an attr_reader/attr_writer on a receiver of a statically known class.
    fn attr_receiver_profiles(&self, recv: InsnId, class: VALUE, state: InsnId) -> Vec<ProfiledType> {
        let Some(profiles) = self.profiles.as_ref() else { return vec![] };
        let summary = self.profile_summary(profiles, recv, state);
        let mut result: Vec<ProfiledType> = vec![];
        for &profiled_type in summary.buckets().iter().chain(profiles.refined_receiver_types(state)) {
            if profiled_type.is_empty() || profiled_type.flags().is_immediate() || profiled_type.class() != class {
                continue;
            }
            if result.iter().any(|seen| seen.shape() == profiled_type.shape()) {
                continue;
            }
            result.push(profiled_type);
        }
        result
    }

    /// Reason for an attr_reader GetIvar C call on a receiver whose class is known but which has no profiled shape.
    fn getivar_fallback_reason(resolution: ReceiverTypeResolution) -> Counter {
        match resolution {
            ReceiverTypeResolution::Megamorphic => Counter::getivar_fallback_megamorphic,
            ReceiverTypeResolution::SkewedMegamorphic { .. } => Counter::getivar_fallback_skewed_megamorphic,
            ReceiverTypeResolution::Polymorphic => Counter::getivar_fallback_polymorphic,
            ReceiverTypeResolution::NoProfile => Counter::getivar_fallback_no_profile,
            _ => Counter::getivar_fallback_not_monomorphic,
        }
    }

    /// Reading an ivar off a class or module is Ractor-dependent: only the owner Ractor may
    /// write them, and a non-owner must check that the value it reads is shareable. Any other
    /// receiver is Ractor-independent, because a shareable object's ivars can no longer change
    /// and an unshareable one is only reachable from its own Ractor.
    fn assume_ivar_read_ractor_independent(&mut self, block: BlockId, shape: ShapeId, state: InsnId) -> bool {
        shape.layout() != ShapeLayout::RClass || self.assume_single_ractor_mode(block, state)
    }

    fn try_emit_optimized_getivar(&mut self, block: BlockId, self_val: InsnId, id: ID, profiled_type: ProfiledType, state: InsnId) -> Result<InsnId, Counter> {
        if profiled_type.flags().is_immediate() {
            // Instance variable lookups on immediate values are always nil
            return Err(Counter::getivar_fallback_immediate);
        }
        assert!(profiled_type.shape().is_valid());
        if profiled_type.shape().is_complex() {
            // too-complex shapes can't use index access
            return Err(Counter::getivar_fallback_complex);
        }
        if self.policy.no_side_exits {
            // On the final version, skip GetIvar shape specialization.
            // iseq_to_hir already generates polymorphic branches with a
            // GetIvar C call fallback for getinstancevariable, so we don't
            // need to wrap it again here.
            return Err(Counter::getivar_fallback_no_side_exits);
        }
        if !self.assume_ivar_read_ractor_independent(block, profiled_type.shape(), state) {
            return Err(Counter::getivar_fallback_multi_ractor);
        }
        let self_val = self.guard_heap(block, self_val, state);
        let shape = self.load_shape(block, self_val);
        self.guard_shape(block, shape, profiled_type.shape(), state, Some(Recompile));
        Ok(self.load_ivar(block, self_val, profiled_type, id))
    }

    fn prepare_optimized_setivar(&mut self, id: ID, profiled_type: ProfiledType) -> Result<SetIvarSpec, Counter> {
        if profiled_type.flags().is_immediate() {
            // Instance variable writes on immediate values raise.
            return Err(Counter::setivar_fallback_immediate);
        }

        let extended_robject = match profiled_type.shape().layout() {
            ShapeLayout::RObject => false,
            ShapeLayout::Extended if profiled_type.flags().is_t_object() => true,
            _ => return Err(Counter::setivar_fallback_not_t_object),
        };

        assert!(profiled_type.shape().is_valid());
        if profiled_type.shape().is_frozen() {
            // Can't set ivars on frozen objects
            return Err(Counter::setivar_fallback_frozen);
        }
        if profiled_type.shape().is_complex() {
            // too-complex shapes can't use index access
            return Err(Counter::setivar_fallback_complex);
        }
        let mut ivar_index: attr_index_t = 0;
        let mut next_shape = profiled_type.shape();
        if !unsafe { rb_shape_get_iv_index(profiled_type.shape().0, id, &mut ivar_index) } {
            // Updating the fields object's shape requires preserving its private layout and
            // capacity bits, which can differ from the owning RObject's. Existing ivars do not
            // change either shape, so they can still use the fast path.
            if extended_robject {
                return Err(Counter::setivar_fallback_shape_transition);
            }

            // Current shape does not contain this ivar; do a shape transition.
            let current_shape_id = profiled_type.shape();
            let class = profiled_type.class();
            // We're only looking at T_OBJECT so ignore all of the imemo stuff.
            assert!(profiled_type.flags().is_t_object());
            next_shape = ShapeId(unsafe { rb_shape_transition_add_ivar_no_warnings(current_shape_id.0, id, class) });
            // If the VM ran out of shapes, or this class generated too many leaf,
            // it may be de-optimized into OBJ_COMPLEX_SHAPE (hash-table).
            let new_shape_complex = unsafe { rb_jit_shape_complex_p(next_shape.0) };
            // TODO(max): Is it OK to bail out here after making a shape transition?
            if new_shape_complex {
                return Err(Counter::setivar_fallback_new_shape_complex);
            }
            let ivar_result = unsafe { rb_shape_get_iv_index(next_shape.0, id, &mut ivar_index) };
            assert!(ivar_result, "New shape must have the ivar index");
            let current_capacity = unsafe { rb_jit_shape_capacity(current_shape_id.0) };
            let next_capacity = unsafe { rb_jit_shape_capacity(next_shape.0) };
            // If the new shape has a different capacity, or is COMPLEX, we'll have to
            // reallocate it.
            let needs_extension = next_capacity != current_capacity;
            if needs_extension {
                return Err(Counter::setivar_fallback_new_shape_needs_extension);
            }
            // Fall through to preparing the ivar write.
        }

        Ok(SetIvarSpec { profiled_type, ivar_index, next_shape })
    }

    fn emit_optimized_setivar(&mut self, block: BlockId, self_val: InsnId, id: ID, val: InsnId, spec: SetIvarSpec) {
        let offset = ROBJECT_OFFSET_AS_ARY + (SIZEOF_VALUE * spec.ivar_index.to_usize()) as i32;

        // See ROBJECT_FIELDS() from include/ruby/internal/core/robject.h
        let (ivar_storage, embedded) = match spec.profiled_type.shape().layout() {
            ShapeLayout::RObject => { // AKA embedded
                (self_val, true)
            },
            ShapeLayout::Extended => {
                let fields = self.load_field(block, self_val, FieldName::as_heap, ROBJECT_OFFSET_AS_HEAP_FIELDS, types::IMemo);
                (fields, false)
            },
            ShapeLayout::Other | ShapeLayout::RClass => {
                panic!("This is a T_OBJECT only path (for now)")
            }
        };

        self.push_insn(block, Insn::StoreField { recv: ivar_storage, id: id.into(), offset, val, num_bits: types::BasicObject.num_bits() });
        self.write_barrier(block, ivar_storage, val);
        if spec.next_shape != spec.profiled_type.shape() {
            // Write the new shape ID
            let shape_id = self.push_insn(block, Insn::Const { val: Const::CShape(spec.next_shape) });
            let shape_id_offset = unsafe { rb_shape_id_offset() };

            if !embedded {
                // FIXME: We need to strip the SHAPE_ID_FL_PRIVATE_MASK from the shape for `ivar_storage`.
                // see `RBASIC_SET_SHAPE_ID`.
                // This path is currently dead code, see the FIXME in `prepare_optimized_setivar`
                self.push_insn(block, Insn::StoreField { recv: ivar_storage, id: FieldName::shape_id, offset: shape_id_offset, val: shape_id, num_bits: types::CShape.num_bits() });
            }
            self.push_insn(block, Insn::StoreField { recv: self_val, id: FieldName::shape_id, offset: shape_id_offset, val: shape_id, num_bits: types::CShape.num_bits() });
        }
    }

    fn gen_guards_for_symbol_block_arg(&mut self, block: BlockId, send_block: Option<BlockHandler>, state: InsnId) -> Option<BlockHandler> {
        let Some(BlockHandler::BlockArgSymbol(block_arg)) = send_block else {
            return send_block;
        };
        let symbol = if self.is_a(block_arg, types::StaticSymbol) {
            block_arg
        } else {
            self.guard_type_recompile(block, block_arg, types::StaticSymbol, state, Recompile)
        };
        let assumed = self.assume_root_box(block, state)
            && self.assume_expected_cfunc(block, unsafe { rb_cSymbol }, ID!(to_proc), rb_sym_to_proc as _, state);
        assert!(assumed, "checked before specializing the send");
        // With refinements in the caller's cref, vm_caller_setup_arg_block() makes a refined lambda.
        // An inlined method frame runs with the cref of its method entry, which never gets
        // refinements later, so check it at run time only if it may have some now.
        let unrefined = self.frame_state_ref(state).caller().is_some_and(|caller| self.unrefined_inline_method_frames.contains(&caller));
        if !unrefined {
            let ep = self.get_ep(block, 0);
            let cref = self.push_insn(block, Insn::GetCref { ep });
            let refinements = self.load_field(block, cref, FieldName::refinements, RUBY_OFFSET_CREF_REFINEMENTS as i32, types::RubyValue);
            self.push_insn(block, Insn::GuardBitEquals {
                val: refinements,
                expected: Const::Value(Qnil),
                reason: Box::new(SideExitReason::BlockArgRefinements),
                state,
                recompile: Some(Recompile),
            });
        }
        Some(BlockHandler::BlockArgSymbol(symbol))
    }

    fn gen_patch_points_for_optimized_ccall(&mut self, block: BlockId, recv_class: VALUE, method_id: ID, cme: *const rb_callable_method_entry_struct, state: InsnId) {
        self.push_insn(block, Insn::PatchPoint { invariant: Invariant::NoTracePoint, state });
        self.push_insn(block, Insn::PatchPoint { invariant: Invariant::MethodRedefined { klass: recv_class, method: method_id, cme }, state });
    }

    /// Side exit back to the state after a send.
    /// Using the pre-send snapshot would re-execute the send in the interpreter.
    fn gen_post_send_no_ep_escape_patch_point(&mut self, block: BlockId, state: &FrameState, insn_idx: u32) {
        let iseq = state.iseq;
        let mut reload_state = state.clone();
        reload_state.insn_idx = insn_idx.to_usize();
        reload_state.pc = unsafe { rb_iseq_pc_at_idx(iseq, insn_idx) };
        let reload_exit_id = self.push_insn(block, Insn::Snapshot { state: Box::new(reload_state) });
        self.push_insn(block, Insn::PatchPoint { invariant: Invariant::NoEPEscape(iseq), state: reload_exit_id });
    }

    /// After a call that takes a block iseq, reload the locals that the block (or any iseq nested
    /// within it) may have written. This covers syntactically visible local writes where the
    /// environment does not escape. Exordinary modifications through `Binding` and debug.h APIs are
    /// handled via patchpoints.
    fn reload_locals_modified_by_block(
        &mut self,
        block: BlockId,
        iseq: IseqPtr,
        blockiseq: IseqPtr,
        state: &mut FrameState,
        ep_escaped: bool,
    ) {
        let to_reload: &mut dyn Iterator<Item = usize> = if ep_escaped {
            // Reload everything when working with an escaped environment
            &mut (0..state.locals.len())
        } else {
            // When not escaped, only reload syntactically visible local modifications
            let params = unsafe { iseq.params() };
            let block_param_local_idx: Option<usize> = if params.flags.has_block() != 0 {
                params.block_start.try_into().ok()
            } else {
                None
            };
            let outer_variables = unsafe { blockiseq.outer_variables() };
            &mut (0..state.locals.len()).filter(move |&local_idx| {
                let id = unsafe { rb_zjit_local_id(iseq, local_idx.try_into().unwrap()) };
                let access = outer_variables.local_access(id);
                if block_param_local_idx == Some(local_idx) {
                    // The block param slot is special: `getblockparam` come from a syntactic read,
                    // but operationally can write to the local slot. So, reload it whenever the
                    // block references it at all (read or write), not just on a setlocal.
                    access.is_some()
                } else {
                    access == Some(OuterLocalAccess::ReadWrite)
                }
            })
        };

        let mut base: Option<InsnId> = None;
        for local_idx in to_reload {
            let ep_offset = local_idx_to_ep_offset(iseq, local_idx);
            let ep_offset_u32 = u32::try_from(ep_offset)
                .unwrap_or_else(|_| panic!("Could not convert ep_offset {ep_offset} to u32"));
            let recv = *base.get_or_insert_with(|| {
                let base_insn = if !ep_escaped { Insn::LoadSP } else { Insn::GetEP { level: 0 } };
                self.push_insn(block, base_insn)
            });
            let val = if !ep_escaped {
                self.get_local_from_sp(block, iseq, recv, ep_offset_u32, types::BasicObject)
            } else {
                self.get_local_from_ep(block, iseq, recv, ep_offset_u32, 0, types::BasicObject)
            };
            state.setlocal(ep_offset_u32, val);
        }
    }

    /// Before a call that may observe this frame, put the locals in `spilled` into frame memory
    /// and return the `Snapshot` that the call should use as its deopt state. Returns `None` when
    /// there is nothing to spill, so callers keep the snapshot they already have.
    ///
    /// Locals put in memory end up in the set [`field@FrameState::spilled_locals`].
    fn spill_locals(&mut self, block: BlockId, state: &FrameState, spilled: LocalSet, ep_escaped: bool) -> Option<InsnId> {
        if spilled.is_empty() {
            return None;
        }
        if !ep_escaped {
            let iseq = state.iseq;
            let mut sp: Option<InsnId> = None;
            for local_idx in 0..state.locals.len() {
                if !spilled.get(local_idx) {
                    continue;
                }
                let val = state.locals[local_idx];
                let ep_offset = local_idx_to_ep_offset(iseq, local_idx);
                let local_id = unsafe { rb_zjit_local_id(iseq, local_idx.try_into().unwrap()) };
                let recv = *sp.get_or_insert_with(|| self.push_insn(block, Insn::LoadSP));
                self.push_insn(block, Insn::StoreField {
                    recv,
                    id: local_id.into(),
                    offset: -(SIZEOF_VALUE_I32 * (ep_offset + 1)),
                    val,
                    num_bits: types::BasicObject.num_bits(),
                });
            }
        }
        let mut spilled_state = state.clone();
        spilled_state.spilled_locals = spilled;
        Some(self.push_insn(block, Insn::Snapshot { state: Box::new(spilled_state) }))
    }

    fn count_not_inlined_cfunc(&mut self, block: BlockId, cme: *const rb_callable_method_entry_t) {
        let owner = unsafe { (*cme).owner };
        let called_id = unsafe { (*cme).called_id };
        let qualified_method_name = qualified_method_name(owner, called_id);
        let not_inlined_cfunc_counter_pointers = ZJITState::get_not_inlined_cfunc_counter_pointers();
        let counter_ptr = not_inlined_cfunc_counter_pointers.entry(qualified_method_name.clone()).or_insert_with(|| Box::new(0));
        let counter_ptr = &mut **counter_ptr as *mut u64;

        self.push_insn(block, Insn::IncrCounterPtr { counter_ptr });
    }

    fn count_iseq_calls(&mut self, block: BlockId) {
        let iseq_name = iseq_get_location(self.iseq, 0);
        let access_counter_ptrs = crate::state::ZJITState::get_iseq_calls_count_pointers();
        let counter_ptr = access_counter_ptrs.entry(iseq_name.to_string()).or_insert_with(|| Box::new(0));
        let counter_ptr: &mut u64 = counter_ptr.as_mut();

        self.push_insn(block, Insn::IncrCounterPtr { counter_ptr });
    }

    fn count_not_annotated_cfunc(&mut self, block: BlockId, send: InsnId, cme: *const rb_callable_method_entry_t) {
        let owner = unsafe { (*cme).owner };
        let called_id = unsafe { (*cme).called_id };
        let qualified_method_name = qualified_method_name(owner, called_id);
        let not_annotated_cfunc_counter_pointers = ZJITState::get_not_annotated_cfunc_counter_pointers();
        let counter_ptr = not_annotated_cfunc_counter_pointers.entry(qualified_method_name.clone()).or_insert_with(|| Box::new(0));
        let counter_ptr = &mut **counter_ptr as *mut u64;

        debug_assert!(self.insns[send].is_send());
        let counter = self.push_insn(block, Insn::IncrCounterPtr { counter_ptr });
        self.send_counters.insert(counter, send);
    }

    /// Convert `Send` instructions with no profile data into `SideExit` with recompile info.
    /// This runs after strength reduction passes (type_specialize, inline) so
    /// that sends that can be optimized without profiling (e.g. known CFUNCs) are already handled.
    /// The remaining no-profile sends are turned into side exits that trigger recompilation with
    /// fresh profile data.
    fn convert_no_profile_sends(&mut self) {
        // On the final version, recompilation is not possible, so converting sends to
        // SideExits would just add overhead (the exit fires every time without benefit).
        // Keep them as Send fallbacks so the interpreter handles them directly.
        let payload = get_or_create_iseq_payload(self.iseq);
        if payload.versions.len() + 1 >= payload.max_versions() {
            return;
        }
        for block in self.reverse_post_order() {
            let old_insns = std::mem::take(&mut self.blocks[block].insns);
            assert!(self.blocks[block].insns.is_empty());
            for insn_id in old_insns {
                match self.resolve(insn_id).insn(self) {
                    &Insn::Send { state, reason: SendFallbackReason::SendNoProfiles, .. } => {
                        self.push_insn(block, Insn::SideExit { state, reason: Box::new(SideExitReason::NoProfileSend), recompile: Some(Recompile) });
                        // SideExit is a terminator; don't add remaining instructions
                        break;
                    }
                    _ => {
                        self.push_insn_id(block, insn_id);
                    }
                }
            }
        }
    }

    /// ZJIT uses block parameters in HIR SSA representation.
    /// Sometimes, we can prove that a block param is only called with a single value.
    /// This pass identifies such trivial block params and replaces them with the concretized value.
    /// This produces a minimal SSA representation amenable to further optimizations.
    /// The implementation is inspired from algorithm 2 in <https://c9x.me/compile/bib/braun13cc.pdf>.
    fn remove_trivial_block_params(&mut self) {
        // Each block param is lifted to an abstract domain of ParamValues.
        // The lattice is simple. None is Bottom, Multiple is Top, and One is between both.
        // During analysis, all block params start with None.
        // New values passed to the block transition up the lattice.
        // Trivial block params have one unique value. This is the case we optimize away.
        // Lattice structure taken from cranelift: <https://github.com/bytecodealliance/wasmtime/blob/main/cranelift/codegen/src/remove_constant_phis.rs>
        #[derive(Clone, Copy)]
        enum ParamValue {
            None,
            One(InsnId),
            Many
        }

        impl ParamValue {
            fn update(&mut self, value: InsnId) {
                *self = match *self {
                    ParamValue::None => ParamValue::One(value),
                    ParamValue::One(original) if original != value => ParamValue::Many,
                    other => other
                };
            }
        }

        // Helper function to remove selected indices from a vec in place
        fn prune_vec_by_indices<T>(v: &mut Vec<T>, indices: &[usize]) {
            let mut i: usize = 0;
            v.retain(|_| {
                let valid_id = !indices.contains(&i);
                i += 1;
                valid_id
            })
        }

        fn block_terminator(fun: &Function, block_id: BlockId) -> InsnId {
            *fun.blocks[block_id].insns().last().unwrap()
        }

        // The extra `&`/`&mut` tokens borrow the boxed CondBranchHasType payload's edges with the
        // same mutability as the match ergonomics give the other arms' bindings.
        macro_rules! edges_of {
            ($insn:expr, $($borrow:tt)+) => {
                match $insn {
                    Insn::Jump(edge) => [Some(edge), None],
                    Insn::CondBranch { if_true, if_false, .. } => [Some(if_true), Some(if_false)],
                    Insn::CondBranchHasType(insn) => [Some($($borrow)+ insn.if_true), Some($($borrow)+ insn.if_false)],
                    Insn::CondBranchTest { if_true, if_false, .. } => [Some(if_true), Some(if_false)],
                    Insn::CondBranchFixnumCmp(insn) => [Some($($borrow)+ insn.if_true), Some($($borrow)+ insn.if_false)],
                    _ => [None, None],
                }.into_iter().flatten()
            };
        }

        fn outgoing_edges(fun: &Function, block_id: BlockId) -> impl Iterator<Item = &BranchEdge> {
            let insn_id = block_terminator(fun, block_id);
            edges_of!(&fun.insns[insn_id], &)
        }

        fn outgoing_edges_mut(fun: &mut Function, block_id: BlockId) -> impl Iterator<Item = &mut BranchEdge> {
            let insn_id = block_terminator(fun, block_id);
            edges_of!(&mut fun.insns[insn_id], &mut)
        }

        // Instantiate the domain for abstract interpretation.
        // We store possible param values for each block
        let mut param_values: Vec<Vec<ParamValue>> = self.blocks.iter().map(|block| vec![ParamValue::None; block.params.len()]).collect();

        let blocks = self.reverse_post_order();

        // Collect blocks that terminate with Jump or CondBranch instructions that pass at least one block param along.
        let blocks_sending_params: Vec<BlockId> = blocks.iter().copied()
            .filter(|&block_id|
                outgoing_edges(self, block_id).any(|edge| !edge.args.is_empty()))
            .collect();

        // We only need to update blocks that have params. (Blocks without params cannot be improved)
        // Pinned blocks may get more incoming edges later, so their params are not trivial.
        let blocks_receiving_params: Vec<BlockId> = blocks.iter().copied()
            .filter(|&block_id|
                self.blocks[block_id].params().len() != 0 && !self.blocks[block_id].pinned)
            .collect();

        // Create a vec to represent trivial indices
        let max_params = blocks.iter().copied().map(|id| self.blocks[id].params.len()).max().unwrap_or(0);
        let mut trivial_indices: Vec<usize> = Vec::with_capacity(max_params);

        let mut changed = true;

        while changed {
            changed = false;

            // When trivial params are elided, the number of params per block can shrink.
            // When we reset each analysis loop, we do two things:
            // 1. Reset analysis state to None (bottom of the lattice)
            // 2. Shrink the number of params per row to match the params per block.
            //    This resizing occurs when former iterations have found and removed trivial params.
            for (row, block) in param_values.iter_mut().zip(&self.blocks) {
                row.truncate(block.params.len());
                row.as_mut_slice().fill(ParamValue::None);
            }

            // Scan through each jump, collecting edges with params to analyze from CondBranch and Jump insns.
            for block_id in &blocks_sending_params {
                // Use the results of abstract interpretation to update the states
                // Perform abstract interpretation
                for BranchEdge { target: block_id, args: params } in outgoing_edges(self, *block_id) {
                    for (i, param) in params.iter().enumerate() {
                        let param = self.find_id(*param);
                        // If the param is the same as passed into the block, it is a self loop and provides no new predecessor information.
                        if param == self.find_id(self.blocks[*block_id].params[i]) {
                            continue
                        }
                        param_values[*block_id][i].update(param);
                    }
                }
            }

            // Remove the trivial block params and fix up our SSA representation
            // This is done by as follows.
            // 1. Replace uses of the trivial params with the concretized value
            // 2. Remove trivial params from the basic block definition
            // 3. Remove trivial params from each CondBranch and Jump that targets the basic block that was just updated
            for block_id in &blocks_receiving_params {
                let block_preds = &param_values[*block_id];
                trivial_indices.clear();
                for (idx, state) in block_preds.iter().enumerate() {
                    if let ParamValue::One(_) = state {
                        trivial_indices.push(idx);
                    } else {
                        // If the param has a constant Ruby object associated with it, even if it
                        // is passed muliple InsnId, we can still optimize it away.
                        let param_id = self.blocks[*block_id].params[idx];
                        if let Some(obj) = self.type_of(param_id).ruby_object() {
                            let const_insn = self.prepend_insn(*block_id, Insn::Const { val: Const::Value(obj) });
                            self.insn_types[const_insn] = self.infer_type(const_insn);
                            self.make_equal_to(param_id, const_insn);
                            trivial_indices.push(idx);
                            changed = true;
                        }
                    }
                }

                // Replace uses of the trivial params with the concretized value
                for param_index in &trivial_indices {
                    if let ParamValue::One(insn_id) = block_preds[*param_index] {
                        self.make_equal_to(self.blocks[*block_id].params[*param_index], insn_id);
                        changed = true;
                    }
                }

                // Update the block
                prune_vec_by_indices(&mut self.blocks[*block_id].params, &trivial_indices);

                // Update the terminators (basic blocks can only branch at the terminator. This is where block params are passed)
                for jump_block_id in &blocks_sending_params {
                    for edge in outgoing_edges_mut(self, *jump_block_id) {
                        if edge.target == *block_id {
                            prune_vec_by_indices(&mut edge.args, &trivial_indices);
                        }
                    }
                }
            }
        }
    }


    fn optimize_load_store(&mut self) {
        // The state is a compile-time heap of (recv, offset) -> value, and the GetEP of each
        // level, which stays the same until the frame changes or a write to memory may have moved
        // the environment to the heap. Reusing it lets the loads of a local from a parent EP share
        // a key in the compile-time heap.
        let cfi = ControlFlowInfo::new(self);
        // The state at the end of each visited block. A block starts with the entries that all of
        // its predecessors agree on, so that a field loaded before a branch, e.g. the shape check
        // of an ivar read, is still known after the branches join. A predecessor that hasn't been
        // visited yet, i.e. a loop back edge, may have written anything, so it empties the state.
        // An entry is only kept if it's on every path to the block, so its value dominates it.
        let mut out_states: Vec<Option<LoadStoreState>> = vec![None; self.num_blocks()];
        for &block in cfi.reverse_post_order() {
            let (mut compile_time_heap, mut ep_cache) = self.load_store_state_at_entry(&cfi, &out_states, block);
            let old_insns = std::mem::take(&mut self.blocks[block].insns);
            let mut new_insns = Vec::with_capacity(old_insns.len());
            for insn_id in old_insns {
                let replacement_insn: InsnId = match self.resolve(insn_id).insn(self) {
                    &Insn::GetEP { level } => {
                        if let Some(&cached_insn) = ep_cache.get(&level) {
                            self.make_equal_to(insn_id, cached_insn);
                            continue
                        }
                        ep_cache.insert(level, insn_id);
                        insn_id
                    }
                    Insn::PushInlineFrame { .. } | Insn::PopInlineFrame { .. } => {
                        // They change the current frame. PushInlineFrame also writes memory.
                        ep_cache.clear();
                        if self.resolve(insn_id).insn(self).effects_of().includes(Effect::write(abstract_heaps::Memory)) {
                            compile_time_heap.clear();
                        }
                        insn_id
                    }
                    &Insn::StoreField { recv, offset, val, .. } => {
                        let key = (self.chase_insn(recv), offset);
                        let heap_entry = compile_time_heap.get(&key).copied();
                        // TODO(Jacob): Switch from actual to partial equality
                        if Some(val) == heap_entry {
                            // If the value is already stored, short circuit and don't add an instruction to the block
                            continue
                        }
                        // TODO(Jacob): Add TBAA to avoid removing so many entries
                        compile_time_heap.retain(|(_, off), _| *off != offset);
                        compile_time_heap.insert(key, val);
                        insn_id
                    },
                    &Insn::LoadField { recv, offset, return_type, .. } => {
                        let key = (self.chase_insn(recv), offset);
                        match compile_time_heap.entry(key) {
                            std::collections::hash_map::Entry::Occupied(entry) => {
                                let cached_insn = *entry.get();

                                // TODO (nirvdrum 2026-06-04): Remove the return type guard and supporting code when the type checker becomes more accurate.
                                // If there's an an embedded<=>heap shape storage transition, it's possible for this `LoadField` to have a different return
                                // type than the cached entry (`CPtr` vs `BasicObject`). While the loaded value would be the same in either case, the
                                // difference in associated type causes type checking to fail. Consequently, we conservatively retain the duplicate `LoadField`.
                                // The `optimize_load_store_does_not_alias_loads_with_incompatible_return_types` test checks the problematic case.
                                // Likewise, a stored value may have a type that the load doesn't promise,
                                // e.g. a CInt64 stored into a field that is loaded as CUInt64.
                                let can_forward_cached_insn = match self.resolve(cached_insn).insn(self) {
                                    Insn::LoadField { return_type : cached_return_type,.. } => cached_return_type.is_subtype(return_type),
                                    _ => self.type_of(cached_insn).is_subtype(return_type),
                                };

                                if can_forward_cached_insn {
                                    // If the value is stored already, we should short circuit.
                                    // However, we need to replace insn_id with its representative in the SSA union.
                                    self.make_equal_to(insn_id, cached_insn);
                                    continue
                                }
                            }
                            std::collections::hash_map::Entry::Vacant(_) => {
                                // If the value has not been accessed, cache a copy to optimize future loads or stores.
                                compile_time_heap.insert(key, insn_id);
                            }
                        }
                        insn_id
                    }
                    &Insn::WriteBarrier { .. } | &Insn::StringCoderange { .. } => {
                        // Both operations may update object flags. We must invalidate cached flag
                        // bits loads until the effect system can model individual fields.
                        let offset = RUBY_OFFSET_RBASIC_FLAGS;
                        compile_time_heap.retain(|(_, off), _| *off != offset);
                        insn_id
                    },
                    // Branches only pass values to their targets.
                    insn if insn.is_terminator() => insn_id,
                    // Reading an ivar may fill the instruction's inline cache, but it doesn't write
                    // any field or local. On a Module, it may raise and spill the frame for it.
                    &Insn::GetIvar { self_val, .. } if !self.type_of(self_val).could_be(types::Module) => insn_id,
                    insn => {
                        // If an instruction affects memory and we haven't modeled it, the compile_time_heap is invalidated
                        let effects = insn.effects_of();
                        if effects.includes(Effect::write(abstract_heaps::Memory)) {
                            compile_time_heap.clear();
                            ep_cache.clear();
                        } else if effects.write_bits().overlaps(abstract_heaps::Frame) {
                            ep_cache.clear();
                        }
                        insn_id
                    }
                };
                new_insns.push(replacement_insn);
            }
            self.blocks[block].insns = new_insns;
            out_states[block.0 as usize] = Some((compile_time_heap, ep_cache));
        }
    }

    /// Return the entries of the `optimize_load_store` state that all predecessors of `block`
    /// agree on, or an empty state if any of them hasn't been visited.
    fn load_store_state_at_entry(
        &self,
        cfi: &ControlFlowInfo,
        out_states: &[Option<LoadStoreState>],
        block: BlockId,
    ) -> LoadStoreState {
        let preds = cfi.predecessors(block);
        let Some((&first, rest)) = preds.split_first() else { return Default::default() };
        let Some((first_heap, first_eps)) = &out_states[first.0 as usize] else { return Default::default() };
        let mut others = Vec::with_capacity(rest.len());
        for &pred in rest {
            let Some(state) = &out_states[pred.0 as usize] else { return Default::default() };
            others.push(state);
        }
        let heap = first_heap.iter()
            .filter(|&(key, &val)| others.iter().all(|(heap, _)| heap.get(key).is_some_and(|&other| self.find_id(other) == self.find_id(val))))
            .map(|(&key, &val)| (key, val))
            .collect();
        let eps = first_eps.iter()
            .filter(|&(level, &val)| others.iter().all(|(_, eps)| eps.get(level).is_some_and(|&other| self.find_id(other) == self.find_id(val))))
            .map(|(&level, &val)| (level, val))
            .collect();
        (heap, eps)
    }

    /// Fold a binary operator on fixnums.
    fn fold_fixnum_bop(&mut self, insn_id: InsnId, left: InsnId, right: InsnId, f: impl FnOnce(Option<i64>, Option<i64>) -> Option<i64>) -> InsnId {
        f(self.type_of(left).fixnum_value(), self.type_of(right).fixnum_value())
            .filter(|&n| n >= (RUBY_FIXNUM_MIN as i64) && n <= RUBY_FIXNUM_MAX as i64)
            .map(|n| self.new_insn(Insn::Const { val: Const::Value(VALUE::fixnum_from_isize(n as isize)) }))
            .unwrap_or(insn_id)
    }

    /// Fold a binary predicate on fixnums.
    fn fold_fixnum_pred(&mut self, insn_id: InsnId, left: InsnId, right: InsnId, f: impl FnOnce(Option<i64>, Option<i64>) -> Option<bool>) -> InsnId {
        f(self.type_of(left).fixnum_value(), self.type_of(right).fixnum_value())
            .map(|b| if b { Qtrue } else { Qfalse })
            .map(|b| self.new_insn(Insn::Const { val: Const::Value(b) }))
            .unwrap_or(insn_id)
    }

    /// Canonicalize: rewrite each operand through union-find and a map of the most recent `Guard*`
    /// for that value in the dominator tree. Forwards guarded values into branch-edge args (so
    /// `infer_types` narrows merge-block parameters and `fold_constants` drops redundant CFG-join
    /// guards) and ordinary in-block uses.
    ///
    /// `Guard*` substitutions are unconditional for dominated uses: a guard's side-exit semantics
    /// guarantee the substituted value type holds for every dominated use.
    ///
    /// `RefineType` is intentionally skipped: as constructed in HIR build right now, its narrowing
    /// is only valid on one branch arm, which would require dropping refine-derived rewrites at
    /// each `IfTrue`/`IfFalse`. Cross-arm refine forwarding is left for a follow-up
    /// dominator-scoped pass.
    ///
    /// Inspired by Cranelift's aegraph canonicalize step
    /// (<https://cfallin.org/blog/2026/04/09/aegraph/>).
    fn canonicalize(&mut self) {
        // Each guard refines its operand for the rest of its block and for the blocks it
        // dominates. Instead of copying a map of refinements for every block, record the guards
        // of each operand with the dominator tree interval of the guard's block and pick the
        // innermost one that dominates the use. Blocks are visited in RPO, so a dominating
        // block's guards are all recorded before its dominated blocks are visited, while a
        // block's own guards are recorded as it's visited.
        let dominators = Dominators::new(self);
        let intervals = dominators.tree_intervals();
        // operand -> [(dominator tree interval of the guard's block, guard)], in the order recorded
        let mut guards: HashMap<InsnId, Vec<((u32, u32), InsnId)>> = HashMap::default();
        // block -> the smallest preorder index of a guard block whose guards apply in the block
        let mut min_guard_pre = vec![0; self.blocks.len()];
        for &block in dominators.cfi.reverse_post_order() {
            let block_interval = intervals[block.0 as usize];
            let block_pre = block_interval.0;
            // A pinned block may get an incoming edge later that its current dominators don't dominate,
            // so don't rewrite its operands, or those of the blocks it dominates, to guards above it.
            let idom = dominators.idom(block);
            let min_pre = if self.blocks[block].pinned {
                block_pre
            } else if idom == block {
                0
            } else {
                min_guard_pre[idom.0 as usize]
            };
            min_guard_pre[block.0 as usize] = min_pre;
            for i in 0..self.blocks[block].insns.len() {
                let insn_id = self.blocks[block].insns[i];
                let canonical_id = self.union_find.borrow().find_const(insn_id);

                let union_find = &self.union_find;
                self.insns[canonical_id].for_each_operand_mut(|operand| {
                    let canon = union_find.borrow().find_const(*operand);
                    let mut rewritten = canon;
                    if let Some(candidates) = guards.get(&canon) {
                        // The guard blocks that dominate `block` form a chain in the dominator
                        // tree, and the innermost one has the largest preorder index. Among the
                        // guards of `block` itself, the last one wins.
                        let mut best_pre = None;
                        for &((pre, last), guard) in candidates {
                            if min_pre <= pre && pre <= block_pre && block_pre <= last && best_pre.is_none_or(|best| best <= pre) {
                                best_pre = Some(pre);
                                rewritten = guard;
                            }
                        }
                    }
                    *operand = rewritten;
                });

                // For the binary guards only `left` is registered because their infer_type is
                // type_of(left).
                match &self.insns[canonical_id] {
                    Insn::GuardType      { val:  src, .. }
                    | Insn::GuardBitEquals { val:  src, .. }
                    | Insn::GuardAnyBitSet { val:  src, .. }
                    | Insn::GuardNoBitsSet { val:  src, .. }
                    | Insn::GuardNotNull   { val:  src, .. }
                    | Insn::GuardGreaterEq { left: src, .. }
                    | Insn::GuardLess      { left: src, .. } => {
                        guards.entry(*src).or_default().push((block_interval, canonical_id));
                    }
                    _ => {}
                }
            }
        }

        crate::stats::trace_compile_phase("infer_types", || self.infer_types());
    }

    fn is_bit_equal(&self, left: InsnId, right: InsnId) -> bool {
        if left == right {
            return true;
        }
        let left_obj = self.type_of(left).ruby_object();
        let right_obj = self.type_of(right).ruby_object();
        if left_obj.is_some() && right_obj.is_some() && left_obj == right_obj {
            return true;
        }
        false
    }

    /// Return true if we can know statically that `left != right`. Return `false` otherwise (if we
    /// either know they are equal or we don't know).
    fn is_bit_not_equal(&self, left: InsnId, right: InsnId) -> bool {
        let left_type = self.type_of(left);
        let right_type = self.type_of(right);
        // Don't consider primitive integer width fiddliness for now; only consider Ruby objects.
        if !left_type.is_subtype(types::RubyValue) || !right_type.is_subtype(types::RubyValue) {
            return false;
        }
        !left_type.could_be(right_type)
    }

    /// Use type information left by `infer_types` to fold away operations that can be evaluated at compile-time.
    ///
    /// It can fold fixnum math, truthiness tests, and branches with constant conditionals.
    fn fold_constants(&mut self) {
        struct StaticSymbolLookup {
            key: VALUE,
            value: Option<VALUE>,
            all_static_symbols: bool,
        }

        unsafe extern "C" fn find_static_symbol_key(key: st_data_t, value: st_data_t, lookup: st_data_t) -> c_int {
            let lookup = unsafe { &mut *(lookup as *mut StaticSymbolLookup) };
            let key = VALUE(key as usize);
            if !key.static_sym_p() {
                lookup.all_static_symbols = false;
                return ST_STOP as c_int;
            }
            if key == lookup.key {
                lookup.value = Some(VALUE(value as usize));
            }
            ST_CONTINUE as c_int
        }

        fn static_symbol_hash_lookup(hash: VALUE, key: VALUE) -> Option<VALUE> {
            if !key.static_sym_p() {
                return None;
            }

            // Compare static Symbols by identity instead of using CRuby's generic
            // lookup, which can call Ruby `hash` and `eql?` methods for other keys.
            // TODO: Rewrite Hash#[] in Ruby using hashing and lookup primitives that ZJIT can specialize,
            // including precomputing a known key's hash when the lookup cannot be folded.
            let mut lookup = StaticSymbolLookup { key, value: None, all_static_symbols: true };
            unsafe {
                rb_hash_stlike_foreach(
                    hash,
                    Some(find_static_symbol_key),
                    (&mut lookup as *mut StaticSymbolLookup) as st_data_t,
                );
            }
            if lookup.all_static_symbols { lookup.value } else { None }
        }

        fn is_power_of_two(d: i64) -> bool {
            d > 0 && (d & (d - 1)) == 0
        }
        // TODO(max): Determine if it's worth it for us to reflow types after each branch
        // simplification. This means that we can have nice cascading optimizations if what used to
        // be a union of two different basic block arguments now has a single value.
        //
        // This would require 1) fixpointing, 2) worklist, or 3) (slightly less powerful) calling a
        // function-level infer_types after each pruned branch.
        for block in self.reverse_post_order() {
            let old_insns = std::mem::take(&mut self.blocks[block].insns);
            let mut new_insns = Vec::with_capacity(old_insns.len());
            for insn_id in old_insns {
                let replacement_id = match self.resolve(insn_id).insn(self) {
                    &Insn::GuardType { val, guard_type, .. } if self.is_a(val, guard_type) => {
                        self.make_equal_to(insn_id, val);
                        // Don't bother re-inferring the type of val; we already know it.
                        continue;
                    }
                    &Insn::RefineType { val, new_type, .. } if self.is_a(val, new_type) => {
                        self.make_equal_to(insn_id, val);
                        // Don't bother re-inferring the type of val; we already know it.
                        continue;
                    }
                    &Insn::LoadField { recv, offset, return_type, .. } if return_type.is_subtype(types::CShape) &&
                            u32::try_from(offset).is_ok() => {
                        let offset = (offset as u32).to_usize();
                        let recv_type = self.type_of(recv);
                        match recv_type.ruby_object() {
                            Some(recv_obj) if recv_obj.is_frozen() => {
                                let recv_ptr: *const u32 = recv_obj.as_ptr();
                                let shape = ShapeId(unsafe { recv_ptr.byte_add(offset).read() });
                                if unsafe { rb_jit_frozen_obj_ivar_layout_stable_p(recv_obj) } {
                                    self.new_insn(Insn::Const { val: Const::CShape(shape) })
                                } else {
                                    insn_id
                                }
                            }
                            _ => insn_id,
                        }
                    }
                    &Insn::WriteBarrier { val, .. } if self.is_a(val, types::Immediate) => {
                        // The write barrier does nothing for immediates.
                        continue;
                    }
                    &Insn::ArrayLength { array } => {
                        match self.type_of(array).ruby_object() {
                            Some(array_obj) if array_obj.is_frozen() => {
                                let length = unsafe { rb_jit_array_len(array_obj) };
                                self.new_insn(Insn::Const { val: Const::CInt64(length) })
                            }
                            _ => insn_id,
                        }
                    }
                    &Insn::UnboxFixnum { val } => {
                        let recv_type = self.type_of(val);
                        match recv_type.fixnum_value() {
                            Some(val) => self.new_insn(Insn::Const { val: Const::CInt64(val) }),
                            _ => insn_id,
                        }
                    },
                    &Insn::GuardGreaterEq { left, right, state, ref reason } => {
                        let left_num = self.type_of(left).cint64_value();
                        let right_num = self.type_of(right).cint64_value();
                        match (left_num, right_num) {
                            (Some(l), Some(r)) if l >= r => {
                                self.make_equal_to(insn_id, left);
                                continue
                            },
                            (Some(_), Some(_)) => self.new_insn(Insn::SideExit { state, reason: reason.clone(), recompile: None }),
                            _ => insn_id,
                        }
                    },
                    &Insn::GuardLess { left, right, state, ref reason } => {
                        let left_num = self.type_of(left).cint64_value();
                        let right_num = self.type_of(right).cint64_value();
                        match (left_num, right_num) {
                            (Some(l), Some(r)) if l < r => {
                                self.make_equal_to(insn_id, left);
                                continue
                            },
                            (Some(_), Some(_)) => self.new_insn(Insn::SideExit { state, reason: reason.clone(), recompile: None }),
                            _ => insn_id,
                        }
                    },
                    &Insn::GuardBitEquals { val, expected, .. } => {
                        let recv_type = self.type_of(val);
                        if recv_type.has_value(expected) {
                            self.make_equal_to(insn_id, val);
                            continue;
                        } else {
                            insn_id
                        }
                    }
                    &Insn::IsA { val, class } => 'is_a: {
                        let class_type = self.type_of(class);
                        if !class_type.is_subtype(types::Class) {
                            break 'is_a insn_id;
                        }
                        let Some(class_value) = class_type.ruby_object() else {
                            break 'is_a insn_id;
                        };
                        let val_type = self.type_of(val);
                        let the_class = Type::from_class_inexact(class_value);
                        if val_type.is_subtype(the_class) {
                            self.new_insn(Insn::Const { val: Const::Value(Qtrue) })
                        } else if !val_type.could_be(the_class) {
                            self.new_insn(Insn::Const { val: Const::Value(Qfalse) })
                        } else {
                            insn_id
                        }
                    }
                    &Insn::IsInstanceOf { val, class } => 'is_instance_of: {
                        let Some(class_value) = self.type_of(class).ruby_object() else {
                            break 'is_instance_of insn_id;
                        };
                        // rb_obj_class() skips singleton classes, so it never returns one.
                        if class_value.is_singleton_class() {
                            break 'is_instance_of self.new_insn(Insn::Const { val: Const::Value(Qfalse) });
                        }
                        let val_type = self.type_of(val);
                        let result = if let Some(val_class) = val_type.runtime_exact_ruby_class() {
                            // The exact class may be a singleton class, e.g. that of a constant object.
                            (unsafe { rb_class_real(val_class) }) == class_value
                        } else if !val_type.could_be(Type::from_class_inexact(class_value)) {
                            false
                        } else {
                            break 'is_instance_of insn_id;
                        };
                        self.new_insn(Insn::Const { val: Const::Value(if result { Qtrue } else { Qfalse }) })
                    }
                    &Insn::StringEqual { left, right } => {
                        // If both operands resolve to the same SSA value,
                        // String#== is guaranteed to be true.
                        if left == right {
                            self.new_insn(Insn::Const { val: Const::Value(Qtrue) })
                        } else {
                            let left_type = self.type_of(left);
                            let right_type = self.type_of(right);
                            match (left_type.ruby_object(), right_type.ruby_object()) {
                                (Some(left_obj), Some(right_obj))
                                    if left_obj.is_frozen() && right_obj.is_frozen() =>
                                {
                                    // For known frozen Strings, evaluate String#== at compile time.
                                    let val = unsafe { rb_yarv_str_eql_internal(left_obj, right_obj) };
                                    self.new_insn(Insn::Const { val: Const::Value(val) })
                                }
                                _ => insn_id,
                            }
                        }
                    }
                    &Insn::IsBitEqual { left, right } if self.is_bit_equal(left, right) => {
                        self.new_insn(Insn::Const { val: Const::CBool(true) })
                    }
                    &Insn::IsBitEqual { left, right } if self.is_bit_not_equal(left, right) => {
                        self.new_insn(Insn::Const { val: Const::CBool(false) })
                    }
                    &Insn::FixnumAdd { left, right, .. } => {
                        match (self.type_of(left).fixnum_value(), self.type_of(right).fixnum_value()) {
                            (Some(0), _) => { self.make_equal_to(insn_id, right); continue; }
                            (_, Some(0)) => { self.make_equal_to(insn_id, left); continue; }
                            _ => {}
                        }
                        self.fold_fixnum_bop(insn_id, left, right, |l, r| match (l, r) {
                            (Some(l), Some(r)) => l.checked_add(r),
                            _ => None,
                        })
                    }
                    &Insn::FixnumSub { left, right, .. } => {
                        match (self.type_of(left).fixnum_value(), self.type_of(right).fixnum_value()) {
                            (_, Some(0)) => { self.make_equal_to(insn_id, left); continue; }
                            _ => {}
                        }
                        self.fold_fixnum_bop(insn_id, left, right, |l, r| match (l, r) {
                            (Some(l), Some(r)) => l.checked_sub(r),
                            _ => None,
                        })
                    }
                    &Insn::FixnumMult { left, right, .. } => {
                        match (self.type_of(left).fixnum_value(), self.type_of(right).fixnum_value()) {
                            (Some(1), _) => { self.make_equal_to(insn_id, right); continue; }
                            (_, Some(1)) => { self.make_equal_to(insn_id, left); continue; }
                            _ => {}
                        }
                        self.fold_fixnum_bop(insn_id, left, right, |l, r| match (l, r) {
                            (Some(l), Some(r)) => l.checked_mul(r),
                            (Some(0), _) | (_, Some(0)) => Some(0),
                            _ => None,
                        })
                    }
                    &Insn::FixnumDiv { left, right, .. } => {
                        match (self.type_of(left).fixnum_value(), self.type_of(right).fixnum_value()) {
                            (_, Some(1)) => { self.make_equal_to(insn_id, left); continue; }
                            // Strength-reduce division by a power of two to an arithmetic right
                            // shift. Both Ruby's Integer#/ and a sign-extending shift round the
                            // quotient towards negative infinity, so this holds for all fixnums.
                            (None, Some(d)) if is_power_of_two(d) => {
                                let shift = self.new_insn(Insn::Const { val: Const::Value(VALUE::fixnum_from_isize(d.trailing_zeros() as isize)) });
                                self.insn_types[shift] = self.infer_type(shift);
                                new_insns.push(shift);
                                let replacement = self.new_insn(Insn::FixnumRShift { left, right: shift });
                                self.make_equal_to(insn_id, replacement);
                                self.insn_types[replacement] = self.infer_type(replacement);
                                new_insns.push(replacement);
                                continue;
                            }
                            _ => {}
                        }
                        self.fold_fixnum_bop(insn_id, left, right, |l, r| match (l, r) {
                            (Some(l), Some(r)) if l == (RUBY_FIXNUM_MIN as i64) && r == -1 => None, // Avoid Fixnum overflow
                            (Some(_l), Some(r)) if r == 0 => None, // Avoid Divide by zero.
                            (Some(l), Some(r)) => {
                                let l_obj = VALUE::fixnum_from_isize(l as isize);
                                let r_obj = VALUE::fixnum_from_isize(r as isize);
                                Some(unsafe { rb_jit_fix_div_fix(l_obj, r_obj) }.as_fixnum())
                            },
                            _ => None,
                        })
                    }
                    &Insn::FixnumMod { left, right, .. } => {
                        match (self.type_of(left).fixnum_value(), self.type_of(right).fixnum_value()) {
                            // Strength-reduce modulo by a power of two to a bitwise AND. The sign
                            // of Ruby's Integer#% follows the (positive) divisor, so the result is
                            // in [0, d), which matches two's complement AND for all fixnums.
                            (None, Some(d)) if is_power_of_two(d) => {
                                let mask = self.new_insn(Insn::Const { val: Const::Value(VALUE::fixnum_from_isize((d - 1) as isize)) });
                                self.insn_types[mask] = self.infer_type(mask);
                                new_insns.push(mask);
                                let replacement = self.new_insn(Insn::FixnumAnd { left, right: mask });
                                self.make_equal_to(insn_id, replacement);
                                self.insn_types[replacement] = self.infer_type(replacement);
                                new_insns.push(replacement);
                                continue;
                            }
                            _ => {}
                        }
                        self.fold_fixnum_bop(insn_id, left, right, |l, r| match (l, r) {
                            (Some(l), Some(r)) if r != 0 => {
                                let l_obj = VALUE::fixnum_from_isize(l as isize);
                                let r_obj = VALUE::fixnum_from_isize(r as isize);
                                Some(unsafe { rb_jit_fix_mod_fix(l_obj, r_obj) }.as_fixnum())
                            },
                            _ => None,
                        })
                    }
                    &Insn::FixnumXor { left, right, .. } => {
                        self.fold_fixnum_bop(insn_id, left, right, |l, r| match (l, r) {
                            (Some(l), Some(r)) => Some(l ^ r),
                            _ => None,
                        })
                    }
                    &Insn::FixnumAnd { left, right, .. } => {
                        self.fold_fixnum_bop(insn_id, left, right, |l, r| match (l, r) {
                            (Some(l), Some(r)) => Some(l & r),
                            _ => None,
                        })
                    }
                    &Insn::FixnumOr { left, right, .. } => {
                        self.fold_fixnum_bop(insn_id, left, right, |l, r| match (l, r) {
                            (Some(l), Some(r)) => Some(l | r),
                            _ => None,
                        })
                    }
                    &Insn::FixnumEq { left, right, .. } => {
                        self.fold_fixnum_pred(insn_id, left, right, |l, r| match (l, r) {
                            (Some(l), Some(r)) => Some(l == r),
                            _ => None,
                        })
                    }
                    &Insn::FixnumLt { left, right, .. } => {
                        self.fold_fixnum_pred(insn_id, left, right, |l, r| match (l, r) {
                            (Some(l), Some(r)) => Some(l < r),
                            _ => None,
                        })
                    }
                    &Insn::FixnumLe { left, right, .. } => {
                        self.fold_fixnum_pred(insn_id, left, right, |l, r| match (l, r) {
                            (Some(l), Some(r)) => Some(l <= r),
                            _ => None,
                        })
                    }
                    &Insn::FixnumGt { left, right, .. } => {
                        self.fold_fixnum_pred(insn_id, left, right, |l, r| match (l, r) {
                            (Some(l), Some(r)) => Some(l > r),
                            _ => None,
                        })
                    }
                    &Insn::FixnumGe { left, right, .. } => {
                        self.fold_fixnum_pred(insn_id, left, right, |l, r| match (l, r) {
                            (Some(l), Some(r)) => Some(l >= r),
                            _ => None,
                        })
                    }
                    &Insn::ArrayAref { array, index }
                        if self.type_of(array).ruby_object_known()
                            && self.type_of(index).is_subtype(types::CInt64) => {
                        let array_obj = self.type_of(array).ruby_object().unwrap();
                        match (array_obj.is_frozen(), self.type_of(index).cint64_value()) {
                            (true, Some(index)) => {
                                let val = unsafe { rb_yarv_ary_entry_internal(array_obj, index) };
                                self.new_insn(Insn::Const { val: Const::Value(val) })
                            }
                            _ => insn_id,
                        }
                    }
                    &Insn::ArrayArefChecked { array, index, .. }
                        if self.type_of(array).ruby_object_known()
                            && self.type_of(index).is_subtype(types::CInt64) => {
                        let array_obj = self.type_of(array).ruby_object().unwrap();
                        let mut val = Qnil;
                        match (array_obj.is_frozen(), self.type_of(index).cint64_value()) {
                            (true, Some(index)) => {
                                // Leaves val as nil when the index is out of bounds.
                                unsafe { rb_zjit_array_aref_with_adjusted_index(array_obj, index, &mut val); };
                                self.new_insn(Insn::Const { val: Const::Value(val) })
                            }
                            _ => insn_id,
                        }
                    }
                    &Insn::HashAref { hash, key, .. } => {
                        match (self.type_of(hash).ruby_object(), self.type_of(key).ruby_object()) {
                            (Some(hash_obj), Some(key_obj)) if hash_obj.is_frozen() => {
                                // By limiting to hit lookups in a frozen all-symbols Hash, we fold
                                // while avoiding runtime probing which may involve method calls.
                                match static_symbol_hash_lookup(hash_obj, key_obj) {
                                    Some(val) => self.new_insn(Insn::Const { val: Const::Value(val) }),
                                    None => insn_id,
                                }
                            }
                            _ => insn_id,
                        }
                    }
                    &Insn::AdjustBounds { index, length } => {
                        // If index is known nonnegative, then we don't need to adjust bounds.
                        if self.type_of(index).known_nonnegative() {
                            self.make_equal_to(insn_id, index);
                            // Don't bother re-inferring the type of index; we already know it.
                            continue;
                        } else {
                            // index is negative or unknown.
                            let index_value = self.type_of(index).cint64_value();
                            let length_value = self.type_of(length).cint64_value();
                            match (index_value, length_value) {
                                (Some(index_value), Some(length_value)) => {
                                    // Neither overflow or underflow is possible. index_value must
                                    // be negative to reach here, and length_value must be zero or
                                    // positive. The result of adding them will always be in the
                                    // range [index_value, length_value), so the result stays within
                                    // bounds.
                                    self.new_insn(Insn::Const { val: Const::CInt64(index_value + length_value) })
                                }
                                _ => insn_id
                            }
                        }
                    }
                    &Insn::Test { val } if self.type_of(val).is_known_falsy() => {
                        self.new_insn(Insn::Const { val: Const::CBool(false) })
                    }
                    &Insn::BoolNegate { val } if self.type_of(val).is_known_falsy() => {
                        self.new_insn(Insn::Const { val: Const::Value(Qtrue) })
                    }
                    &Insn::BoolNegate { val } if self.type_of(val).is_known_truthy() => {
                        self.new_insn(Insn::Const { val: Const::Value(Qfalse) })
                    }
                    &Insn::Test { val } if self.type_of(val).is_known_truthy() => {
                        self.new_insn(Insn::Const { val: Const::CBool(true) })
                    }
                    &Insn::Test { val: test_val } => {
                        if let &Insn::BoxBool { val: bool_val } = self.resolve(test_val).insn(self) {
                            self.make_equal_to(insn_id, bool_val);
                            continue;
                        } else {
                            insn_id
                        }
                    }
                    &Insn::BoxBool { val: bool_val } if self.is_a(bool_val, Type::from_cbool(true)) => {
                        self.new_insn(Insn::Const { val: Const::Value(Qtrue) })
                    }
                    &Insn::BoxBool { val: bool_val } if self.is_a(bool_val, Type::from_cbool(false)) => {
                        self.new_insn(Insn::Const { val: Const::Value(Qfalse) })
                    }
                    &Insn::BoxBool { val: bool_val } => {
                        if let &Insn::Test { val: test_val } = self.resolve(bool_val).insn(self) {
                            // If the thing being Test'd is already a BoolExact
                            // (TrueClass|FalseClass), then we don't need to Test+BoxBool and can
                            // just return the test_val.
                            if self.is_a(test_val, types::BoolExact) {
                                self.make_equal_to(insn_id, test_val);
                                continue;
                            }
                            insn_id
                        } else {
                            insn_id
                        }
                    }
                    // Only C method calls that catch a `return` return Qundef. See cfunc_call_return_type.
                    &Insn::IsBitEqual { left, right } if self.is_a(right, types::Undef) && !self.type_of(left).could_be(types::Undef) => {
                        self.new_insn(Insn::Const { val: Const::CBool(false) })
                    }
                    &Insn::CondBranch { val, ref if_true, .. } if self.is_a(val, Type::from_cbool(true)) => {
                        self.new_insn(Insn::Jump(if_true.clone()))
                    }
                    &Insn::CondBranch { val, ref if_false, .. } if self.is_a(val, Type::from_cbool(false)) => {
                        self.new_insn(Insn::Jump(if_false.clone()))
                    }
                    // Match infer_types implementation of CondBranchHasType.
                    Insn::CondBranchHasType(insn) if self.type_of(insn.val).is_subtype(types::Empty) => {
                        self.new_insn(Insn::Unreachable)
                    }
                    Insn::CondBranchHasType(insn) if self.is_a(insn.val, insn.expected) => {
                        self.new_insn(Insn::Jump(insn.if_true.clone()))
                    }
                    Insn::CondBranchHasType(insn) if !self.type_of(insn.val).could_be(insn.expected) => {
                        self.new_insn(Insn::Jump(insn.if_false.clone()))
                    }
                    Insn::CondBranchTest { val, .. } if self.type_of(*val).is_subtype(types::Empty) => {
                        self.new_insn(Insn::Unreachable)
                    }
                    &Insn::CondBranchTest { val, ref if_true, .. } if self.type_of(val).is_known_truthy() => {
                        self.new_insn(Insn::Jump(if_true.clone()))
                    }
                    &Insn::CondBranchTest { val, ref if_false, .. } if self.type_of(val).is_known_falsy() => {
                        self.new_insn(Insn::Jump(if_false.clone()))
                    }
                    &Insn::CondBranchTest { val, ref if_true, ref if_false } => {
                        // Testing a boxed CBool is the same as branching on the CBool itself.
                        let (if_true, if_false) = (if_true.clone(), if_false.clone());
                        if let &Insn::BoxBool { val: bool_val } = self.resolve(val).insn(self) {
                            self.new_insn(Insn::CondBranch { val: bool_val, if_true, if_false })
                        } else {
                            insn_id
                        }
                    }
                    Insn::CondBranchFixnumCmp(insn)
                        if self.type_of(insn.left).is_subtype(types::Empty) || self.type_of(insn.right).is_subtype(types::Empty) => {
                        self.new_insn(Insn::Unreachable)
                    }
                    Insn::CondBranchFixnumCmp(insn) => {
                        match (self.type_of(insn.left).fixnum_value(), self.type_of(insn.right).fixnum_value()) {
                            (Some(l), Some(r)) => {
                                let edge = if insn.op.eval(l, r) { &insn.if_true } else { &insn.if_false };
                                self.new_insn(Insn::Jump(edge.clone()))
                            }
                            _ => insn_id,
                        }
                    }
                    _ => insn_id,
                };
                // If we're adding a new instruction, mark the two equivalent in the union-find and
                // do an incremental flow typing of the new instruction.
                if insn_id != replacement_id && self.insns[replacement_id].has_output() {
                    self.make_equal_to(insn_id, replacement_id);
                    self.insn_types[replacement_id] = self.infer_type(replacement_id);
                }
                new_insns.push(replacement_id);
                // If we've just folded an IfTrue into a Jump, for example, don't bother copying
                // over unreachable instructions afterward.
                if self.insns[replacement_id].is_terminator() {
                    break;
                }
            }
            self.blocks[block].insns = new_insns;
        }
    }

    /// Fold a conditional branch whose condition was already decided by a dominating branch. A
    /// block whose only predecessor ends in a two-way branch knows that branch's outcome, and so
    /// does every block it dominates; a branch there on the same condition always goes one way and
    /// becomes a `Jump`. Conditions are matched by value, so `x < 1` tested by each of several
    /// inlined frames (each with its own `Const 1`) is recognized as the same test.
    ///
    /// Inlining a chain of methods that each branch on the same argument, e.g.
    /// `def f(x) = x < 1 ? g(x) : h(x)`, otherwise grows the caller exponentially in the inlining
    /// depth: both arms of every inlined callee are kept even though only one of them is reachable.
    /// This is V8 Turbofan's `BranchElimination` and HotSpot C2's dominated `If` folding.
    fn eliminate_dominated_branches(&mut self) {
        #[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
        enum Operand { Insn(InsnId), Fixnum(i64) }
        #[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
        enum Cond { Truthy(InsnId), CBool(InsnId), FixnumCmp(FixnumCmpOp, Operand, Operand) }

        let operand = |fun: &Function, insn_id: InsnId| match fun.type_of(insn_id).fixnum_value() {
            Some(n) => Operand::Fixnum(n),
            None => Operand::Insn(fun.find_id(insn_id)),
        };
        // The condition a block's terminator branches on and its (true, false) targets.
        let branch_cond = |fun: &Function, block: BlockId| -> Option<(Cond, BlockId, BlockId)> {
            let &terminator = fun.blocks[block].insns.last()?;
            let (cond, if_true, if_false) = match &fun.insns[terminator] {
                &Insn::CondBranchTest { val, ref if_true, ref if_false } => {
                    let cond = match *fun.find_ref(val) {
                        Insn::FixnumLt { left, right } => Cond::FixnumCmp(FixnumCmpOp::Lt, operand(fun, left), operand(fun, right)),
                        Insn::FixnumLe { left, right } => Cond::FixnumCmp(FixnumCmpOp::Le, operand(fun, left), operand(fun, right)),
                        Insn::FixnumGt { left, right } => Cond::FixnumCmp(FixnumCmpOp::Gt, operand(fun, left), operand(fun, right)),
                        Insn::FixnumGe { left, right } => Cond::FixnumCmp(FixnumCmpOp::Ge, operand(fun, left), operand(fun, right)),
                        Insn::FixnumEq { left, right } => Cond::FixnumCmp(FixnumCmpOp::Eq, operand(fun, left), operand(fun, right)),
                        _ => Cond::Truthy(fun.find_id(val)),
                    };
                    (cond, if_true.target, if_false.target)
                }
                &Insn::CondBranch { val, ref if_true, ref if_false } => (Cond::CBool(fun.find_id(val)), if_true.target, if_false.target),
                Insn::CondBranchFixnumCmp(insn) =>
                    (Cond::FixnumCmp(insn.op, operand(fun, insn.left), operand(fun, insn.right)), insn.if_true.target, insn.if_false.target),
                _ => return None,
            };
            if if_true == if_false { None } else { Some((cond, if_true, if_false)) }
        };

        // Only a condition tested by more than one branch can be decided by another branch. Most
        // functions have none, so find them first to skip computing dominators.
        let mut seen = HashSet::default();
        let mut repeated = HashSet::default();
        for block in 0..self.blocks.len() {
            if self.blocks[block].insns.is_empty() { continue; }
            if let Some((cond, _, _)) = branch_cond(self, BlockId(block as u32)) {
                if !seen.insert(cond) {
                    repeated.insert(cond);
                }
            }
        }
        if repeated.is_empty() {
            return;
        }

        let dominators = Dominators::new(self);
        // Conditions known to hold (true) or not (false) on entry to each block.
        let mut known: Vec<Vec<(Cond, bool)>> = vec![vec![]; self.blocks.len()];
        for &block in dominators.cfi.reverse_post_order() {
            let idom = dominators.idom(block);
            let mut facts = if idom == block { vec![] } else { known[idom].clone() };
            if let &[pred] = dominators.cfi.predecessors(block) {
                if let Some((cond, if_true, if_false)) = branch_cond(self, pred) {
                    if repeated.contains(&cond) && (block == if_true || block == if_false) {
                        facts.push((cond, block == if_true));
                    }
                }
            }
            if let Some((cond, _, _)) = branch_cond(self, block) {
                if let Some(&(_, taken)) = facts.iter().find(|(known_cond, _)| *known_cond == cond) {
                    let terminator = *self.blocks[block].insns.last().unwrap();
                    let edge = match &self.insns[terminator] {
                        Insn::CondBranchTest { if_true, if_false, .. } | Insn::CondBranch { if_true, if_false, .. } =>
                            if taken { if_true.clone() } else { if_false.clone() },
                        Insn::CondBranchFixnumCmp(insn) => if taken { insn.if_true.clone() } else { insn.if_false.clone() },
                        _ => unreachable!(),
                    };
                    // Terminators are never unioned, so it can be replaced in place.
                    self.insns[terminator] = Insn::Jump(edge);
                }
            }
            known[block] = facts;
        }
    }

    /// Fuse a fixnum compare into the `CondBranchTest` that consumes it, so codegen can branch on
    /// the compare's condition flags directly (`cmp left, right; jcc`) instead of materializing
    /// Qtrue/Qfalse and then testing it again. The compare must be defined in the same block as
    /// the branch and have no other use. Uses are counted across every instruction, including
    /// `Snapshot` operands: a compare that a side exit needs (e.g. a `while` condition still on
    /// the stack at the `CheckInterrupts` before the branch) stays materialized.
    ///
    /// Runs after `eliminate_dead_code`, so that the dead `Snapshot` of the branch instruction
    /// itself (which has the compare on its stack) is already gone and does not count as a use.
    /// The fused compare is dropped from its block here since nothing else uses it anymore.
    fn fuse_fixnum_compare_branches(&mut self) {
        let rpo = self.reverse_post_order();
        // Collect the candidate branches first, so functions without any (the common case) skip
        // counting uses.
        let mut candidates = vec![];
        for &block_id in &rpo {
            // Terminators are never unioned, so the block's last insn id is the branch itself.
            let Some(&branch_id) = self.blocks[block_id].insns.last() else { continue };
            let &Insn::CondBranchTest { val, .. } = &self.insns[branch_id] else { continue };
            let cmp_id = self.find_id(val);
            let cmp = match *self.find_ref(cmp_id) {
                Insn::FixnumLt { left, right } => (FixnumCmpOp::Lt, left, right),
                Insn::FixnumLe { left, right } => (FixnumCmpOp::Le, left, right),
                Insn::FixnumGt { left, right } => (FixnumCmpOp::Gt, left, right),
                Insn::FixnumGe { left, right } => (FixnumCmpOp::Ge, left, right),
                Insn::FixnumEq { left, right } => (FixnumCmpOp::Eq, left, right),
                _ => continue,
            };
            let (op, left, right) = cmp;
            candidates.push((block_id, branch_id, cmp_id, (op, self.find_id(left), self.find_id(right))));
        }
        if candidates.is_empty() {
            return;
        }
        let mut use_count = vec![0u32; self.insns.len()];
        for &block_id in &rpo {
            for &insn_id in &self.blocks[block_id].insns {
                self.find_ref(insn_id).for_each_operand(|operand| {
                    use_count[self.find_id(operand)] += 1;
                });
            }
        }
        for (block_id, branch_id, cmp_id, (op, left, right)) in candidates {
            if !self.blocks[block_id].insns.iter().any(|&insn_id| self.find_id(insn_id) == cmp_id) { continue; }
            if use_count[cmp_id] == 2 && self.retarget_check_interrupts_before_compare(block_id, cmp_id, left, right, &use_count) {
                use_count[cmp_id] -= 1;
            }
            if use_count[cmp_id] != 1 { continue; }
            let Insn::CondBranchTest { if_true, if_false, .. } = self.find(branch_id) else { unreachable!() };
            self.insns[branch_id] = Insn::CondBranchFixnumCmp(Box::new(CondBranchFixnumCmpData { op, left, right, if_true, if_false }));
            // The compare had exactly one use and no side effects, so it is dead now.
            let union_find = self.union_find.borrow();
            self.blocks[block_id].insns.retain(|&insn_id| union_find.find_const(insn_id) != cmp_id);
        }
    }

    /// A loop condition like `while i < n` ends its block with `cmp; CheckInterrupts; CondBranchTest
    /// cmp`, where the interrupt check's side exit has the compare result on the stack, which
    /// keeps the compare materialized. If everything between the compare's own `Snapshot` (taken
    /// with `left, right` on the stack) and the `CheckInterrupts` is free of side effects, make the
    /// interrupt check exit to that earlier `Snapshot` instead, so that the interpreter re-executes
    /// the (pure) compare and the branch, which checks interrupts again. This is the same idea as a
    /// HotSpot safepoint poll that deoptimizes to the start of the loop condition. Returns whether
    /// the `CheckInterrupts` no longer uses the compare.
    fn retarget_check_interrupts_before_compare(&mut self, block_id: BlockId, cmp_id: InsnId, left: InsnId, right: InsnId, use_count: &[u32]) -> bool {
        let insns = &self.blocks[block_id].insns;
        let Some(cmp_idx) = insns.iter().position(|&insn_id| self.find_id(insn_id) == cmp_id) else { return false };
        // The block must end with `CheckInterrupts; CondBranchTest`.
        let [.., ci_id, _branch_id] = insns[..] else { return false };
        let &Insn::CheckInterrupts { state: exit_id } = self.find_ref(ci_id) else { return false };
        let exit_id = self.find_id(exit_id);
        // The exit Snapshot must be used only by the CheckInterrupts and have the compare on top of
        // its stack, which is then its only use besides the branch.
        if use_count[exit_id] != 1 { return false; }
        let Insn::Snapshot { state: exit_state } = self.find_ref(exit_id) else { return false };
        let Some((&top, stack_below)) = exit_state.stack.split_last() else { return false };
        if self.find_id(top) != cmp_id { return false; }
        // Find the Snapshot right before the compare: the same frame with `left, right` pushed
        // instead of the compare result.
        // A GuardType only refines the type of the value it guards, so look through it.
        let unguarded = |mut id: InsnId| {
            id = self.find_id(id);
            while let &Insn::GuardType { val, .. } = self.find_ref(id) { id = self.find_id(val); }
            id
        };
        let same_ids = |a: &[InsnId], b: &[InsnId]| a.len() == b.len() && a.iter().zip(b).all(|(&a, &b)| unguarded(a) == unguarded(b));
        let mut before_id = None;
        for &insn_id in insns[..cmp_idx].iter().rev() {
            match self.find_ref(insn_id) {
                Insn::Snapshot { state } => {
                    let expected_stack: Vec<InsnId> = stack_below.iter().copied().chain([left, right]).collect();
                    if state.iseq == exit_state.iseq && state.caller == exit_state.caller && state.depth == exit_state.depth
                        && same_ids(&state.stack, &expected_stack) && same_ids(&state.locals, &exit_state.locals) {
                        before_id = Some(insn_id);
                    }
                    break;
                }
                insn if Self::is_pure_or_guard(insn) => {}
                _ => return false,
            }
        }
        let Some(before_id) = before_id else { return false };
        // Everything from the compare to the CheckInterrupts must be free of side effects.
        let ci_idx = insns.len() - 2;
        let pure = insns[cmp_idx + 1..ci_idx].iter().all(|&insn_id| {
            self.find_id(insn_id) == exit_id || Self::is_pure_or_guard(self.find_ref(insn_id))
        });
        if !pure { return false; }
        self.insns[ci_id] = Insn::CheckInterrupts { state: before_id };
        // The old exit Snapshot is dead now.
        self.blocks[block_id].insns.retain(|&insn_id| insn_id != exit_id);
        true
    }

    /// Whether re-executing `insn` in the interpreter is unobservable: it has no side effects, or
    /// it can only side-exit to its own state.
    fn is_pure_or_guard(insn: &Insn) -> bool {
        insn.is_elidable() || matches!(insn, Insn::PatchPoint { .. } | Insn::GuardType { .. } | Insn::GuardBitEquals { .. })
    }

    /// Remove instructions that do not have side effects and are not referenced by any other
    /// instruction.
    fn eliminate_dead_code(&mut self) {
        let rpo = self.reverse_post_order();
        let mut worklist = VecDeque::new();
        // Find all of the instructions that have side effects, are control instructions, or are
        // otherwise necessary to keep around
        for block_id in &rpo {
            for insn_id in &self.blocks[*block_id].insns {
                if !&self.insns[*insn_id].is_elidable() {
                    worklist.push_back(*insn_id);
                }
            }
        }
        let mut necessary = InsnSet::with_capacity(self.insns.len());
        // Now recursively traverse their data dependencies and mark those as necessary
        while let Some(insn_id) = worklist.pop_front() {
            if !necessary.insert(insn_id) { continue; }
            let insn_id = self.union_find.borrow().find_const(insn_id);
            self.insns[insn_id].for_each_operand(|operand| {
                worklist.push_back(self.union_find.borrow().find_const(operand));
            });
        }
        // Now remove all unnecessary instructions
        for block_id in &rpo {
            self.blocks[*block_id].insns.retain(|&insn_id| necessary.get(insn_id));
        }
    }

    fn absorb_dst_block(&mut self, num_in_edges: &[u32], block: BlockId) -> bool {
        let Some(&terminator_id) = self.blocks[block].insns.last()
            else { return false };
        if matches!(self.find_ref(terminator_id), Insn::Jump(edge) if self.blocks[edge.target].pinned) {
            // The block may get more incoming edges later
            return false;
        }
        let &mut Insn::Jump(ref mut edge) = self.resolve(terminator_id).insn_mut(self)
            else { return false };
        if edge.target == block {
            // Can't absorb self
            return false;
        }
        if num_in_edges[edge.target] != 1 {
            // Can't absorb block if it's the target of more than one branch
            return false;
        }
        // Link up params with block args
        let args = std::mem::take(&mut edge.args);
        let target = edge.target;
        // Drop the borrow of edge, which drops the borrow of self, which allows us to mutate self
        // again.
        let _ = edge;
        let params = std::mem::take(&mut self.blocks[target].params);
        assert_eq!(args.len(), params.len());
        for (arg, param) in args.iter().zip(params) {
            self.make_equal_to(param, *arg);
        }
        // Remove branch instruction
        self.blocks[block].insns.pop();
        // Move target instructions into block
        let target_insns = std::mem::take(&mut self.blocks[target].insns);
        self.blocks[block].insns.extend(target_insns);
        true
    }

    /// Clean up linked lists of blocks A -> B -> C into A (with B's and C's instructions).
    fn clean_cfg(&mut self) {
        // num_in_edges is invariant throughout cleaning the CFG:
        // * we don't allocate new blocks
        // * blocks that get absorbed are not in RPO anymore
        // * blocks pointed to by blocks that get absorbed retain the same number of in-edges
        let mut num_in_edges = vec![0; self.blocks.len()];
        for block in self.reverse_post_order() {
            for target in self.successors(block) {
                num_in_edges[target] += 1;
            }
        }
        let mut changed = false;
        loop {
            let mut iter_changed = false;
            for block in self.reverse_post_order() {
                // Ignore transient empty blocks
                if self.blocks[block].insns.is_empty() { continue; }
                loop {
                    let absorbed = self.absorb_dst_block(&num_in_edges, block);
                    if !absorbed { break; }
                    iter_changed = true;
                }
            }
            if !iter_changed { break; }
            changed = true;
        }
        if changed {
            crate::stats::trace_compile_phase("infer_types", || self.infer_types());
        }
    }

    /// Remove duplicate PatchPoint instructions, within each basic block and across forward edges,
    /// and hoist the remaining ones to the start of their span.
    ///
    /// A PatchPoint is emitted right before the code that relies on its
    /// Invariant, but it checks nothing at run time. So, it is just as correct
    /// at any earlier point that has a valid FrameState, as long as nothing in
    /// between may invalidate an Invariant.
    ///
    /// A span starts at a PatchPoint and ends at the next instruction that may
    /// invalidate an Invariant. Within a span:
    ///
    /// * Two PatchPoints that assert the same Invariant are redundant, so only
    ///   the first is kept.
    /// * Every other PatchPoint moves next to the first one and adopts its
    ///   FrameState, which describes the interpreter state at that point.
    ///
    /// A PushInlineFrame outside a span marks the start of a new span as well.
    /// That span uses the inline frame's `exit_state`, so PatchPoints land just
    /// before the inline frame push.
    ///
    /// Hoisting frees the values that only a PatchPoint's old FrameState kept
    /// alive. For a PatchPoint in an inlined callee, it also lets
    /// [`Function::eliminate_empty_inline_frames`] remove the frame.
    fn optimize_patch_points(&mut self) {
        // The instructions that follow the current span's PatchPoints.
        let mut non_patch_points: Vec<InsnId> = Vec::new();

        let cfi = ControlFlowInfo::new(self);
        let mut rpo_indexes = vec![usize::MAX; self.blocks.len()];
        for (rpo_index, &block_id) in cfi.reverse_post_order().iter().enumerate() {
            rpo_indexes[block_id] = rpo_index;
        }
        // The invariants that every path to the end of each block has checked since the last
        // instruction that may invalidate one, by block
        let mut checked_at_end: Vec<HashSet<Invariant>> = vec![HashSet::default(); self.blocks.len()];
        for (rpo_index, &block_id) in cfi.reverse_post_order().iter().enumerate() {
            // A block starts with the invariants checked at the end of all of its predecessors.
            // Don't look through back edges, whose sources haven't been visited yet.
            let preds = cfi.predecessors(block_id);
            let mut seen = match preds.split_first() {
                Some((&first, rest)) if preds.iter().all(|&pred| rpo_indexes[pred] < rpo_index) => {
                    let mut seen = checked_at_end[first].clone();
                    for &pred in rest {
                        seen.retain(|invariant| checked_at_end[pred].contains(invariant));
                    }
                    seen
                }
                _ => HashSet::default(),
            };
            // The FrameState that the current span's PatchPoints exit with (None when outside a span).
            let mut span_state: Option<InsnId> = None;
            let insns = std::mem::take(&mut self.blocks[block_id].insns);
            let mut new_insns = Vec::with_capacity(insns.len());
            for insn_id in insns {
                // Read the instruction as stored, without resolving it through union-find.
                // PatchPoint and PushInlineFrame have no output, so they are never replaced
                // and there is nothing to resolve. All other instructions are only queried for
                // their effects and so don't need to be resolved.
                match &mut self.insns[insn_id] {
                    Insn::PatchPoint { invariant, state } => {
                        if !seen.insert(*invariant) {
                            continue;
                        }
                        match span_state {
                            Some(span_state) => *state = span_state,
                            None => span_state = Some(*state),
                        }
                        new_insns.push(insn_id);
                    }
                    Insn::PushInlineFrame { exit_state, .. } if span_state.is_none() => {
                        // TODO (nirvdrum 2026-12-04) Once a side exit can materialize an elided
                        // inline frame, start the span after the push with the callee's entry
                        // state. Exiting with `exit_state` makes the interpreter redo the send,
                        // including any argument preparation that already ran.
                        span_state = Some(*exit_state);
                        non_patch_points.push(insn_id);
                    }
                    insn if insn.may_invalidate_invariants() => {
                        // End the span and complete the hoist by moving its non-PatchPoint
                        // instructions after the PatchPoint group.
                        seen.clear();
                        span_state = None;
                        new_insns.append(&mut non_patch_points);
                        new_insns.push(insn_id);
                    }
                    _ if span_state.is_some() => non_patch_points.push(insn_id),
                    _ => new_insns.push(insn_id),
                }
            }
            new_insns.append(&mut non_patch_points);
            self.blocks[block_id].insns = new_insns;
            checked_at_end[block_id] = seen;
        }
    }

    /// Remove duplicate CheckInterrupts instructions within each basic block.
    /// Only the last CheckInterrupts in a block is needed unless an intervening
    /// instruction writes to InterruptFlag (e.g. a call), which resets tracking.
    fn remove_duplicate_check_interrupts(&mut self) {
        for block_id in self.reverse_post_order() {
            let mut seen = false;
            let insns = std::mem::take(&mut self.blocks[block_id].insns);
            let mut new_insns = Vec::with_capacity(insns.len());
            for insn_id in insns.into_iter().rev() {
                let insn = &self.insns[insn_id];
                if matches!(insn, Insn::CheckInterrupts { .. }) {
                    if seen { continue; }
                    seen = true;
                } else if insn.effects_of().write_bits().overlaps(abstract_heaps::InterruptFlag) {
                    seen = false;
                }
                new_insns.push(insn_id);
            }
            new_insns.reverse();
            self.blocks[block_id].insns = new_insns;
        }
    }

    /// Whether `insn` may stay between a PushInlineFrame/PopInlineFrame pair
    /// that gets elided, i.e. whether it can neither take a side exit nor
    /// observe the frame:
    /// * Its effects must be confined to the Stats heap, so it doesn't read
    ///   or write anything observable (in particular Frame and Control).
    ///   Stats counters only bump a global counter, so allowing them keeps
    ///   this pass enabled when --zjit-stats inserts IncrCounter between
    ///   every PushInlineFrame/PopInlineFrame.
    /// * It must not reference a FrameState `Snapshot` operand: a side exit
    ///   materializes the enclosing inlined frame, and effects don't model
    ///   deopt for otherwise pure instructions like `FixnumAdd`.
    ///   (`Snapshot` instructions themselves are exempt: they are inert data
    ///   that cannot side-exit, so they should not prevent elision.)
    /// * `LoadSP` reads the frame-dependent SP register despite having empty
    ///   effects, so it's excluded explicitly.
    fn can_elide_enclosing_frame(&self, insn: &Insn) -> bool {
        // A `Snapshot` only matters as the deopt state of an instruction
        // that can side-exit. It shouldn't prevent elision on its own.
        // Side-exiting instructions will block elision when they're scanned.
        // TODO (nirvdrum 2026-09-02) Replace this specific instruction check with a check of the instruction's effects.
        if matches!(insn, Insn::Snapshot { .. }) {
            return true;
        }
        // TODO: Model LoadSP as reading from the control frame and drop this
        // special case.
        if matches!(insn, Insn::LoadSP) {
            return false;
        }
        let effects = insn.effects_of();
        if !(abstract_heaps::Stats.includes(effects.read_bits()) && abstract_heaps::Stats.includes(effects.write_bits())) {
            return false;
        }
        // TODO: Model the possibility of taking a side exit as a subeffect of
        // Control so that the effect check above subsumes this operand scan.
        let mut references_snapshot = false;
        insn.for_each_operand(|opnd| {
            let opnd = self.union_find.borrow().find_const(opnd);
            if matches!(&self.insns[opnd], Insn::Snapshot { .. }) {
                references_snapshot = true;
            }
        });
        !references_snapshot
    }

    /// Remove PushInlineFrame/PopInlineFrame pairs whose inlined body has been
    /// optimized away entirely.
    ///
    /// When an inlined callee folds to a constant (e.g. a method body guarded by a
    /// constant that is false), earlier passes can leave a PushInlineFrame that is
    /// immediately followed by its matching PopInlineFrame, with only instructions
    /// that neither take a side exit nor observe the frame in between (see
    /// [`Function::can_elide_enclosing_frame`]). Such a frame is unobservable:
    /// nothing between the push and the pop can take a side exit, allocate, raise,
    /// or
    /// walk the frame chain, so pushing and popping the frame is pure overhead.
    /// This pass deletes both instructions of each such pair.
    ///
    /// A `PatchPoint` in a method frame doesn't keep it either, e.g. the one on `Integer#==`
    /// in an inlined `BasicObject#!=`. It only exits when its invariant is invalidated, and
    /// nothing before it in the frame has an effect, so it can exit by re-executing the send
    /// that pushed the frame instead. HotSpot and V8 similarly never materialize an inlined
    /// frame unless they deoptimize.
    ///
    /// Pairs are matched per basic block with a stack so that nested pairs are
    /// handled: an inner elided pair doesn't prevent the outer pair from being
    /// elided, while an inner pair that must be kept also keeps the outer one
    /// (the kept push/pop observe and modify the frame chain). A PushInlineFrame
    /// whose PopInlineFrame lives in another block is left untouched.
    fn eliminate_empty_inline_frames(&mut self) {
        /// A PushInlineFrame whose matching PopInlineFrame hasn't been seen yet.
        struct PendingPush {
            /// The PushInlineFrame's instruction ID.
            push_id: InsnId,
            /// Snapshot of the send that pushed the frame, if exits can re-execute it.
            exit_state: Option<InsnId>,
            /// Whether an instruction that may take a side exit or observe the
            /// frame has been seen since the push. If so, the pair must be kept.
            frame_observed: bool,
            /// PatchPoints in the frame. They exit only when invalidated, and nothing before them
            /// in the frame has an effect, so they can exit by re-executing the send instead.
            patch_points: Vec<InsnId>,
        }

        for block_id in self.reverse_post_order() {
            // First, find the (PushInlineFrame, PopInlineFrame) pairs to elide.
            let mut elided_pairs: Vec<(InsnId, InsnId)> = Vec::new();
            let mut pending_pushes: Vec<PendingPush> = Vec::new();
            // PatchPoints to move out of elided frames, with the exit state to move them to.
            let mut rehomed_patch_points: HashMap<InsnId, InsnId> = HashMap::default();
            for &insn_id in &self.blocks[block_id].insns {
                match self.find_ref(insn_id) {
                    &Insn::PushInlineFrame { exit_state, captured, .. } => {
                        // An inlined block's frame has no send to re-execute
                        let exit_state = captured.is_none().then_some(exit_state);
                        pending_pushes.push(PendingPush { push_id: insn_id, exit_state, frame_observed: false, patch_points: vec![] });
                    }
                    Insn::PopInlineFrame { .. } => {
                        match pending_pushes.pop() {
                            Some(PendingPush { push_id, exit_state, frame_observed: false, patch_points }) => {
                                // Empty pair: elide both the push and this pop.
                                elided_pairs.push((push_id, insn_id));
                                if !patch_points.is_empty() {
                                    let exit_state = exit_state.expect("frames with PatchPoints have an exit state");
                                    for &patch_point in &patch_points {
                                        rehomed_patch_points.insert(patch_point, exit_state);
                                    }
                                    // The PatchPoints now exit in the enclosing frame.
                                    if let Some(outer) = pending_pushes.last_mut() {
                                        if outer.exit_state.is_some() {
                                            outer.patch_points.extend(patch_points);
                                        } else {
                                            outer.frame_observed = true;
                                        }
                                    }
                                }
                            }
                            Some(PendingPush { frame_observed: true, .. }) => {
                                // Keep the pair. It observes the frame chain, so the
                                // enclosing pair (if any) must be kept too.
                                if let Some(outer) = pending_pushes.last_mut() {
                                    outer.frame_observed = true;
                                }
                            }
                            None => {
                                // The matching push is in another block; leave it alone.
                            }
                        }
                    }
                    Insn::PatchPoint { .. } if pending_pushes.last().is_some_and(|push| push.exit_state.is_some()) => {
                        pending_pushes.last_mut().unwrap().patch_points.push(insn_id);
                    }
                    insn => {
                        if !pending_pushes.is_empty() && !self.can_elide_enclosing_frame(insn) {
                            // The instruction may take a side exit or observe the frame,
                            // so the innermost pending pair must be kept. Enclosing pairs
                            // don't need to be marked here: a kept pair marks its
                            // enclosing pair when its PopInlineFrame is reached, so the
                            // flag propagates outward one pop at a time.
                            pending_pushes.last_mut().unwrap().frame_observed = true;
                        }
                    }
                }
            }
            if elided_pairs.is_empty() {
                continue;
            }

            for (patch_point, exit_state) in rehomed_patch_points {
                let Insn::PatchPoint { state, .. } = &mut self.insns[patch_point] else { unreachable!() };
                *state = exit_state;
            }

            // Elide each pair: drop the pop, and drop the push as well, except
            // that with --zjit-stats it's replaced with a counter of how many
            // times execution passes an elided pair at run-time.
            let mut rewrites: HashMap<InsnId, Option<InsnId>> = HashMap::default();
            for (push_id, pop_id) in elided_pairs {
                let replacement = get_option!(stats)
                    .then(|| self.new_insn(Insn::IncrCounter(Counter::empty_inline_frame_count)));
                rewrites.insert(push_id, replacement);
                rewrites.insert(pop_id, None);
            }
            self.blocks[block_id].insns.retain_mut(|insn_id| {
                match rewrites.get(insn_id) {
                    Some(Some(replacement)) => {
                        *insn_id = *replacement;
                        true
                    }
                    Some(None) => false,
                    None => true,
                }
            });
        }
    }

    /// Return a list that has entry_block and then jit_entry_blocks
    fn entry_blocks(&self) -> Vec<BlockId> {
        let mut entry_blocks = self.jit_entry_blocks.clone();
        entry_blocks.insert(0, self.entry_block);
        entry_blocks
    }

    pub fn is_entry_block(&self, block_id: BlockId) -> bool {
        self.entry_block == block_id || self.jit_entry_blocks.contains(&block_id)
    }

    /// Populate the entries superblock with an Entries instruction targeting all entry blocks.
    /// Must be called after all entry blocks have been created.
    fn seal_entries(&mut self) {
        let targets = self.entry_blocks();
        self.push_insn(self.entries_block, Insn::Entries { targets });
    }

    /// Return a traversal of the `Function`'s `BlockId`s in reverse post-order.
    pub fn reverse_post_order(&self) -> Vec<BlockId> {
        let mut result = self.post_order_from(self.entries_block);
        result.reverse();
        result
    }

    fn post_order_from(&self, start: BlockId) -> Vec<BlockId> {
        #[derive(PartialEq)]
        enum Action {
            VisitEdges,
            VisitSelf,
        }
        let mut result = Vec::with_capacity(self.blocks.len());
        let mut seen = BlockSet::with_capacity(self.blocks.len());
        let mut stack = Vec::with_capacity(self.blocks.len() * 2);
        stack.push((start, Action::VisitEdges));
        while let Some((block, action)) = stack.pop() {
            if action == Action::VisitSelf {
                result.push(block);
                continue;
            }
            if !seen.insert(block) { continue; }
            stack.push((block, Action::VisitSelf));
            for target in self.successors(block) {
                stack.push((target, Action::VisitEdges));
            }
        }
        result
    }

    fn assert_validates(&self) {
        if let Err(err) = self.validate() {
            eprintln!("Function failed validation.");
            eprintln!("Err: {err:?}");
            eprintln!("{}", FunctionPrinter::with_snapshot(self));
            panic!("Aborting...");
        }
    }

    /// Helper function to make an Iongraph JSON "instruction".
    /// `uses`, `memInputs` and `attributes` are left empty for now, but may be populated
    /// in the future.
    fn make_iongraph_instr(id: InsnId, inputs: Vec<Json>, opcode: &str, ty: &str) -> Json {
        Json::object()
            // Add an offset of 0x1000 to avoid the `ptr` being 0x0, which iongraph rejects.
            .insert("ptr", id.0 + 0x1000)
            .insert("id", id.0)
            .insert("opcode", opcode)
            .insert("attributes", Json::empty_array())
            .insert("inputs", Json::Array(inputs))
            .insert("uses", Json::empty_array())
            .insert("memInputs", Json::empty_array())
            .insert("type", ty)
            .build()
    }

    /// Helper function to make an Iongraph JSON "block".
    fn make_iongraph_block(id: BlockId, predecessors: &[BlockId], successors: &[BlockId], instructions: Vec<Json>, attributes: Vec<&str>, loop_depth: u32) -> Json {
        Json::object()
            // Add an offset of 0x1000 to avoid the `ptr` being 0x0, which iongraph rejects.
            .insert("ptr", id.0 + 0x1000)
            .insert("id", id.0)
            .insert("loopDepth", loop_depth)
            .insert("attributes", Json::array(attributes))
            .insert("predecessors", Json::array(predecessors.iter().map(|x| usize::from(*x)).collect::<Vec<usize>>()))
            .insert("successors", Json::array(successors.iter().map(|x| usize::from(*x)).collect::<Vec<usize>>()))
            .insert("instructions", Json::array(instructions))
            .build()
    }

    /// Helper function to make an Iongraph JSON "function".
    /// Note that `lir` is unpopulated right now as ZJIT doesn't use its functionality.
    fn make_iongraph_function(pass_name: &str, hir_blocks: Vec<Json>) -> Json {
        Json::object()
            .insert("name", pass_name)
            .insert("mir", Json::object()
                .insert("blocks", Json::array(hir_blocks))
                .build()
            )
            .insert("lir", Json::object()
                .insert("blocks", Json::empty_array())
                .build()
            )
            .build()
    }

    /// Generate an iongraph JSON pass representation for this function.
    pub fn to_iongraph_pass(&self, pass_name: &str) -> Json {
        let mut ptr_map = PtrPrintMap::identity();
        if cfg!(test) {
            ptr_map.map_ptrs = true;
        }

        let mut hir_blocks = Vec::new();
        let dominators = Dominators::new(self);
        let cfi = &dominators.cfi;
        let loop_info = LoopInfo::new(&dominators);

        // Push each block from the iteration in reverse post order to `hir_blocks`.
        for block_id in self.reverse_post_order() {
            // Create the block with instructions.
            let block = &self.blocks[block_id];
            let predecessors = cfi.predecessors(block_id);
            let successors = cfi.successors(block_id);
            let mut instructions = Vec::new();

            // Process all instructions (parameters and body instructions).
            // Parameters are currently guaranteed to be Parameter instructions, but in the future
            // they might be refined to other instruction kinds by the optimizer.
            for insn_id in block.params.iter().chain(block.insns.iter()) {
                let insn_id = self.union_find.borrow().find_const(*insn_id);
                let insn = self.find(insn_id);

                // Snapshots are not serialized, so skip them.
                if matches!(insn, Insn::Snapshot {..}) {
                    continue;
                }

                // Instructions with no output or an empty type should have an empty type field.
                let type_str = if insn.has_output() {
                    let insn_type = self.type_of(insn_id);
                    if insn_type.is_subtype(types::Empty) {
                        String::new()
                    } else {
                        insn_type.print(&ptr_map).to_string()
                    }
                } else {
                    String::new()
                };


                let opcode = insn.print(&ptr_map, Some(&FunctionPrinter::without_snapshot(self))).to_string();

                // Collect inputs for a given instruction.
                let mut inputs = Vec::new();
                insn.for_each_operand(|id| inputs.push(id.0.into()));
                let inputs: Vec<Json> = inputs;

                instructions.push(
                    Self::make_iongraph_instr(
                        insn_id,
                        inputs,
                        &opcode,
                        &type_str
                    )
                );
            }

            let mut attributes = vec![];
            if loop_info.is_back_edge_source(block_id) {
                attributes.push("backedge");
            }
            if loop_info.is_loop_header(block_id) {
                attributes.push("loopheader");
            }
            let loop_depth = loop_info.loop_depth(block_id);

            hir_blocks.push(Self::make_iongraph_block(
                block_id,
                predecessors,
                successors,
                instructions,
                attributes,
                loop_depth,
            ));
        }

        Self::make_iongraph_function(pass_name, hir_blocks)
    }

    /// Run all the optimization passes we have.
    pub fn optimize(&mut self) {
        let mut passes: Vec<Json> = Vec::new();
        let should_dump = get_option!(dump_hir_iongraph);

        macro_rules! counter_for {
            // Bucket all strength reduction together
            (type_specialize) => { Counter::compile_hir_strength_reduce_time_ns };
            (convert_no_profile_sends) => { Counter::compile_hir_strength_reduce_time_ns };
            // End strength reduction bucket
            (inline_methods) => { Counter::compile_hir_inline_methods_time_ns };
            (remove_trivial_block_params) => { Counter::compile_hir_remove_trivial_block_params_time_ns };
            (optimize_load_store) => { Counter::compile_hir_optimize_load_store_time_ns };
            (canonicalize) => { Counter::compile_hir_canonicalize_time_ns };
            (fold_constants) => { Counter::compile_hir_fold_constants_time_ns };
            (eliminate_dominated_branches) => { Counter::compile_hir_eliminate_dominated_branches_time_ns };
            (fuse_fixnum_compare_branches) => { Counter::compile_hir_fuse_fixnum_compare_branches_time_ns };
            (clean_cfg) => { Counter::compile_hir_clean_cfg_time_ns };
            (optimize_patch_points) => { Counter::compile_hir_optimize_patch_points_time_ns };
            (remove_duplicate_check_interrupts) => { Counter::compile_hir_remove_duplicate_check_interrupts_time_ns };
            (eliminate_empty_inline_frames) => { Counter::compile_hir_eliminate_empty_inline_frames_time_ns };
            (eliminate_dead_code) => { Counter::compile_hir_eliminate_dead_code_time_ns };
            ($name:ident) => { unimplemented!("Counter for pass {}", stringify!($name)) };
        }

        macro_rules! run_pass {
            ($name:ident) => {{
                let counter = counter_for!($name);
                let result = crate::stats::trace_compile_phase(stringify!($name), ||
                    crate::stats::with_time_stat(counter, || self.$name())
                );
                #[cfg(debug_assertions)] crate::stats::trace_compile_phase("validate", || self.assert_validates());
                if should_dump {
                    passes.push(
                        self.to_iongraph_pass(stringify!($name))
                    );
                }

                result
            }};
        }

        if should_dump {
            passes.push(self.to_iongraph_pass("unoptimized"));
        }

        // The optimization pipeline runs in a fixed-point loop so that inlining and
        // type specialization can feed each other: an iteration inlines direct calls and
        // the next one specializes the freshly inlined code, which in turn can expose
        // calls that only became monomorphic after that specialization. Inlining naturally
        // stops when it reaches a fixed point, while inline_max_iterations sets an upper bound
        // on inlining passes. If we reach the max, we run the loop one more time with inlining
        // disabled in order to optimize the results of the last inlining operation.
        let inline_max_iterations = get_option!(inline_max_iterations);
        let mut has_ever_inlined = false;
        for iteration in 0..=inline_max_iterations {
            // Function is assumed to have types inferred already
            run_pass!(type_specialize);
            // Cap inlining at inline_max_iterations passes; the trailing iteration (see above)
            // runs the rest of the pipeline with inlining off.
            let did_inline = if iteration < inline_max_iterations {
                run_pass!(inline_methods)
            } else {
                false
            };
            has_ever_inlined |= did_inline;
            run_pass!(convert_no_profile_sends);
            run_pass!(remove_trivial_block_params);
            run_pass!(optimize_load_store);
            run_pass!(canonicalize);
            run_pass!(fold_constants);
            run_pass!(eliminate_dominated_branches);
            run_pass!(clean_cfg);
            run_pass!(optimize_patch_points);
            run_pass!(remove_duplicate_check_interrupts);
            if has_ever_inlined {
                run_pass!(eliminate_empty_inline_frames);
            }
            run_pass!(eliminate_dead_code);
            // After DCE so that dead Snapshots (one per YARV instruction) no longer count as
            // uses of the compare; only side exits that actually need it keep it alive.
            run_pass!(fuse_fixnum_compare_branches);

            if !did_inline {
                break;
            }
        }

        if should_dump {
            let iseq_name = iseq_get_location(self.iseq, 0);
            self.dump_iongraph(&iseq_name, passes);
        }
    }

    /// Dump HIR passed to codegen if specified by options.
    pub fn dump_hir(&self) {
        // Dump HIR after optimization
        match get_option!(dump_hir_opt) {
            Some(DumpHIR::WithoutSnapshot) => print_hir_dump("Optimized HIR", &FunctionPrinter::without_snapshot(self)),
            Some(DumpHIR::All) => print_hir_dump("Optimized HIR", &FunctionPrinter::with_snapshot(self)),
            Some(DumpHIR::Debug) => print_hir_dump("Optimized HIR", &format_args!("{:#?}", self)),
            None => {},
        }
    }

    pub fn dump_iongraph(&self, function_name: &str, passes: Vec<Json>) {
        fn sanitize_for_filename(name: &str) -> String {
            name.chars()
                .map(|c| {
                    if c.is_ascii_alphanumeric() || c == '_' || c == '-' {
                        c
                    } else {
                        '_'
                    }
                })
                .collect()
        }

        use std::io::Write;
        let dir = format!("/tmp/zjit-iongraph-{}", std::process::id());
        std::fs::create_dir_all(&dir).expect("Unable to create directory.");
        let sanitized = sanitize_for_filename(function_name);
        let path = format!("{dir}/func_{sanitized}.json");
        let mut file = std::fs::File::create(path).unwrap();
        let json = Json::object()
            .insert("name", function_name)
            .insert("passes", passes)
            .build();
        writeln!(file, "{json}").unwrap();
    }

    /// Validates the following:
    /// 1. Basic block jump args match parameter arity.
    /// 2. Every terminator must be in the last position.
    /// 3. Every block must have a terminator.
    fn validate_block_terminators_and_jumps(&self) -> Result<(), ValidationError> {
        let check_edge = |block_id: BlockId, edge: &BranchEdge| -> Result<(), ValidationError> {
            let target_len = self.blocks[edge.target].params.len();
            let args_len = edge.args.len();
            if target_len != args_len {
                return Err(ValidationError::MismatchedBlockArity(block_id, target_len, args_len));
            }
            Ok(())
        };

        for block_id in self.reverse_post_order() {
            let insns = &self.blocks[block_id].insns;
            for (idx, insn_id) in insns.iter().enumerate() {
                // No need for resolve(): we only look at edge targets/arity and terminators.
                let insn = self.find_ref(*insn_id);
                // Validate arity for all branch edges
                match insn {
                    Insn::Jump(edge) => {
                        check_edge(block_id, edge)?;
                    }
                    Insn::CondBranch { if_true, if_false, .. } => {
                        check_edge(block_id, if_true)?;
                        check_edge(block_id, if_false)?;
                    }
                    Insn::CondBranchHasType(insn) => {
                        check_edge(block_id, &insn.if_true)?;
                        check_edge(block_id, &insn.if_false)?;
                    }
                    Insn::CondBranchTest { if_true, if_false, .. } => {
                        check_edge(block_id, if_true)?;
                        check_edge(block_id, if_false)?;
                    }
                    Insn::CondBranchFixnumCmp(insn) => {
                        check_edge(block_id, &insn.if_true)?;
                        check_edge(block_id, &insn.if_false)?;
                    }
                    _ => {}
                }

                if insn.is_terminator() {
                    // Blow up if we have a terminator that isn't at the end
                    // of the block.
                    if idx != insns.len() - 1 {
                        return Err(ValidationError::TerminatorNotAtEnd(block_id, *insn_id, idx))
                    }
                }
                // If the last instruction isn't a terminator, return an error
                if idx == insns.len() - 1 {
                    if !insn.is_terminator() {
                        return Err(ValidationError::BlockHasNoTerminator(block_id));
                    }
                }
            }
        }
        Ok(())
    }

    /// Check that we have a reducible control-flow graph. Some optimizations and assumptions
    /// assume reducibility (TODO: which?).
    ///
    /// A CFG is irreducible if it contains a back-edge `B->H` to a loop header `H` where `B` is
    /// not dominated by `H`.
    fn validate_reducible(&self) -> Result<(), ValidationError> {
        let rpo = self.reverse_post_order();
        let mut rpo_index = vec![0; self.blocks.len()];
        for (idx, &block) in rpo.iter().enumerate() {
            rpo_index[block] = idx;
        }
        let dominators = Dominators::new(self);
        for block in rpo {
            for target in self.successors(block) {
                if rpo_index[target] <= rpo_index[block] {
                    // This is a back-edge. Check that the target dominates the source.
                    if !dominators.is_dominated_by(block, target) {
                        return Err(ValidationError::IrreducibleLoopEdge(block, target));
                    }
                }
            }
        }
        Ok(())
    }

    // This performs a dataflow def-analysis over the entire CFG to detect any
    // possibly undefined instruction operands.
    fn validate_definite_assignment(&self) -> Result<(), ValidationError> {
        // Map of block ID -> InsnSet
        // Initialize with all missing values at first, to catch if a jump target points to a
        // missing location.
        let mut assigned_in = vec![None; self.num_blocks()];
        let rpo = self.reverse_post_order();
        // Begin with every block having every variable defined, except for entries_block, which
        // starts with nothing defined.
        for &block in &rpo {
            if block == self.entries_block {
                assigned_in[block] = Some(InsnSet::with_capacity(self.insns.len()));
            } else {
                let mut all_ones = InsnSet::with_capacity(self.insns.len());
                all_ones.insert_all();
                assigned_in[block] = Some(all_ones);
            }
        }
        let mut worklist = VecDeque::with_capacity(self.num_blocks());
        worklist.push_back(self.entries_block);
        while let Some(block) = worklist.pop_front() {
            let mut assigned = assigned_in[block].clone().unwrap();
            for &param in &self.blocks[block].params {
                assigned.insert(param);
            }
            for &insn_id in &self.blocks[block].insns {
                let insn_id = self.union_find.borrow().find_const(insn_id);
                // No need for resolve(): we only look at jump targets here, and the
                // operand check below resolves each operand itself.
                let insn = self.find_ref(insn_id);
                let mut propagate = |target: BlockId| -> Result<(), ValidationError> {
                    let Some(block_in) = assigned_in[target].as_mut() else {
                        return Err(ValidationError::JumpTargetNotInRPO(target));
                    };
                    if block_in.intersect_with(&assigned) {
                        worklist.push_back(target);
                    }
                    Ok(())
                };
                match insn {
                    Insn::Jump(edge) => propagate(edge.target)?,
                    Insn::CondBranch { if_true, if_false, .. } => {
                        propagate(if_true.target)?;
                        propagate(if_false.target)?;
                    }
                    Insn::CondBranchHasType(insn) => {
                        propagate(insn.if_true.target)?;
                        propagate(insn.if_false.target)?;
                    }
                    Insn::CondBranchTest { if_true, if_false, .. } => {
                        propagate(if_true.target)?;
                        propagate(if_false.target)?;
                    }
                    Insn::CondBranchFixnumCmp(insn) => {
                        propagate(insn.if_true.target)?;
                        propagate(insn.if_false.target)?;
                    }
                    Insn::Entries { targets } => {
                        for &target in targets {
                            propagate(target)?;
                        }
                    }
                    insn if insn.has_output() => {
                        assigned.insert(insn_id);
                    }
                    _ => {}
                }
            }
        }
        // Check that each instruction's operands are assigned
        for &block in &rpo {
            let mut assigned = assigned_in[block].clone().unwrap();
            for &param in &self.blocks[block].params {
                assigned.insert(param);
            }
            for &insn_id in &self.blocks[block].insns {
                let insn_id = self.union_find.borrow().find_const(insn_id);
                self.insns[insn_id].try_for_each_operand(|operand| {
                    let operand = self.union_find.borrow().find_const(operand);
                    if !assigned.get(operand) {
                        return Err(ValidationError::OperandNotDefined(block, insn_id, operand));
                    }
                    Ok(())
                })?;
                if self.insns[insn_id].has_output() {
                    assigned.insert(insn_id);
                }
            }
        }
        Ok(())
    }

    /// Checks that each instruction('s representative) appears only once in the CFG.
    fn validate_insn_uniqueness(&self) -> Result<(), ValidationError> {
        let mut seen = InsnSet::with_capacity(self.insns.len());
        for block_id in self.reverse_post_order() {
            for &insn_id in &self.blocks[block_id].insns {
                let insn_id = self.union_find.borrow().find_const(insn_id);
                if !seen.insert(insn_id) {
                    return Err(ValidationError::DuplicateInstruction(block_id, insn_id));
                }
            }
        }
        Ok(())
    }

    fn assert_subtype(&self, user: InsnId, operand: InsnId, expected: Type) -> Result<(), ValidationError> {
        let actual = self.type_of(operand);
        if !actual.is_subtype(expected) {
            return Err(ValidationError::MismatchedOperandType(user, operand, format!("{expected}"), format!("{actual}")));
        }
        Ok(())
    }

    fn validate_block_handler(&self, insn_id: InsnId, block: Option<BlockHandler>) -> Result<(), ValidationError> {
        match block {
            Some(BlockHandler::BlockArgProc(proc_id)) => self.assert_subtype(insn_id, proc_id, Type::from_class(unsafe { rb_cProc })),
            Some(BlockHandler::BlockArgSymbol(symbol)) => self.assert_subtype(insn_id, symbol, types::StaticSymbol),
            Some(BlockHandler::FrameBlock(block_handler)) => self.assert_subtype(insn_id, block_handler, types::CInt64),
            _ => Ok(()),
        }
    }

    fn validate_insn_type(&self, insn_id: InsnId) -> Result<(), ValidationError> {
        let insn_id = self.union_find.borrow().find_const(insn_id);
        // No need for resolve(): type_of() resolves operands for us.
        match *self.find_ref(insn_id) {
            // Instructions with no InsnId operands (except state) or nothing to assert
            Insn::Const { .. }
            | Insn::Comment { .. }
            | Insn::Param
            | Insn::LoadArg { .. }
            | Insn::PutSpecialObject { .. }
            | Insn::LoadField { .. }
            | Insn::LoadKlassCacheEntry { .. }
            | Insn::GetConstantPath { .. }
            | Insn::IsBlockGiven { .. }
            | Insn::GetGlobal { .. }
            | Insn::LoadPC
            | Insn::LoadSP
            | Insn::LoadEC
            | Insn::GetEP { .. }
            | Insn::BreakPoint | Insn::Unreachable
            | Insn::LoadSelf
            | Insn::Snapshot { .. }
            | Insn::Jump { .. }
            | Insn::Entries { .. }
            | Insn::EntryPoint { .. }
            | Insn::ResumeEntryPoint { .. }
            | Insn::PatchPoint { .. }
            | Insn::SideExit { .. }
            | Insn::IncrCounter { .. }
            | Insn::IncrCounterPtr { .. }
            | Insn::CheckInterrupts { .. }
            | Insn::GetClassVar { .. }
            | Insn::GetSpecialNumber { .. }
            | Insn::GetSpecialSymbol { .. }
            | Insn::GetBlockParam { .. }
            | Insn::SymToProc { .. }
            | Insn::StoreField { .. } => {
                Ok(())
            }
            Insn::GetCref { ep } => self.assert_subtype(insn_id, ep, types::CPtr),
            // Instructions with 1 Ruby object operand
            Insn::Test { val }
            | Insn::BoolNegate { val }
            | Insn::IsMethodCfunc { val, .. }
            | Insn::SetGlobal { val, .. }
            | Insn::SetLocal { val, .. }
            | Insn::SetClassVar { val, .. }
            | Insn::Return { val }
            | Insn::Throw { val, .. }
            | Insn::GuardType { val, .. }
            | Insn::ToArray { val, .. }
            | Insn::ExpandArrayToAry { val, .. }
            | Insn::ToNewArray { val, .. }
            | Insn::Defined { v: val, .. }
            | Insn::ObjectAlloc { val, .. }
            | Insn::DupArrayInclude { target: val, .. }
            | Insn::GetIvar { self_val: val, .. }
            | Insn::CCall { recv: val, .. }
            | Insn::FixnumBitCheck { val, .. } // TODO (https://github.com/Shopify/ruby/issues/859) this should check Fixnum, but then test_checkkeyword_tests_fixnum_bit fails
            | Insn::DefinedIvar { self_val: val, .. } => {
                self.assert_subtype(insn_id, val, types::BasicObject)
            }
            // Instructions with 2 Ruby object operands
            Insn::SetIvar { self_val: left, val: right, .. }
            | Insn::NewRange { low: left, high: right, .. }
            | Insn::CheckMatch { target: left, pattern: right, .. }
            | Insn::WriteBarrier { recv: left, val: right } => {
                self.assert_subtype(insn_id, left, types::RubyValue)?;
                self.assert_subtype(insn_id, right, types::RubyValue)
            }
            Insn::GetConstant { klass, allow_nil, .. } => {
                self.assert_subtype(insn_id, klass, types::BasicObject)?;
                self.assert_subtype(insn_id, allow_nil, types::BoolExact)
            }
            Insn::AnyToString { val, .. } => {
                self.assert_subtype(insn_id, val, types::BasicObject)
            }
            Insn::FixnumToString { val, .. } => {
                self.assert_subtype(insn_id, val, types::Fixnum)
            }
            Insn::PushInlineFrame { recv, block, .. } => {
                self.assert_subtype(insn_id, recv, types::BasicObject)?;
                self.validate_block_handler(insn_id, block)
            }
            // Instructions with recv and a Vec of Ruby objects
            | Insn::Send { recv, ref args, .. }
            | Insn::SendForward { recv, ref args, .. }
            | Insn::InvokeSuper { recv, ref args, .. }
            | Insn::InvokeSuperForward { recv, ref args, .. }
            | Insn::InvokeBuiltin { recv, ref args, .. }
            | Insn::InvokeProc { recv, ref args, .. }
            | Insn::ArrayInclude { target: recv, elements: ref args, .. } => {
                self.assert_subtype(insn_id, recv, types::BasicObject)?;
                for &arg in args {
                    self.assert_subtype(insn_id, arg, types::BasicObject)?;
                }
                Ok(())
            }
            Insn::SendDirect(ref insn) => {
                self.assert_subtype(insn_id, insn.recv, types::BasicObject)?;
                for &arg in &insn.args {
                    self.assert_subtype(insn_id, arg, types::BasicObject)?;
                }
                self.validate_block_handler(insn_id, insn.block)
            }
            Insn::CCallWithGC(ref insn) => {
                self.assert_subtype(insn_id, insn.recv, types::BasicObject)?;
                for &arg in &insn.args {
                    self.assert_subtype(insn_id, arg, types::BasicObject)?;
                }
                Ok(())
            }
            Insn::CCallWithFrame(ref insn) => {
                self.assert_subtype(insn_id, insn.recv, types::BasicObject)?;
                for &arg in &insn.args {
                    self.assert_subtype(insn_id, arg, types::BasicObject)?;
                }
                self.validate_block_handler(insn_id, insn.block)
            }
            Insn::CCallVariadic(ref insn) => {
                self.assert_subtype(insn_id, insn.recv, types::BasicObject)?;
                for &arg in &insn.args {
                    self.assert_subtype(insn_id, arg, types::BasicObject)?;
                }
                self.validate_block_handler(insn_id, insn.block)
            }
            Insn::ArrayPackBuffer { ref elements, fmt, buffer, .. } => {
                self.assert_subtype(insn_id, fmt, types::BasicObject)?;
                if let Some(buffer) = buffer {
                    self.assert_subtype(insn_id, buffer, types::BasicObject)?;
                }
                for &element in elements {
                    self.assert_subtype(insn_id, element, types::BasicObject)?;
                }
                Ok(())
            }
            // Instructions with a Vec of Ruby objects
            Insn::InvokeBlock { ref args, .. }
            | Insn::InvokeBlockIseqDirect { ref args, .. }
            | Insn::InvokeBlockIfunc { ref args, .. }
            | Insn::NewArray { elements: ref args, .. }
            | Insn::ArrayHash { elements: ref args, .. }
            | Insn::ArrayMin { elements: ref args, .. }
            | Insn::ArrayMax { elements: ref args, .. } => {
                for &arg in args {
                    self.assert_subtype(insn_id, arg, types::BasicObject)?;
                }
                Ok(())
            }
            Insn::NewHash { ref elements, .. } => {
                if elements.len() % 2 != 0 {
                    return Err(ValidationError::MiscValidationError(insn_id, "NewHash elements length is not even".to_string()));
                }
                for &element in elements {
                    self.assert_subtype(insn_id, element, types::BasicObject)?;
                }
                Ok(())
            }
            Insn::StringConcat { ref strings, .. }
            | Insn::ToRegexp { values: ref strings, .. } => {
                for &string in strings {
                    self.assert_subtype(insn_id, string, types::String)?;
                }
                Ok(())
            }
            // Instructions with String operands
            Insn::StringCopy { val, .. } => self.assert_subtype(insn_id, val, types::StringExact),
            Insn::StringIntern { val, .. } => self.assert_subtype(insn_id, val, types::String),
            Insn::StringAppend { recv, other, .. } => {
                self.assert_subtype(insn_id, recv, types::StringExact)?;
                self.assert_subtype(insn_id, other, types::String)
            }
            Insn::StringAppendCodepoint { recv, other, .. } => {
                self.assert_subtype(insn_id, recv, types::StringExact)?;
                self.assert_subtype(insn_id, other, types::Fixnum)
            }
            Insn::StringEqual { left, right } => {
                self.assert_subtype(insn_id, left, types::String)?;
                self.assert_subtype(insn_id, right, types::String)
            }
            // Instructions with Array operands
            Insn::ArrayDup { val, .. } => self.assert_subtype(insn_id, val, types::ArrayExact),
            Insn::ArrayExtend { left, right, .. } => {
                // TODO(max): Do left and right need to be ArrayExact?
                self.assert_subtype(insn_id, left, types::Array)?;
                self.assert_subtype(insn_id, right, types::Array)
            }
            Insn::ArrayPush { array, .. }
            | Insn::ArrayPop { array, .. }
            | Insn::ArrayLength { array, .. } => {
                self.assert_subtype(insn_id, array, types::Array)
            }
            Insn::ArrayAref { array, index } => {
                self.assert_subtype(insn_id, array, types::Array)?;
                self.assert_subtype(insn_id, index, types::CInt64)
            }
            Insn::ArrayArefChecked { array, index, length } => {
                self.assert_subtype(insn_id, array, types::Array)?;
                self.assert_subtype(insn_id, index, types::CInt64)?;
                self.assert_subtype(insn_id, length, types::CInt64)
            }
            Insn::ArrayStore { array, index, val, .. } => {
                self.assert_subtype(insn_id, array, types::Array)?;
                self.assert_subtype(insn_id, index, types::CInt64)?;
                self.assert_subtype(insn_id, val, types::BasicObject)
            }
            Insn::AdjustBounds { index, length } => {
                self.assert_subtype(insn_id, index, types::CInt64)?;
                self.assert_subtype(insn_id, length, types::CInt64)
            }
            // Instructions with Hash operands
            Insn::HashAref { hash, .. }
            | Insn::HashAset { hash, .. } => self.assert_subtype(insn_id, hash, types::HashExact),
            Insn::HashDup { val, .. } => self.assert_subtype(insn_id, val, types::HashExact),
            // Other
            Insn::ObjectAllocClass { class, .. } => {
                if !class_has_leaf_allocator(class) {
                    return Err(ValidationError::MiscValidationError(insn_id, "ObjectAllocClass must have leaf allocator".to_string()));
                }
                Ok(())
            }
            Insn::IsBitEqual { left, right }
            | Insn::IsBitNotEqual { left, right } => {
                if self.is_a(left, types::CInt) && self.is_a(right, types::CInt) {
                    // TODO(max): Check that int sizes match
                    Ok(())
                } else if self.is_a(left, types::CPtr) && self.is_a(right, types::CPtr) {
                    Ok(())
                } else if self.is_a(left, types::RubyValue) && self.is_a(right, types::RubyValue) {
                    Ok(())
                } else {
                    Err(ValidationError::MiscValidationError(insn_id, "IsBitEqual can only compare CInt/CInt or RubyValue/RubyValue".to_string()))
                }
            }
            Insn::IntAdd { left, right }
            | Insn::IntLt { left, right } => {
                self.assert_subtype(insn_id, left, types::CInt64)?;
                self.assert_subtype(insn_id, right, types::CInt64)
            }
            Insn::IntAnd { left, right }
            | Insn::IntOr { left, right } => {
                // TODO: Expand this to other matching C integer sizes when we need them.
                let left_type = self.type_of(left);
                if left_type.is_subtype(types::CInt64) {
                    self.assert_subtype(insn_id, right, types::CInt64)
                } else if left_type.is_subtype(types::CUInt64) {
                    self.assert_subtype(insn_id, right, types::CUInt64)
                } else {
                    let all_ints = types::CInt64.union(types::CUInt64);
                    self.assert_subtype(insn_id, left, all_ints)?;
                    self.assert_subtype(insn_id, right, all_ints)
                }
            }
            Insn::BoxBool { val }
            | Insn::CondBranch { val, .. } => {
                self.assert_subtype(insn_id, val, types::CBool)
            }
            Insn::BoxFixnum { val, .. } => self.assert_subtype(insn_id, val, types::CInt64),
            Insn::UnboxFixnum { val } => {
                self.assert_subtype(insn_id, val, types::Fixnum)
            }
            Insn::FixnumAref { recv, index } => {
                self.assert_subtype(insn_id, recv, types::Fixnum)?;
                self.assert_subtype(insn_id, index, types::Fixnum)
            }
            Insn::FixnumAdd { left, right, .. }
            | Insn::FixnumSub { left, right, .. }
            | Insn::FixnumMult { left, right, .. }
            | Insn::FixnumDiv { left, right, .. }
            | Insn::FixnumMod { left, right, .. }
            | Insn::FixnumEq { left, right }
            | Insn::FixnumLt { left, right }
            | Insn::FixnumLe { left, right }
            | Insn::FixnumGt { left, right }
            | Insn::FixnumGe { left, right }
            | Insn::FixnumAnd { left, right }
            | Insn::FixnumOr { left, right }
            | Insn::FixnumXor { left, right }
            => {
                self.assert_subtype(insn_id, left, types::Fixnum)?;
                self.assert_subtype(insn_id, right, types::Fixnum)
            }
            Insn::NewRangeFixnum { low, high, .. } => {
                let fixnum_or_nil = types::Fixnum.union(types::NilClass);
                self.assert_subtype(insn_id, low, fixnum_or_nil)?;
                self.assert_subtype(insn_id, high, fixnum_or_nil)
            }
            Insn::FloatAdd { recv, other, .. }
            | Insn::FloatSub { recv, other, .. }
            | Insn::FloatMul { recv, other, .. }
            | Insn::FloatDiv { recv, other, .. }
            => {
                self.assert_subtype(insn_id, recv, types::Flonum)?;
                // other can be Flonum or Fixnum (rb_float_plus etc. handle both)
                self.assert_subtype(insn_id, other, types::Flonum.union(types::Fixnum))
            }
            Insn::FloatToInt { recv, .. } => {
                self.assert_subtype(insn_id, recv, types::Flonum)
            }
            Insn::FloatSqrt { val, .. } => {
                self.assert_subtype(insn_id, val, types::Flonum)
            }
            Insn::FloatCmp { left, right, .. } => {
                self.assert_subtype(insn_id, left, types::Flonum)?;
                self.assert_subtype(insn_id, right, types::Flonum)
            }
            Insn::FixnumToFloat { val } => {
                self.assert_subtype(insn_id, val, types::Fixnum)
            }
            Insn::FixnumLShift { left, right, .. }
            | Insn::FixnumRShift { left, right, .. } => {
                self.assert_subtype(insn_id, left, types::Fixnum)?;
                self.assert_subtype(insn_id, right, types::Fixnum)?;
                let Some(obj) = self.type_of(right).fixnum_value() else {
                    return Err(ValidationError::MismatchedOperandType(insn_id, right, "<a compile-time constant>".into(), "<unknown>".into()));
                };
                if obj < 0 {
                    return Err(ValidationError::MismatchedOperandType(insn_id, right, "<positive>".into(), format!("{obj}")));
                }
                if obj > 63 {
                    return Err(ValidationError::MismatchedOperandType(insn_id, right, "<less than 64>".into(), format!("{obj}")));
                }
                Ok(())
            }
            Insn::GuardBitEquals { val, expected, .. } => {
                match expected {
                    Const::Value(_) => self.assert_subtype(insn_id, val, types::RubyValue),
                    Const::CInt8(_) => self.assert_subtype(insn_id, val, types::CInt8),
                    Const::CInt16(_) => self.assert_subtype(insn_id, val, types::CInt16),
                    Const::CInt32(_) => self.assert_subtype(insn_id, val, types::CInt32),
                    Const::CInt64(_) => self.assert_subtype(insn_id, val, types::CInt64),
                    Const::CUInt8(_) => self.assert_subtype(insn_id, val, types::CUInt8),
                    Const::CUInt16(_) => self.assert_subtype(insn_id, val, types::CUInt16),
                    Const::CUInt32(_) => self.assert_subtype(insn_id, val, types::CUInt32),
                    Const::CAttrIndex(_) => self.assert_subtype(insn_id, val, types::CAttrIndex),
                    Const::CShape(_) => self.assert_subtype(insn_id, val, types::CShape),
                    Const::CUInt64(_) => self.assert_subtype(insn_id, val, types::CUInt64),
                    Const::CBool(_) => self.assert_subtype(insn_id, val, types::CBool),
                    Const::CDouble(_) => self.assert_subtype(insn_id, val, types::CDouble),
                    Const::CPtr(_) => self.assert_subtype(insn_id, val, types::CPtr),
                }
            }
            Insn::GuardAnyBitSet { val, mask, .. }
            | Insn::GuardNoBitsSet { val, mask, .. } => {
                match mask {
                    Const::CUInt8(_) | Const::CUInt16(_) | Const::CUInt32(_) | Const::CUInt64(_)
                        if self.is_a(val, types::CInt) || self.is_a(val, types::RubyValue) => {
                        Ok(())
                    }
                    _ => {
                        Err(ValidationError::MiscValidationError(insn_id, "GuardAnyBitSet/GuardNoBitsSet can only compare RubyValue/CUInt or CInt/CUInt".to_string()))
                    }
                }
            }
            Insn::GuardNotNull { val, .. } => self.assert_subtype(insn_id, val, types::CPtr),
            Insn::GuardMethodEntry { val, .. } => self.assert_subtype(insn_id, val, types::RubyValue),
            Insn::GuardLess { left, right, .. }
            | Insn::GuardGreaterEq { left, right, .. } => {
                self.assert_subtype(insn_id, left, types::CInt64)?;
                self.assert_subtype(insn_id, right, types::CInt64)
            },
            Insn::StringCoderange { string, cached } => {
                self.assert_subtype(insn_id, string, types::String)?;
                self.assert_subtype(insn_id, cached, types::CInt64)
            },
            Insn::StringGetbyte { string, index } => {
                self.assert_subtype(insn_id, string, types::String)?;
                self.assert_subtype(insn_id, index, types::CInt64)
            },
            Insn::StringByteslice { string, beg, len, .. } => {
                self.assert_subtype(insn_id, string, types::String)?;
                self.assert_subtype(insn_id, beg, types::Fixnum)?;
                self.assert_subtype(insn_id, len, types::Fixnum)
            },
            Insn::StringArefFixnum { string, index, .. }
            | Insn::StringArefOrd { string, index, .. } => {
                self.assert_subtype(insn_id, string, types::String)?;
                self.assert_subtype(insn_id, index, types::Fixnum)
            },
            Insn::StringSetbyteFixnum { string, index, value } => {
                self.assert_subtype(insn_id, string, types::String)?;
                self.assert_subtype(insn_id, index, types::CInt64)?;
                self.assert_subtype(insn_id, value, types::Fixnum)
            }
            Insn::LoadFixnum { ptr, .. } => {
                self.assert_subtype(insn_id, ptr, types::CPtr)
            },
            Insn::IsA { val, class } => {
                self.assert_subtype(insn_id, val, types::BasicObject)?;
                self.assert_subtype(insn_id, class, types::Class.union(types::Module))
            }
            Insn::IsInstanceOf { val, class } => {
                self.assert_subtype(insn_id, val, types::BasicObject)?;
                self.assert_subtype(insn_id, class, types::Class)
            }
            Insn::RefineType { .. } => Ok(()),
            Insn::CondBranchHasType(ref insn) => self.assert_subtype(insn_id, insn.val, types::BasicObject),
            Insn::CondBranchTest { val, .. } => self.assert_subtype(insn_id, val, types::BasicObject),
            Insn::CondBranchFixnumCmp(ref insn) => {
                self.assert_subtype(insn_id, insn.left, types::Fixnum)?;
                self.assert_subtype(insn_id, insn.right, types::Fixnum)
            }
            Insn::IsBlockParamModified { flags } => self.assert_subtype(insn_id, flags, types::CUInt64),
            // Frame instructions have no output to validate; their operands
            // are validated by the recv+args group (PushLightweightFrame)
            // or the state-only group (PopLightweightFrame).
            Insn::PopInlineFrame { .. } => Ok(()),
        }
    }

    /// Check that insn types match the expected types for each instruction.
    fn validate_types(&self) -> Result<(), ValidationError> {
        for block_id in self.reverse_post_order() {
            for &insn_id in &self.blocks[block_id].insns {
                self.validate_insn_type(insn_id)?;
            }
        }
        Ok(())
    }

    /// Run all validation passes we have.
    pub fn validate(&self) -> Result<(), ValidationError> {
        self.validate_block_terminators_and_jumps()?;
        self.validate_reducible()?;
        self.validate_definite_assignment()?;
        self.validate_insn_uniqueness()?;
        self.validate_types()?;
        Ok(())
    }

    /// Dispatch an ivar access to profiled shapes. Callbacks generate the optimized access and
    /// generic fallback, optionally returning a value to pass through the join block.
    /// Only a monomorphic guard side-exits on a shape miss, and only when `allow_exit` is true. A
    /// shape chain's miss takes the generic fallback, counted by `chain_miss_counter` when exits
    /// are allowed and by `fallback_counter` otherwise.
    fn dispatch_ivar<T: Copy>(
        &mut self,
        profiles: &[T],
        mut block: BlockId,
        insn_idx: u32,
        self_param: InsnId,
        exit_id: InsnId,
        allow_exit: bool,
        no_profile_reason: SideExitReason,
        fallback_counter: Counter,
        chain_miss_counter: Counter,
        has_result: bool,
        profile_shape: impl Fn(T) -> ShapeId,
        mut emit_optimized: impl FnMut(&mut Function, BlockId, T) -> Option<InsnId>,
        mut emit_fallback: impl FnMut(&mut Function, BlockId) -> Option<InsnId>,
    ) -> Option<(BlockId, Option<InsnId>)> {
        // 0 profiles: Generate a recompile exit or a fallback. No need for new HIR blocks.
        if profiles.is_empty() {
            if !allow_exit {
                self.count(block, fallback_counter);
                let result = emit_fallback(self, block);
                assert_eq!(has_result, result.is_some());
                return Some((block, result));
            } else {
                self.push_insn(block, Insn::SideExit { state: exit_id, reason: Box::new(no_profile_reason), recompile: Some(Recompile) });
                return None;
            }
        }
        // 1 profile: Generate a monomorphic ivar access with a guard if allowed by policy. No need for new HIR blocks.
        if profiles.len() == 1 && allow_exit {
            let actual = self.load_shape(block, self_param);
            self.guard_shape(block, actual, profile_shape(profiles[0]), exit_id, Some(Recompile));
            let result = emit_optimized(self, block, profiles[0]);
            assert_eq!(has_result, result.is_some());
            return Some((block, result));
        }

        // Otherwise, make HIR blocks to handle different shapes or a fallback, and let them jump to join_block.
        let edge = |target: BlockId| BranchEdge { target, args: vec![] };
        let branch = |cond: InsnId, if_true: BlockId, if_false: BlockId| Insn::CondBranch { val: cond, if_true: edge(if_true), if_false: edge(if_false) };
        let result_edge = |target: BlockId, result: Option<InsnId>| {
            assert_eq!(has_result, result.is_some());
            BranchEdge { target, args: result.into_iter().collect() }
        };
        let actual = self.load_shape(block, self_param);
        let last_shape_index = profiles.len() - 1;
        let join_block = self.new_block(insn_idx);
        let result = has_result.then(|| self.push_insn(join_block, Insn::Param));
        for (i, &profile) in profiles.iter().enumerate() {
            let optimized_block = self.new_block(insn_idx);
            if i == last_shape_index {
                // The last arm falls through to a cold block that does the access generically
                // instead of side-exiting, even if the policy allows exits. A receiver that
                // misses every arm of a shape chain is not news the profiler can act on: the
                // site is already known to be shape-polymorphic, so recompiling would rebuild
                // the same chain out of the same buckets and exit again on the next miss.
                let expected = self.push_insn(block, Insn::Const { val: Const::CShape(profile_shape(profile)) });
                let matches = self.push_insn(block, Insn::IsBitEqual { left: actual, right: expected });
                let fallback_block = self.new_block(insn_idx);
                self.push_insn(block, branch(matches, optimized_block, fallback_block));
                self.count(fallback_block, if allow_exit { chain_miss_counter } else { fallback_counter });
                let fallback_result = emit_fallback(self, fallback_block);
                self.push_insn(fallback_block, Insn::Jump(result_edge(join_block, fallback_result)));
            } else {
                // If this is not the last profiled shape, let the guard jump to the next block.
                let expected = self.push_insn(block, Insn::Const { val: Const::CShape(profile_shape(profile)) });
                let matches = self.push_insn(block, Insn::IsBitEqual { left: actual, right: expected });
                let next_block = self.new_block(insn_idx);
                self.push_insn(block, branch(matches, optimized_block, next_block));
                block = next_block;
            }
            let optimized_result = emit_optimized(self, optimized_block, profile);
            self.push_insn(optimized_block, Insn::Jump(result_edge(join_block, optimized_result)));
        }
        Some((join_block, result))
    }

    /// Return Some(InsnId) if we generated any code to load an ivar and None if we only generated
    /// an unconditional SideExit (in which case we should end the block).
    fn dispatch_getivar(
        &mut self,
        profiled_types: &[ProfiledType],
        block: BlockId,
        insn_idx: u32,
        self_param: InsnId,
        id: ID,
        ic: *const iseq_inline_iv_cache_entry,
        exit_id: InsnId,
        allow_exit: bool,
        fallback_counter: Counter,
    ) -> Option<(BlockId, InsnId)> {
        let (block, result) = self.dispatch_ivar(
            profiled_types,
            block,
            insn_idx,
            self_param,
            exit_id,
            allow_exit,
            SideExitReason::NoProfileGetIvar,
            fallback_counter,
            Counter::getivar_fallback_shape_chain_miss,
            true,
            |profiled_type| profiled_type.shape(),
            |fun, block, profiled_type| Some(
                if fun.assume_ivar_read_ractor_independent(block, profiled_type.shape(), exit_id) {
                    fun.load_ivar(block, self_param, profiled_type, id)
                } else {
                    fun.count(block, Counter::getivar_fallback_multi_ractor);
                    fun.push_insn(block, Insn::GetIvar { self_val: self_param, id, ic, state: exit_id })
                }
            ),
            |fun, block| Some(fun.push_insn(block, Insn::GetIvar { self_val: self_param, id, ic, state: exit_id })),
        )?;
        Some((block, result.unwrap()))
    }

    /// Return Some(BlockId) if we generated a setivar or None if we only generated an
    /// unconditional SideExit (in which case we should end the block).
    fn dispatch_setivar(
        &mut self,
        specs: &[SetIvarSpec],
        unoptimized_reason: Option<Counter>,
        block: BlockId,
        insn_idx: u32,
        self_param: InsnId,
        id: ID,
        ic: *const iseq_inline_iv_cache_entry,
        val: InsnId,
        exit_id: InsnId,
        allow_exit: bool,
        fallback_counter: Counter,
    ) -> Option<BlockId> {
        if specs.is_empty() {
            if let Some(counter) = unoptimized_reason {
                self.count(block, counter);
                self.push_insn(block, Insn::SetIvar { self_val: self_param, id, ic, val, state: exit_id });
                return Some(block);
            }
        }
        let (block, result) = self.dispatch_ivar(
            specs,
            block,
            insn_idx,
            self_param,
            exit_id,
            allow_exit,
            SideExitReason::NoProfileSetIvar,
            fallback_counter,
            Counter::setivar_fallback_shape_chain_miss,
            false,
            |spec| spec.profiled_type.shape(),
            |fun, block, spec| {
                fun.emit_optimized_setivar(block, self_param, id, val, spec);
                None
            },
            |fun, block| {
                fun.push_insn(block, Insn::SetIvar { self_val: self_param, id, ic, val, state: exit_id });
                None
            },
        )?;
        assert!(result.is_none());
        Some(block)
    }
}

impl<'a> std::fmt::Display for FunctionPrinter<'a> {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        let fun = &self.fun;
        // In tests, there may not be an iseq to get location from.
        let iseq_name = if fun.iseq.is_null() {
            String::from("<manual>")
        } else {
            iseq_get_location(fun.iseq, 0)
        };

        // In tests, strip the line number for builtin ISEQs to make tests stable across line changes
        let iseq_name = if cfg!(test) && iseq_name.contains("@<internal:") {
            iseq_name[..iseq_name.rfind(':').unwrap()].to_string()
        } else {
            iseq_name
        };
        writeln!(f, "fn {iseq_name}:")?;
        for block_id in fun.reverse_post_order() {
            if !self.display_snapshot_and_tp_patchpoints && block_id == fun.entries_block {
                // Unless we're doing --zjit-dump-hir=all, skip the entries superblock -- it's an
                // internal CFG artifact
                continue;
            }
            write!(f, "{block_id}(")?;
            if !fun.blocks[block_id].params.is_empty() {
                let mut sep = "";
                for param in &fun.blocks[block_id].params {
                    write!(f, "{sep}{param}")?;
                    let insn_type = fun.type_of(*param);
                    if !insn_type.is_subtype(types::Empty) {
                        write!(f, ":{}", insn_type.print(&self.ptr_map))?;
                    }
                    sep = ", ";
                }
            }
            writeln!(f, "):")?;
            for insn_id in &fun.blocks[block_id].insns {
                let insn = fun.find(*insn_id);
                if !self.display_snapshot_and_tp_patchpoints &&
                    matches!(insn, Insn::Snapshot {..} | Insn::PatchPoint { invariant: Invariant::NoTracePoint, .. }) {
                    continue;
                }
                write!(f, "  ")?;
                if insn.has_output() {
                    let insn_type = fun.type_of(*insn_id);
                    if insn_type.is_subtype(types::Empty) {
                        write!(f, "{insn_id} = ")?;
                    } else {
                        write!(f, "{insn_id}:{} = ", insn_type.print(&self.ptr_map))?;
                    }
                }
                writeln!(f, "{}", insn.print(&self.ptr_map, Some(self)))?;
            }
        }
        Ok(())
    }
}

/// Whether we have to assume `iseq`'s EP is shared with other frames, either because it starts
/// out escaped or because it has escaped at some point. Locals of such a frame live in EP memory
/// rather than only in HIR values.
fn iseq_ep_escaped(iseq: IseqPtr) -> bool {
    iseq_ep_starts_escaped(iseq) || iseq_seen_ep_escape(iseq)
}

/// Put the locals that `blockiseq` can access into frame memory before a with-block call, and
/// return the `Snapshot` that call should use as its deopt state. `exit_id` is returned unchanged
/// when there is nothing to spill, including when `blockiseq` is null (no literal block).
fn spill_locals_for_block(
    fun: &mut Function,
    profiles: &mut ProfileOracle,
    block: BlockId,
    blockiseq: IseqPtr,
    exit_state: &FrameState,
    exit_id: InsnId,
    ep_escaped: bool,
) -> InsnId {
    // Local variables of `iseq` that the block `blockiseq` (or any iseq nested within
    // the block) syntactically read or write.
    fn block_accessed_local_set(iseq: IseqPtr, blockiseq: IseqPtr, num_locals: usize, ep_escaped: bool) -> LocalSet {
        let mut accessed = LocalSet::with_capacity(num_locals);
        if ep_escaped {
            accessed.insert_all();
            return accessed;
        }
        let outer_variables = unsafe { blockiseq.outer_variables() };
        for local_idx in 0..num_locals {
            let id = unsafe { rb_zjit_local_id(iseq, local_idx.try_into().unwrap()) };
            if outer_variables.local_access(id).is_some() {
                accessed.insert(local_idx);
            }
        }
        accessed
    }

    if blockiseq.is_null() {
        return exit_id;
    }
    let spilled = block_accessed_local_set(exit_state.iseq, blockiseq, exit_state.locals.len(), ep_escaped);
    if let Some(snapshot) = fun.spill_locals(block, exit_state, spilled, ep_escaped) {
        // Profiles are keyed by `Snapshot`, and only `exit_id` gets entries from `profile_stack()`.
        // Copy them over so the call can still specialize on its profiled receiver and arguments.
        profiles.copy_entries(exit_id, snapshot);
        snapshot
    } else {
        exit_id
    }
}

#[derive(Debug, Clone)]
pub struct FrameState {
    pub iseq: IseqPtr,
    insn_idx: YarvInsnIdx,
    // Ruby bytecode instruction pointer
    pub pc: *const VALUE,

    stack: Vec<InsnId>,

    /// Values for local variables in `rb_iseq_constant_body::local_table` order.
    locals: Vec<InsnId>,
    /// The subset of locals that are already in frame memory prior to a safepoint, established by
    /// [`Function::spill_locals`]. Predominantly used for with-block sends for locals
    /// syntactically accessed within the block.
    spilled_locals: LocalSet,

    /// `InsnId` of the caller's post-send `Snapshot` for inlined frames; `None`
    /// for non-inlined frames. Stored as an instruction reference rather than
    /// an owned `FrameState` so that value remapping in the caller's `Snapshot`
    /// propagates here automatically, and so the caller's state has a single
    /// source of truth in the IR.
    caller: Option<InsnId>,

    /// Inlining nesting depth of this frame. The top-level (non-inlined) frame
    /// is depth 0; each level of inlining increments it by one. Codegen uses
    /// this to pick a distinct JITFrame slot per active inlined frame so that
    /// `cfp->jit_return` values do not alias across the shared native stack frame.
    /// This value's upper bound is twice the `inline_max_iterations` value. See [InlineDepth].
    pub depth: InlineDepth,
}

impl FrameState {
    /// Get the YARV instruction index for the current instruction
    pub fn insn_idx(&self) -> YarvInsnIdx {
        self.insn_idx
    }

    /// Return itself without stack. Used by leaf calls with GC to reset SP to the base pointer.
    pub fn without_stack(&self) -> Self {
        let mut state = self.clone();
        state.stack.clear();
        state
    }

    /// Return itself with a truncated stack.
    pub fn with_stack_size(&self, stack_size: usize) -> Self {
        let mut state = self.clone();
        state.stack.truncate(stack_size);
        state
    }

    /// Return itself with send args replaced. Used when kwargs are reordered/synthesized for callee.
    /// `original_argc` is the number of args originally on the stack (before processing).
    fn with_replaced_args(&self, new_args: &[InsnId], original_argc: usize) -> Self {
        let mut state = self.clone();
        let args_start = state.stack.len() - original_argc;
        state.stack.truncate(args_start);
        state.stack.extend_from_slice(new_args);
        state
    }

    fn replace(&mut self, old: InsnId, new: InsnId) {
        for slot in &mut self.stack {
            if *slot == old {
                *slot = new;
            }
        }
        for slot in &mut self.locals {
            if *slot == old {
                *slot = new;
            }
        }
    }
}

/// Print adaptor for [`FrameState`]. See [`PtrPrintMap`].
pub struct FrameStatePrinter<'a> {
    inner: &'a FrameState,
    ptr_map: &'a PtrPrintMap,
}

impl FrameState {
    fn new(iseq: IseqPtr) -> FrameState {
        FrameState { iseq, pc: std::ptr::null::<VALUE>(), insn_idx: 0, stack: vec![], locals: vec![], caller: None, depth: 0, spilled_locals: LocalSet::with_capacity(0) }
    }

    /// Construct a `FrameState` for an inlined callee. `caller` is the `InsnId`
    /// of the caller's post-send `Snapshot`; `depth` is this frame's inlining depth.
    fn inlined(iseq: IseqPtr, caller: InsnId, depth: InlineDepth) -> FrameState {
        FrameState { caller: Some(caller), depth, ..FrameState::new(iseq) }
    }

    /// Get the number of stack operands
    pub fn stack_size(&self) -> usize {
        self.stack.len()
    }

    /// Iterate over all stack slots
    pub fn stack(&self) -> Iter<'_, InsnId> {
        self.stack.iter()
    }

    pub fn caller(&self) -> Option<InsnId> {
        self.caller
    }

    /// Iterate over all local variables
    pub fn locals(&self) -> Iter<'_, InsnId> {
        self.locals.iter()
    }

    pub fn spilled_locals(&self) -> &LocalSet {
        &self.spilled_locals
    }

    /// Push a stack operand
    fn stack_push(&mut self, opnd: InsnId) {
        self.stack.push(opnd);
    }

    /// Pop a stack operand
    fn stack_pop(&mut self) -> Result<InsnId, ParseError> {
        self.stack.pop().ok_or_else(|| ParseError::StackUnderflow(self.insn_idx))
    }

    fn stack_pop_n(&mut self, count: usize) -> Result<Vec<InsnId>, ParseError> {
        // Check if we have enough values on the stack
        let stack_len = self.stack.len();
        if stack_len < count {
            return Err(ParseError::StackUnderflow(self.insn_idx));
        }

        Ok(self.stack.split_off(stack_len - count))
    }

    /// Get a stack-top operand
    fn stack_top(&self) -> Result<InsnId, ParseError> {
        self.stack.last().ok_or_else(|| ParseError::StackUnderflow(self.insn_idx)).copied()
    }

    /// Set a stack operand at idx
    fn stack_setn(&mut self, idx: usize, opnd: InsnId) {
        let idx = self.stack.len() - idx - 1;
        self.stack[idx] = opnd;
    }

    /// Get a stack operand at idx
    fn stack_topn(&self, idx: usize) -> Result<InsnId, ParseError> {
        let Some(idx) = self.stack.len().checked_sub(idx + 1) else {
            return Err(ParseError::StackUnderflow(self.insn_idx));
        };
        self.stack.get(idx).ok_or_else(|| ParseError::StackUnderflow(self.insn_idx)).copied()
    }

    fn setlocal(&mut self, ep_offset: u32, opnd: InsnId) {
        let idx = ep_offset_to_local_idx(self.iseq, ep_offset);
        self.locals[idx] = opnd;
    }

    fn getlocal(&mut self, ep_offset: u32) -> InsnId {
        let idx = ep_offset_to_local_idx(self.iseq, ep_offset);
        self.locals[idx]
    }

    fn as_args(&self, self_param: InsnId) -> Vec<InsnId> {
        // We're currently passing around the self parameter as a basic block
        // argument because the register allocator uses a fixed register based
        // on the basic block argument index, which would cause a conflict if
        // we reuse an argument from another basic block.
        // TODO: Modify the register allocator to allow reusing an argument
        // of another basic block.
        let mut args = vec![self_param];
        args.extend(self.locals.iter().chain(self.stack.iter()).copied());
        args
    }

    /// Get the opcode for the current instruction
    pub fn get_opcode(&self) -> i32 {
        unsafe { rb_iseq_opcode_at_pc(self.iseq, self.pc) }
    }

    pub fn print<'a>(&'a self, ptr_map: &'a PtrPrintMap) -> FrameStatePrinter<'a> {
        FrameStatePrinter { inner: self, ptr_map }
    }
}

impl Display for FrameStatePrinter<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        let inner = self.inner;
        write!(f, "FrameState {{ pc: {:?}, stack: ", self.ptr_map.map_ptr(inner.pc))?;
        write_vec(f, &inner.stack)?;
        write!(f, ", locals: [")?;
        for (idx, local) in inner.locals.iter().enumerate() {
            let name: ID = unsafe { rb_zjit_local_id(inner.iseq, idx.try_into().unwrap()) };
            let name = name.contents_lossy();
            if idx > 0 { write!(f, ", ")?; }
            write!(f, "{name}={local}")?;
        }
        write!(f, "]")?;
        if let Some(caller) = inner.caller {
            write!(f, ", caller: {caller}")?;
        }
        write!(f, " }}")
    }
}

/// Return true if a `throw` in an inlined block, with `throw_state` and `epc` just past it, can
/// become a jump or a Return when the block has [InlinedBlockThrowTargets] for its tag.
/// Unwinding the block frame must not run an ensure clause.
fn block_throw_unwinds(iseq: IseqPtr, throw_state: u32, epc: u32) -> bool {
    throw_state & VM_THROW_NO_ESCAPE_FLAG == 0
        && !unsafe { rb_zjit_iseq_ensure_covers_p(iseq, epc) }
}

/// Return true if `pred` is true for a `throw` in `iseq`, given its throw state and the index just past it
fn iseq_any_throw(iseq: IseqPtr, pred: impl Fn(u32, u32) -> bool) -> bool {
    let encoded_size = unsafe { rb_iseq_encoded_size(iseq) };
    let mut insn_idx: u32 = 0;
    while insn_idx < encoded_size {
        let pc = unsafe { rb_iseq_pc_at_idx(iseq, insn_idx) };
        let opcode = unsafe { rb_iseq_bare_opcode_at_pc(iseq, pc) } as u32;
        let next_idx = insn_idx + insn_len(opcode as usize);
        if opcode == YARVINSN_throw && pred(get_arg(pc, 0).as_u32(), next_idx) {
            return true;
        }
        insn_idx = next_idx;
    }
    false
}

/// Get YARV instruction argument
fn get_arg(pc: *const VALUE, arg_idx: isize) -> VALUE {
    unsafe { *(pc.offset(arg_idx + 1)) }
}

/// Compute YARV instruction index at relative offset
fn insn_idx_at_offset(idx: u32, offset: i64) -> u32 {
    ((idx as isize) + (offset as isize)) as u32
}

struct BytecodeInfo {
    jump_targets: Vec<u32>,
    /// Index of the first non-leaf instruction, which may escape the EP
    first_ep_escape_idx: Option<u32>,
    /// Whether a branch jumps backward, which may run that instruction again before an earlier one
    has_backward_branch: bool,
}

/// Return the `(key, offset)` pairs of an `opt_case_dispatch` CDHASH, sorted by key, if
/// every key is a Fixnum. The offsets are relative to the instruction after
/// `opt_case_dispatch`. Returns None for other hashes, which keep using the `===` chain.
fn case_dispatch_fixnum_entries(cdhash: VALUE) -> Option<Vec<(VALUE, i64)>> {
    struct Entries {
        entries: Vec<(VALUE, i64)>,
        all_fixnum: bool,
    }
    unsafe extern "C" fn collect_entry(key: st_data_t, value: st_data_t, arg: st_data_t) -> c_int {
        let entries = unsafe { &mut *(arg as *mut Entries) };
        let key = VALUE(key as usize);
        if !key.fixnum_p() {
            entries.all_fixnum = false;
            return ST_STOP as c_int;
        }
        // The value is a raw (untagged) instruction offset
        entries.entries.push((key, value as i64));
        ST_CONTINUE as c_int
    }
    let mut entries = Entries { entries: vec![], all_fixnum: true };
    unsafe { rb_zjit_cdhash_foreach(cdhash, Some(collect_entry), (&mut entries as *mut Entries) as st_data_t) };
    if !entries.all_fixnum || entries.entries.is_empty() {
        return None;
    }
    entries.entries.sort_by_key(|&(key, _)| key.as_fixnum());
    Some(entries.entries)
}

fn compute_bytecode_info(iseq: *const rb_iseq_t, opt_table: &[u32]) -> BytecodeInfo {
    let iseq_size = unsafe { get_iseq_encoded_size(iseq) };
    let mut insn_idx = 0;
    let mut jump_targets: HashSet<u32> = opt_table.iter().copied().collect();
    let mut first_ep_escape_idx = None;
    let mut has_backward_branch = false;
    while insn_idx < iseq_size {
        // Get the current pc and opcode
        let pc = unsafe { rb_iseq_pc_at_idx(iseq, insn_idx) };

        // Strip any ZJIT profiling instrumentation so we read the ISEQ's
        // original opcodes, mirroring the main translation loop. We map rather
        // than mutate the ISEQ because the caller must not dictate the profiling
        // policy of a callee it inlines. Only control-flow opcodes matter here
        // and those are never instrumented, but decoding both sites identically
        // keeps them from diverging.
        //
        // try_into() call below is unfortunate. Maybe pick i32 instead of usize for opcodes.
        let opcode: u32 = unsafe { rb_zjit_insn_to_bare_insn(rb_iseq_opcode_at_pc(iseq, pc)) }
            .try_into()
            .unwrap();
        if first_ep_escape_idx.is_none() && invalidates_locals(opcode, unsafe { pc.offset(1) }) {
            first_ep_escape_idx = Some(insn_idx);
        }
        let current_idx = insn_idx;
        insn_idx += insn_len(opcode as usize);
        match opcode {
            YARVINSN_branchunless | YARVINSN_jump | YARVINSN_branchif | YARVINSN_branchnil
            | YARVINSN_branchunless_without_ints | YARVINSN_jump_without_ints | YARVINSN_branchif_without_ints | YARVINSN_branchnil_without_ints => {
                let offset = get_arg(pc, 0).as_i64();
                let target = insn_idx_at_offset(insn_idx, offset);
                has_backward_branch |= target <= current_idx;
                jump_targets.insert(target);
            }
            YARVINSN_opt_new => {
                let offset = get_arg(pc, 1).as_i64();
                jump_targets.insert(insn_idx_at_offset(insn_idx, offset));
            }
            YARVINSN_opt_case_dispatch => {
                // The when bodies are already branch targets of the === chain, but the else
                // body is reached by falling through it. Both become jump targets when the
                // dispatch is compiled to a binary search (see iseq_to_hir).
                if let Some(entries) = case_dispatch_fixnum_entries(get_arg(pc, 0)) {
                    jump_targets.insert(insn_idx_at_offset(insn_idx, get_arg(pc, 1).as_i64()));
                    for (_, offset) in entries {
                        jump_targets.insert(insn_idx_at_offset(insn_idx, offset));
                    }
                }
            }
            YARVINSN_leave | YARVINSN_opt_invokebuiltin_delegate_leave => {
                if insn_idx < iseq_size {
                    jump_targets.insert(insn_idx);
                }
            }
            _ => {}
        }
    }
    let mut result = jump_targets.into_iter().collect::<Vec<_>>();
    result.sort();
    BytecodeInfo { jump_targets: result, first_ep_escape_idx, has_backward_branch }
}

#[derive(Debug, PartialEq, Clone, Copy)]
pub enum CallType {
    Splat,
    Kwarg,
    Tailcall,
}

#[derive(Clone, Debug, PartialEq)]
pub enum ParseError {
    /// Instruction index of the YARV instruction that underflowed the stack.
    StackUnderflow(YarvInsnIdx),
    MalformedIseq(u32), // insn_idx into iseq_encoded
    Validation(ValidationError),
    NotAllowed,
    DirectiveInduced,
}

/// Return the number of locals in the current ISEQ (includes parameters)
fn num_locals(iseq: *const rb_iseq_t) -> usize {
    (unsafe { get_iseq_body_local_table_size(iseq) }).to_usize()
}

/// Number of declared keyword parameters on the callee, or zero if the
/// callee does not accept any keywords.
fn callee_kw_num(iseq: *const rb_iseq_t) -> usize {
    if unsafe { rb_get_iseq_flags_has_kw(iseq) } {
        let keyword = unsafe { rb_get_iseq_body_param_keyword(iseq) };
        if keyword.is_null() {
            0
        } else {
            unsafe { (*keyword).num as usize }
        }
    } else {
        0
    }
}

/// Local table index of the hidden `kw_bits` storage slot used by
/// `checkkeyword`, or `None` when the callee has no keyword parameters.
fn callee_kw_bits_local_idx(iseq: *const rb_iseq_t) -> Option<usize> {
    if !unsafe { rb_get_iseq_flags_has_kw(iseq) } {
        return None;
    }

    let keyword = unsafe { rb_get_iseq_body_param_keyword(iseq) };
    if keyword.is_null() {
        return None;
    }

    Some(unsafe { (*keyword).bits_start } as usize)
}

/// If we can't handle the type of send (yet), bail out.
fn unhandled_call_type(flags: u32) -> Result<(), CallType> {
    if (flags & VM_CALL_TAILCALL) != 0 { return Err(CallType::Tailcall); }
    Ok(())
}

/// If a given call to a c func uses overly complex arguments, then we won't specialize.
fn unspecializable_c_call_type(flags: u32) -> bool {
    ((flags & VM_CALL_KWARG) != 0) ||
    unspecializable_call_type(flags)
}

/// The index of the member that a StructAref or StructAset method entry reads or writes, if its
/// byte offset fits the 32-bit displacement of a memory operand.
fn struct_member_index(cme: *const rb_callable_method_entry_t) -> Option<i32> {
    let index: i32 = unsafe { get_cme_def_body_optimized_index(cme) }.try_into().ok()?;
    let native_index = (index as i64) * (SIZEOF_VALUE as i64);
    (native_index <= (i32::MAX as i64)).then_some(index)
}

/// If a given call uses overly complex arguments, then we won't specialize.
fn unspecializable_call_type(flags: u32) -> bool {
    ((flags & VM_CALL_ARGS_SPLAT) != 0) ||
    ((flags & VM_CALL_KW_SPLAT) != 0) ||
    ((flags & VM_CALL_ARGS_BLOCKARG) != 0) ||
    ((flags & VM_CALL_FORWARDING) != 0)
}

/// We have IseqPayload, which keeps track of HIR Types in the interpreter, but this is not useful
/// or correct to query from inside the optimizer. Instead, ProfileOracle maps interpreter-recorded
/// type information onto the caller Function's HIR values at each Snapshot that represents a
/// profiled bytecode instruction.
#[derive(Debug)]
struct ProfileOracle {
    /// types maps Snapshot InsnIds to profiled type information for the HIR operands visible at
    /// that Snapshot. Inlined callees are translated directly into the caller, so their profile
    /// entries are already in caller InsnId space and can be appended without remapping.
    types: HashMap<InsnId, Vec<(InsnId, TypeDistributionSummary)>>,
    /// Receiver profiles dropped from the fresh Snapshot of each arm of a polymorphic send
    /// dispatch, keyed by that Snapshot. The receiver resolves from its refined type there, but
    /// attr_reader/attr_writer specialization still wants the profiled shapes of that class.
    refined_receiver_types: HashMap<InsnId, Vec<ProfiledType>>,
}

impl ProfileOracle {
    fn new() -> Self {
        Self { types: Default::default(), refined_receiver_types: Default::default() }
    }

    /// Profiled receiver types recorded by [`Self::record_refined_receiver_types`].
    fn refined_receiver_types(&self, state: InsnId) -> &[ProfiledType] {
        self.refined_receiver_types.get(&state).map(|v| v.as_slice()).unwrap_or(&[])
    }

    /// Record the profiled receiver types of `class` for the Snapshot of a polymorphic dispatch arm.
    fn record_refined_receiver_types(&mut self, snapshot: InsnId, summary: &TypeDistributionSummary, class: Option<VALUE>) {
        let Some(class) = class else { return };
        let types: Vec<_> = summary.buckets().iter()
            .filter(|profiled_type| !profiled_type.is_empty() && profiled_type.class() == class)
            .copied()
            .collect();
        if !types.is_empty() {
            self.refined_receiver_types.insert(snapshot, types);
        }
    }

    /// Look up profile entries for a Snapshot. Returns None when no profile data was recorded for
    /// the bytecode instruction represented by that Snapshot.
    fn get(&self, state: InsnId) -> Option<&[(InsnId, TypeDistributionSummary)]> {
        self.types.get(&state).map(|v| v.as_slice())
    }

    /// Map the interpreter-recorded types of the stack onto the HIR operands on our compile-time virtual stack.
    fn profile_stack(&mut self, snapshot: InsnId, state: &FrameState) {
        let iseq_insn_idx = state.insn_idx;
        let payload = get_or_create_iseq_payload(state.iseq);
        let Some(operand_types) = payload.profile.get_operand_types(iseq_insn_idx) else { return };
        let entry = self.types.entry(snapshot).or_default();
        // operand_types is always going to be <= stack size (otherwise it would have an underflow
        // at run-time) so use that to drive iteration.
        for (idx, insn_type_distribution) in operand_types.iter().rev().enumerate() {
            let insn = state.stack_topn(idx).expect("Unexpected stack underflow in profiling");
            entry.push((insn, TypeDistributionSummary::new(insn_type_distribution)))
        }
    }

    /// Map the interpreter-recorded types of self onto the HIR self
    fn profile_self(&mut self, snapshot: InsnId, state: &FrameState, self_param: InsnId) {
        let iseq_insn_idx = state.insn_idx;
        let payload = get_or_create_iseq_payload(state.iseq);
        let Some(operand_types) = payload.profile.get_operand_types(iseq_insn_idx) else { return };
        let entry = self.types.entry(snapshot).or_default();
        if operand_types.is_empty() {
           return;
        }
        let self_type_distribution = &operand_types[0];
        entry.push((self_param, TypeDistributionSummary::new(self_type_distribution)))
    }

    /// Append profile entries produced while translating an inlined callee. The callee was added
    /// directly to the caller Function, so Snapshot and operand InsnIds already refer to caller
    /// storage.
    fn append(&mut self, callee: &ProfileOracle) {
        for (snapshot, entries) in &callee.types {
            self.types.entry(*snapshot).or_default().extend(entries.iter().cloned());
        }
        for (snapshot, types) in &callee.refined_receiver_types {
            self.refined_receiver_types.entry(*snapshot).or_default().extend(types.iter().copied());
        }
    }

    /// Copy every profile entry recorded for the `src` Snapshot to the `dst` Snapshot. Used when
    /// an instruction gets a fresh Snapshot for reasons unrelated to profiling, e.g. to carry a
    /// spilled-local set (see `spill_locals_for_block`).
    fn copy_entries(&mut self, src: InsnId, dst: InsnId) {
        let Some(entries) = self.types.get(&src).cloned() else { return };
        self.types.entry(dst).or_default().extend(entries);
    }

    /// Copy the profile entries recorded for the `src` Snapshot to the `dst` Snapshot, excluding
    /// entries for `exclude` (chased through guards). Used by polymorphic dispatch, where each
    /// refined arm gets a fresh Snapshot: the receiver must resolve from its refined type rather
    /// than the polymorphic profile, but the other operands' profiles should remain visible so
    /// argument-profile-dependent specializations (e.g. Array#[]) still apply.
    fn copy_entries_except(&mut self, src: InsnId, dst: InsnId, exclude: InsnId, fun: &Function) {
        let Some(entries) = self.types.get(&src) else { return };
        let exclude = fun.chase_insn(exclude);
        let filtered: Vec<_> = entries.iter()
            .filter(|(insn, _)| fun.chase_insn(*insn) != exclude)
            .cloned()
            .collect();
        if !filtered.is_empty() {
            self.types.insert(dst, filtered);
        }
    }

    /// Record `summary` as the profile of `insn` at the `snapshot` Snapshot.
    fn add_entry(&mut self, snapshot: InsnId, insn: InsnId, summary: TypeDistributionSummary) {
        self.types.entry(snapshot).or_default().push((insn, summary));
    }
}

/// The HIR builder splits polymorphic dispatch by receiver Type. Then, in type_specialize, we
/// optimize each (now Type-monomorphic) branch.
///
/// * class C branch
/// * String branch
///
/// This is fine for method sends, which only need the class (+ heap/immediate representation), but
/// for attr_reader, which is a method for reading ivars, we also need the shape. Even though
/// overall the shape is polymorphic, it might be monomorphic per branch. That is, we might only
/// see one C shape and one String shape. Therefore, we also return the `buckets` and use those to
/// rewrite profile information.
///
/// This lets us fully optimize even polymorphic attr_reader.
fn polymorphic_arms(summary: &TypeDistributionSummary) -> Vec<(Type, Vec<ProfiledType>)> {
    let mut arms: Vec<(Type, Vec<ProfiledType>)> = Vec::with_capacity(summary.buckets().len());
    for &profiled_type in summary.buckets() {
        if profiled_type.is_empty() { break; }
        let expected = Type::from_profiled_type(profiled_type);
        match arms.iter_mut().find(|(ty, _)| ty.bit_equal(expected)) {
            Some((_, buckets)) => buckets.push(profiled_type),
            None => arms.push((expected, vec![profiled_type])),
        }
    }
    arms
}

fn invalidates_locals(opcode: u32, operands: *const VALUE) -> bool {
    match opcode {
        // Control-flow is non-leaf in the interpreter because it can execute arbitrary code on
        // interrupt. But in the JIT, we side-exit if there is a pending interrupt.
        YARVINSN_jump
        | YARVINSN_branchunless
        | YARVINSN_branchif
        | YARVINSN_branchnil
        | YARVINSN_jump_without_ints
        | YARVINSN_branchunless_without_ints
        | YARVINSN_branchif_without_ints
        | YARVINSN_branchnil_without_ints
        | YARVINSN_leave => false,
        // TODO(max): Read the invokebuiltin target from operands and determine if it's leaf
        _ => unsafe { !rb_zjit_insn_leaf(opcode as i32, operands) }
    }
}

/// The index of the self parameter in the HIR function
pub const SELF_PARAM_IDX: usize = 0;

/// Controls how an ISEQ's bytecode is added to HIR.
#[derive(Clone, Copy)]
enum AddIseqMode {
    Standalone,
    /// Compile the ISEQ for a frame that the interpreter resumes at `insn_idx` with `stack_size`
    /// values on its operand stack. See [`iseq_to_hir_resume`].
    Resume { insn_idx: u16, stack_size: u8 },
    Inlined {
        return_block: BlockId,
        /// The caller's post-send `Snapshot`. Allows side-exits to restore the outer frame.
        caller: InsnId,
        /// Inlining depth of every frame emitted for the callee.
        depth: InlineDepth,
        /// The JIT entry index selected by the call site's argument count.
        jit_entry_idx: usize,
        /// The block the caller passed to this frame, if any.
        block: Option<BlockHandler>,
        /// For an inlined block, where `break` and non-local `return` can go.
        throw_targets: Option<InlinedBlockThrowTargets>,
    },
}

/// Result of populating a Function with HIR for an ISEQ.
struct AddIseqResult {
    /// The callee body entry block where the inlined callee body begins
    /// executing, populated only in inlined mode.
    ///
    /// `add_iseq_to_hir` slices the opt table to begin at the entry the call
    /// site's argument count selects. This is that entry's block.
    /// The value is `None` in standalone mode, as standalone has no single body entry
    /// block and wires its JIT entry blocks through `fun.jit_entry_blocks` instead.
    body_entry_block: Option<BlockId>,
    /// Profile oracle populated during compilation. The caller decides whether
    /// to assign it to `fun.profiles` (top-level) or append it to an existing
    /// oracle (inliner).
    profiles: ProfileOracle,
}

/// Compile ISEQ into High-level IR
pub fn iseq_to_hir(iseq: *const rb_iseq_t) -> Result<Function, ParseError> {
    iseq_to_hir_with_mode(iseq, AddIseqMode::Standalone)
}

/// Compile an ISEQ into High-level IR whose only entry resumes an existing frame at `insn_idx`
/// with `stack_size` values on its operand stack, e.g. the continuation of a frame whose JIT
/// code was unwound by an exception or a non-local exit. Every local and stack slot is loaded
/// from the frame.
pub fn iseq_to_hir_resume(iseq: IseqPtr, insn_idx: u16, stack_size: u8) -> Result<Function, ParseError> {
    iseq_to_hir_with_mode(iseq, AddIseqMode::Resume { insn_idx, stack_size })
}

fn iseq_to_hir_with_mode(iseq: IseqPtr, mode: AddIseqMode) -> Result<Function, ParseError> {
    if !ZJITState::can_compile_iseq(iseq) {
        return Err(ParseError::NotAllowed);
    }
    let payload = get_or_create_iseq_payload(iseq);
    let mut fun = Function::new(iseq);
    fun.was_invalidated_for_singleton_class_creation = payload.was_invalidated_for_singleton_class_creation;
    fun.self_is_heap_object = payload.self_is_heap_object;

    let result = add_iseq_to_hir(&mut fun, iseq, mode)?;
    fun.profiles = Some(result.profiles);

    if let Err(err) = crate::stats::trace_compile_phase("validate", || fun.validate()) {
        debug!("ZJIT: {err:?}: Initial HIR:\n{}", FunctionPrinter::without_snapshot(&fun));
        return Err(ParseError::Validation(err));
    }
    Ok(fun)
}

/// Populate `fun` with HIR translated from `iseq`. Used both for top-level
/// compilation (`iseq_to_hir`) and for inlining an ISEQ directly into a caller
/// (the method inliner).
///
/// When `mode` is `AddIseqMode::Standalone`, generate the interpreter entry
/// block and, for ISEQs that can be entered by JIT-to-JIT calls, a JIT entry
/// block for each opt-table entry, push the JIT entry
/// blocks onto `fun.jit_entry_blocks`, and run the post-translation passes
/// (`seal_entries`, `set_param_types`, `infer_types`) before returning. When
/// `mode` is `AddIseqMode::Inlined`, only the body blocks are produced and the
/// post-translation passes are skipped; the caller is expected to run them once
/// translation of all constituent ISEQs is complete.
///
/// In inlined mode, `YARVINSN_leave` emits a `Jump(return_block, [retval])`
/// instead of `Insn::Return { val }`. The inliner uses this to wire the
/// callee's return paths directly to a continuation block in the caller,
/// avoiding a second rewrite pass.
fn add_iseq_to_hir(
    fun: &mut Function,
    iseq: *const rb_iseq_t,
    mode: AddIseqMode,
) -> Result<AddIseqResult, ParseError> {
    let payload = get_or_create_iseq_payload(iseq);
    // An ISEQ that is bound to a cref again may run with another cref than the recorded one
    let cref = payload.cref.filter(|_| !unsafe { rb_zjit_iseq_cref_rebound_p(iseq) });
    let mut profiles = ProfileOracle::new();

    // Build the initial FrameState for a block being translated. In inlined
    // mode it carries the caller's post-send Snapshot and this frame's depth;
    // because every Snapshot emitted for the callee is cloned from one of these
    // initial states, those values propagate to the whole inlined body without a
    // separate rewrite pass.
    fn new_frame_state(mode: AddIseqMode, iseq: IseqPtr) -> FrameState {
        match mode {
            AddIseqMode::Inlined { caller, depth, .. } => FrameState::inlined(iseq, caller, depth),
            AddIseqMode::Standalone | AddIseqMode::Resume { .. } => FrameState::new(iseq),
        }
    }

    // Compute a map of PC->Block by finding jump targets.
    //
    // Standalone compilation translates every opt-table entry because each is a
    // reachable JIT-to-JIT entrypoint. The inliner, by contrast, enters at a
    // single entry fixed by the call site's argument count. So, the entries before
    // it would run default-init code for optionals the caller already supplied.
    // Those entries are known to be unreachable so slicing them off here avoids
    // translating prologue blocks that would only be discarded later, rather
    // than emitting them and relying on a downstream pass to prune the dead CFG.
    let jit_entry_insns = match mode {
        // A resumed frame is entered only at the resume PC.
        AddIseqMode::Resume { insn_idx, .. } => vec![u32::from(insn_idx)],
        AddIseqMode::Standalone | AddIseqMode::Inlined { .. } => {
            let jit_entry_start = match mode {
                AddIseqMode::Inlined { jit_entry_idx, .. } => jit_entry_idx,
                _ => 0,
            };
            unsafe { iseq.params() }.opt_table_slice()
                .get(jit_entry_start..)
                .expect("JIT entry index must be within the callee opt table")
                .iter().copied().map(VALUE::as_u32).collect::<Vec<_>>()
        }
    };
    // Check if the EP is escaped for the ISEQ from the beginning. We give up
    // optimizing locals in that case because they're shared with other frames.
    let ep_starts_escaped = iseq_ep_starts_escaped(iseq);
    // Check if the EP has been escaped at some point in the ISEQ. If it has, then we assume that
    // its EP is shared with other frames.
    let seen_ep_escape = iseq_seen_ep_escape(iseq);
    let ep_escaped = ep_starts_escaped || seen_ep_escape;

    let BytecodeInfo { jump_targets, first_ep_escape_idx, has_backward_branch } = compute_bytecode_info(iseq, &jit_entry_insns);

    let compile_jit_entries = matches!(mode, AddIseqMode::Standalone) && iseq_supports_jit_entry(iseq);

    // Make all empty basic blocks. The ordering of the BBs matters for getting fallthrough jumps
    // in good places, but it's not necessary for correctness. TODO: Higher quality scheduling during lowering.
    let mut insn_idx_to_block = HashMap::default();
    // Materialize a block at each opt-table entry PC, placing each right after
    // its JIT-to-JIT entry block so fallthrough jumps land in good places.
    // Standalone mode emits a real JIT entry block per entry. Inlined mode emits
    // none here; only `body_entry_block` (the first sliced entry) is the inlined
    // body's entry, and the rest are default-init body blocks reached by
    // fallthrough.
    for insn_idx in jit_entry_insns.iter().copied() {
        if compile_jit_entries {
            let jit_entry_block = fun.new_block(insn_idx);
            fun.jit_entry_blocks.push(jit_entry_block);
        }
        insn_idx_to_block.entry(insn_idx).or_insert_with(|| fun.new_block(insn_idx));
    }
    // Make blocks for the rest of the jump targets
    for insn_idx in jump_targets {
        insn_idx_to_block.entry(insn_idx).or_insert_with(|| fun.new_block(insn_idx));
    }
    // Done, drop `mut`.
    let insn_idx_to_block = insn_idx_to_block;

    // The callee body entry block where the inlined callee body begins
    // executing. `jit_entry_insns` starts at the entry the call site selected
    // (since `opt_table_slice` was sliced above), so its first element is that entry.
    // Any later entries are the default-init blocks for the remaining unfilled
    // optionals, reached from this one by fallthrough rather than targeted directly.
    // Standalone compilation has no single body entry block, so it produces none.
    let body_entry_block = match mode {
        AddIseqMode::Standalone | AddIseqMode::Resume { .. } => None,
        AddIseqMode::Inlined { .. } => Some(insn_idx_to_block[&jit_entry_insns[0]]),
    };

    let resume_entry_state = if let AddIseqMode::Resume { insn_idx, stack_size } = mode {
        let target_block = insn_idx_to_block[&u32::from(insn_idx)];
        Some(compile_resume_entry_block(fun, insn_idx, stack_size, target_block))
    } else {
        None
    };

    if matches!(mode, AddIseqMode::Standalone) {
        // Compile an entry_block for the interpreter
        compile_entry_block(fun, jit_entry_insns.as_slice(), &insn_idx_to_block);

        if compile_jit_entries {
            // Compile all JIT-to-JIT entry blocks
            for (jit_entry_idx, insn_idx) in jit_entry_insns.iter().enumerate() {
                let target_block = insn_idx_to_block.get(insn_idx)
                    .copied()
                    .expect("we make a block for each jump target and \
                             each entry in the ISEQ opt_table is a jump target");
                compile_jit_entry_block(fun, jit_entry_idx, target_block);
            }
        }
    }

    // Iteratively fill out basic blocks using a queue.
    // Each entry in the queue is a (num_locals, num_stack, block, insn_idx); we use these to fill
    // out maximal SSA basic blocks.
    // TODO(max): Basic block arguments at edges
    let mut queue = VecDeque::new();
    if let Some(entry_state) = resume_entry_state {
        let insn_idx = u32::try_from(entry_state.insn_idx()).unwrap();
        queue.push_back((entry_state.locals.len(), entry_state.stack_size(), insn_idx_to_block[&insn_idx], insn_idx));
    } else {
        for &insn_idx in jit_entry_insns.iter() {
            queue.push_back((num_locals(iseq), /*num_stack=*/0, insn_idx_to_block[&insn_idx], insn_idx));
        }
    }

    // Keep compiling blocks until the queue becomes empty
    let mut visited = HashSet::default();
    let iseq_size = unsafe { get_iseq_encoded_size(iseq) };
    while let Some((num_incoming_locals, num_incoming_stack, mut block, mut insn_idx)) = queue.pop_front() {
        // Compile each block only once
        if visited.contains(&block) { continue; }
        visited.insert(block);

        // Load basic block params first
        let mut self_param = fun.push_insn(block, Insn::Param);
        let mut state = {
            let mut result = new_frame_state(mode, iseq);
            for _ in 0..num_incoming_locals {
                result.locals.push(fun.push_insn(block, Insn::Param));
            }
            for _ in 0..num_incoming_stack {
                result.stack.push(fun.push_insn(block, Insn::Param));
            }
            result
        };

        // Start the block off with a Snapshot so that if we need to insert a new Guard later on
        // and we don't have a Snapshot handy, we can just iterate backward (at the earliest, to
        // the beginning of the block).
        fun.push_insn(block, Insn::Snapshot { state: Box::new(state.clone()) });
        while insn_idx < iseq_size {
            state.insn_idx = insn_idx as usize;
            // Get the current pc and opcode
            let pc = unsafe { rb_iseq_pc_at_idx(iseq, insn_idx) };
            state.pc = pc;
            let exit_state = state.clone();

            let add_line_numbers = get_option!(dump_hir_map);
            if add_line_numbers {
                hir_comment!(fun, block, "Line {}", iseq_get_location(iseq, insn_idx));
            }

            // Strip any ZJIT profiling instrumentation so we read the ISEQ's original opcodes,
            // leaving trace variants intact for the handling below.
            // try_into() call below is unfortunate. Maybe pick i32 instead of usize for opcodes.
            let opcode: u32 = unsafe { rb_zjit_insn_to_bare_insn(rb_iseq_opcode_at_pc(iseq, pc)) }
                .try_into()
                .unwrap();

            // We add NoTracePoint patch points before every instruction that could be affected by TracePoint.
            // This ensures that if TracePoint is enabled, we can exit the generated code as fast as possible.
            unsafe extern "C" {
                fn rb_iseq_events(iseq: IseqPtr, pos: usize) -> rb_iseq_events_t;
            }
            let exit_id = fun.push_insn(block, Insn::Snapshot { state: Box::new(exit_state.clone()) });

            // If TracePoint has been enabled after we have collected profiles, we'll see
            // trace_getinstancevariable in the ISEQ. We have to treat it like getinstancevariable
            // for profiling purposes: there is no operand on the stack to look up; we have
            // profiled cfp->self.
            if opcode == YARVINSN_getinstancevariable || opcode == YARVINSN_trace_getinstancevariable {
                profiles.profile_self(exit_id, &exit_state, self_param);
            } else if opcode == YARVINSN_setinstancevariable || opcode == YARVINSN_trace_setinstancevariable {
                profiles.profile_self(exit_id, &exit_state, self_param);
            } else if opcode == YARVINSN_definedivar || opcode == YARVINSN_trace_definedivar {
                profiles.profile_self(exit_id, &exit_state, self_param);
            } else if opcode == YARVINSN_invokeblock || opcode == YARVINSN_trace_invokeblock {
                // Do nothing
            } else if opcode == YARVINSN_getblockparamproxy || opcode == YARVINSN_trace_getblockparamproxy {
                // Do nothing
            } else {
                profiles.profile_stack(exit_id, &exit_state);
            }

            if unsafe { rb_iseq_events(iseq, insn_idx as usize) } != 0 {
                fun.push_insn(block, Insn::PatchPoint { invariant: Invariant::NoTracePoint, state: exit_id });
            }

            // Increment zjit_insn_count for each YARV instruction if --zjit-stats is enabled.
            if get_option!(stats) {
                fun.push_insn(block, Insn::IncrCounter(Counter::zjit_insn_count));
            }
            // Move to the next instruction to compile
            insn_idx += insn_len(opcode as usize);

            match opcode {
                YARVINSN_nop => {},
                YARVINSN_putnil => { state.stack_push(fun.push_insn(block, Insn::Const { val: Const::Value(Qnil) })); },
                YARVINSN_putobject => { state.stack_push(fun.push_insn(block, Insn::Const { val: Const::Value(get_arg(pc, 0)) })); },
                YARVINSN_putspecialobject => {
                    let value_type = SpecialObjectType::from(get_arg(pc, 0).as_u32());
                    let insn = if value_type == SpecialObjectType::VMCore {
                        Insn::Const { val: Const::Value(unsafe { rb_mRubyVMFrozenCore }) }
                    } else if value_type == SpecialObjectType::Unset {
                        Insn::Const { val: Const::Value(unsafe { rb_builtin_unset }) }
                    } else {
                        Insn::PutSpecialObject { value_type, state: exit_id }
                    };
                    state.stack_push(fun.push_insn(block, insn));
                }
                YARVINSN_dupstring => {
                    let val = fun.push_insn(block, Insn::Const { val: Const::Value(get_arg(pc, 0)) });
                    let insn_id = fun.push_insn(block, Insn::StringCopy { val, chilled: false, state: exit_id });
                    state.stack_push(insn_id);
                }
                YARVINSN_dupchilledstring => {
                    let val = fun.push_insn(block, Insn::Const { val: Const::Value(get_arg(pc, 0)) });
                    let insn_id = fun.push_insn(block, Insn::StringCopy { val, chilled: true, state: exit_id });
                    state.stack_push(insn_id);
                }
                YARVINSN_putself => { state.stack_push(self_param); }
                YARVINSN_intern => {
                    let val = state.stack_pop()?;
                    let insn_id = fun.push_insn(block, Insn::StringIntern { val, state: exit_id });
                    state.stack_push(insn_id);
                }
                YARVINSN_concatstrings => {
                    let count = get_arg(pc, 0).as_u32();
                    debug_assert!(count > 0, "concatstrings should have arguments");
                    let strings = state.stack_pop_n(count as usize)?;
                    let insn_id = fun.push_insn(block, Insn::StringConcat { strings, state: exit_id });
                    state.stack_push(insn_id);
                }
                YARVINSN_toregexp => {
                    // First arg contains the options (multiline, extended, ignorecase) used to create the regexp
                    let opt = get_arg(pc, 0).as_usize();
                    let count = get_arg(pc, 1).as_usize();
                    let values = state.stack_pop_n(count)?;
                    let insn_id = fun.push_insn(block, Insn::ToRegexp { opt, values, state: exit_id });
                    state.stack_push(insn_id);
                }
                YARVINSN_newarray => {
                    let count = get_arg(pc, 0).as_usize();
                    let elements = state.stack_pop_n(count)?;
                    state.stack_push(fun.push_insn(block, Insn::NewArray { elements, state: exit_id }));
                }
                YARVINSN_opt_newarray_send => {
                    let count = get_arg(pc, 0).as_usize();
                    let method = get_arg(pc, 1).as_u32();
                    let (bop, insn) = match method {
                        VM_OPT_NEWARRAY_SEND_MAX => {
                            let elements = state.stack_pop_n(count)?;
                            (BOP_MAX, Insn::ArrayMax { elements, state: exit_id })
                        }
                        VM_OPT_NEWARRAY_SEND_MIN => {
                            let elements = state.stack_pop_n(count)?;
                            (BOP_MIN, Insn::ArrayMin { elements, state: exit_id })
                        }
                        VM_OPT_NEWARRAY_SEND_HASH => {
                            let elements = state.stack_pop_n(count)?;
                            (BOP_HASH, Insn::ArrayHash { elements, state: exit_id })
                        }
                        VM_OPT_NEWARRAY_SEND_INCLUDE_P => {
                            let target = state.stack_pop()?;
                            let elements = state.stack_pop_n(count - 1)?;
                            (BOP_INCLUDE_P, Insn::ArrayInclude { elements, target, state: exit_id })
                        }
                        VM_OPT_NEWARRAY_SEND_PACK => {
                            let fmt = state.stack_pop()?;
                            let elements = state.stack_pop_n(count - 1)?;
                            (BOP_PACK, Insn::ArrayPackBuffer { elements, fmt, buffer: None, state: exit_id })
                        }
                        VM_OPT_NEWARRAY_SEND_PACK_BUFFER => {
                            let buffer = state.stack_pop()?;
                            let fmt = state.stack_pop()?;
                            let elements = state.stack_pop_n(count - 2)?;
                            (BOP_PACK, Insn::ArrayPackBuffer { elements, fmt, buffer: Some(buffer), state: exit_id })
                        }
                        _ => {
                            // Unknown opcode; side-exit into the interpreter
                            fun.push_insn(block, Insn::SideExit { state: exit_id, reason: Box::new(SideExitReason::UnhandledNewarraySend(method)), recompile: None });
                            break;  // End the block
                        }
                    };
                    if !fun.guard_bop_not_redefined(block, ARRAY_REDEFINED_OP_FLAG, bop, exit_id) {
                        // If the basic operation is already redefined, we cannot optimize it.
                        break;  // End the block
                    }
                    state.stack_push(fun.push_insn(block, insn));
                }
                YARVINSN_duparray => {
                    let val = fun.push_insn(block, Insn::Const { val: Const::Value(get_arg(pc, 0)) });
                    let insn_id = fun.push_insn(block, Insn::ArrayDup { val, state: exit_id });
                    state.stack_push(insn_id);
                }
                YARVINSN_opt_duparray_send => {
                    let ary = get_arg(pc, 0);
                    let method_id = get_arg(pc, 1).as_u64();
                    let argc = get_arg(pc, 2).as_usize();
                    if argc != 1 {
                        break;
                    }
                    let target = state.stack_pop()?;
                    let bop = match method_id {
                        x if x == ID!(include_p).0 => BOP_INCLUDE_P,
                        _ => {
                            fun.push_insn(block, Insn::SideExit { state: exit_id, reason: Box::new(SideExitReason::UnhandledDuparraySend(method_id)), recompile: None });
                            break;
                        },
                    };
                    if !fun.guard_bop_not_redefined(block, ARRAY_REDEFINED_OP_FLAG, bop, exit_id) {
                        break;  // End the block
                    }
                    let insn_id = fun.push_insn(block, Insn::DupArrayInclude { ary, target, state: exit_id });
                    state.stack_push(insn_id);
                }
                YARVINSN_newhash => {
                    let count = get_arg(pc, 0).as_usize();
                    assert!(count % 2 == 0, "newhash count should be even");
                    let mut elements = vec![];
                    for _ in 0..(count/2) {
                        let value = state.stack_pop()?;
                        let key = state.stack_pop()?;
                        elements.push(value);
                        elements.push(key);
                    }
                    elements.reverse();
                    state.stack_push(fun.push_insn(block, Insn::NewHash { elements, state: exit_id }));
                }
                YARVINSN_duphash => {
                    let val = fun.push_insn(block, Insn::Const { val: Const::Value(get_arg(pc, 0)) });
                    let insn_id = fun.push_insn(block, Insn::HashDup { val, state: exit_id });
                    state.stack_push(insn_id);
                }
                YARVINSN_splatarray => {
                    let flag = get_arg(pc, 0);
                    let result_must_be_mutable = flag.test();
                    let val = state.stack_pop()?;
                    let obj = if result_must_be_mutable {
                        fun.push_insn(block, Insn::ToNewArray { val, state: exit_id })
                    } else {
                        fun.push_insn(block, Insn::ToArray { val, state: exit_id })
                    };
                    state.stack_push(obj);
                }
                YARVINSN_splatkw => {
                    let block_val = state.stack_pop()?;
                    let hash = state.stack_pop()?;
                    // In splatkw insn:
                    //   if (NIL_P(hash)) {
                    //       obj = Qnil;
                    //   }
                    //   else {
                    //       obj = rb_to_hash_type(hash);
                    //   }
                    // Do the same here except just guard that it's a Hash instead of converting.

                    let is_nil_block = fun.new_block(insn_idx);
                    let is_not_nil_block = fun.new_block(insn_idx);
                    let join_block = fun.new_block(insn_idx);
                    let obj = fun.push_insn(join_block, Insn::Param);
                    fun.push_insn(block, Insn::CondBranchHasType(Box::new(CondBranchHasTypeData {
                        val: hash,
                        expected: types::NilClass,
                        if_true: BranchEdge { target: is_nil_block, args: vec![] },
                        if_false: BranchEdge { target: is_not_nil_block, args: vec![] },
                    })));

                    // is_nil_block
                    let refined = fun.push_insn(is_nil_block, Insn::RefineType { val: hash, new_type: types::NilClass });
                    fun.push_insn(is_nil_block, Insn::Jump(BranchEdge { target: join_block, args: vec![refined] }));

                    // is_not_nil_block
                    let guarded = fun.push_insn(is_not_nil_block, Insn::GuardType { val: hash, guard_type: types::Hash, state: exit_id, recompile: None });
                    fun.push_insn(is_not_nil_block, Insn::Jump(BranchEdge { target: join_block, args: vec![guarded] }));

                    // join_block
                    block = join_block;

                    state.stack_push(obj);
                    state.stack_push(block_val);
                }
                YARVINSN_concattoarray => {
                    let right = state.stack_pop()?;
                    let left = state.stack_pop()?;
                    let right_array = fun.push_insn(block, Insn::ToArray { val: right, state: exit_id });
                    fun.push_insn(block, Insn::ArrayExtend { left, right: right_array, state: exit_id });
                    state.stack_push(left);
                }
                YARVINSN_pushtoarray => {
                    let count = get_arg(pc, 0).as_usize();
                    let vals = state.stack_pop_n(count)?;
                    let array = state.stack_pop()?;
                    fun.guard_not_frozen(block, array, exit_id);
                    for val in vals.into_iter() {
                        fun.push_insn(block, Insn::ArrayPush { array, val, state: exit_id });
                    }
                    state.stack_push(array);
                }
                YARVINSN_putobject_INT2FIX_0_ => {
                    state.stack_push(fun.push_insn(block, Insn::Const { val: Const::Value(VALUE::fixnum_from_usize(0)) }));
                }
                YARVINSN_putobject_INT2FIX_1_ => {
                    state.stack_push(fun.push_insn(block, Insn::Const { val: Const::Value(VALUE::fixnum_from_usize(1)) }));
                }
                YARVINSN_defined => {
                    // (rb_num_t op_type, VALUE obj, VALUE pushval)
                    let op_type: defined_type = get_arg(pc, 0).as_usize().try_into().unwrap();
                    let obj = get_arg(pc, 1);
                    let pushval = get_arg(pc, 2);
                    let v = state.stack_pop()?;
                    let local_iseq = unsafe { rb_get_iseq_body_local_iseq(iseq) };
                    let insn = if op_type == DEFINED_YIELD && unsafe { rb_get_iseq_body_type(local_iseq) } != ISEQ_TYPE_METHOD {
                        // `yield` goes to the block handler stowed in the "local" iseq which is
                        // the current iseq or a parent. Only the "method" iseq type can be passed a
                        // block handler. (e.g. `yield` in the top level script is a syntax error.)
                        //
                        // Similar to gen_is_block_given
                        Insn::Const { val: Const::Value(Qnil) }
                    } else {
                        if op_type == DEFINED_YIELD && local_iseq == iseq && matches!(mode, AddIseqMode::Inlined { .. }) {
                            // If we are inlining a method that has a block (literal blockiseq or
                            // a &proc argument), we can fold Defined(DEFINED_YIELD).
                            // This doesn't apply to inlined blocks (local_iseq != iseq), whose `yield` goes to the
                            // block of the enclosing method frame instead of a block passed to the inlined frame.
                            let has_block = matches!(mode, AddIseqMode::Inlined { block: Some(_), .. });
                            if has_block {
                                Insn::Const { val: Const::Value(pushval) }
                            } else {
                                Insn::Const { val: Const::Value(Qnil) }
                            }
                        } else {
                            // For DEFINED_YIELD, codegen materializes the local EP inline (similar to
                            // gen_is_block_given) to check for a block handler. Precompute the lexical
                            // distance from this iseq up to local_iseq so codegen does not have to
                            // walk the parent chain. Any DEFINED_YIELD reaching this branch has a
                            // method local_iseq by construction -- the above branch has already
                            // diverted the non-method case to Qnil.
                            let lep_level = if op_type == DEFINED_YIELD {
                                get_lvar_level(iseq)
                            } else {
                                0
                            };
                            Insn::Defined { op_type, obj, pushval, v, lep_level, state: exit_id }
                        }
                    };
                    state.stack_push(fun.push_insn(block, insn));
                }
                YARVINSN_definedivar => {
                    // (ID id, IVC ic, VALUE pushval)
                    let id = ID(get_arg(pc, 0).as_u64());
                    let pushval = get_arg(pc, 2);
                    fn can_optimize(profiled_type: ProfiledType) -> Option<ShapeId> {
                        // Runtime immediates cannot pass the HeapBasicObject guard, so don't
                        // generate unreachable shape branches for profiled immediate buckets.
                        if profiled_type.flags().is_immediate() { return None; }
                        // Class/module/T_DATA ivars use different storage rules.
                        // Let the fallthrough DefinedIvar handle these.
                        if !profiled_type.flags().is_t_object() { return None; }
                        let profiled_shape = profiled_type.shape();
                        assert!(profiled_shape.is_valid());
                        // Too-complex shapes use hash tables for ivars;
                        // rb_shape_get_iv_index doesn't work for them.
                        // Let the fallthrough DefinedIvar handle these.
                        if profiled_shape.is_complex() { return None; }
                        Some(profiled_shape)
                    }
                    if let Some(summary) = fun.polymorphic_summary(&profiles, self_param, exit_id) {
                        self_param = fun.push_insn(block, Insn::GuardType { val: self_param, guard_type: types::HeapBasicObject, state: exit_id, recompile: None });
                        let join_block = fun.new_block(insn_idx);
                        let join_param = fun.push_insn(join_block, Insn::Param);
                        // Dedup by expected shape so objects with different classes but the
                        // same shape can share code.
                        let mut seen_shape = Vec::with_capacity(summary.buckets().len());
                        for &profiled_type in summary.buckets() {
                            // End of the buckets
                            if profiled_type.is_empty() { break; }
                            let Some(profiled_shape) = can_optimize(profiled_type) else { continue };
                            if seen_shape.contains(&profiled_shape) { continue; }
                            seen_shape.push(profiled_shape);
                            let actual_shape = fun.load_shape(block, self_param);
                            // The expected shape can change over run, so we put it
                            // as a pointer to keep it stable in snapshot tests.
                            let expected_shape = fun.push_insn(block, Insn::Const { val: Const::CShape(profiled_shape) });
                            let has_shape = fun.push_insn(block, Insn::IsBitEqual { left: actual_shape, right: expected_shape });
                            let iftrue_block = fun.new_block(insn_idx);
                            let target = BranchEdge { target: iftrue_block, args: vec![] };
                            let fall_through = fun.new_block(insn_idx);

                            fun.push_insn(block, Insn::CondBranch { val: has_shape,
                                if_true: target,
                                if_false: BranchEdge { target: fall_through, args: vec![] }
                            });

                            block = fall_through;
                            let mut ivar_index: attr_index_t = 0;
                            let result = if unsafe { rb_shape_get_iv_index(profiled_shape.0, id, &mut ivar_index) } {
                                fun.push_insn(iftrue_block, Insn::Const { val: Const::Value(pushval) })
                            } else {
                                fun.push_insn(iftrue_block, Insn::Const { val: Const::Value(Qnil) })
                            };
                            fun.push_insn(iftrue_block, Insn::Jump(BranchEdge { target: join_block, args: vec![result] }));
                        }
                        // In the fallthrough case, do a generic interpreter definedivar and then join.
                        let result = fun.push_insn(block, Insn::DefinedIvar { self_val: self_param, id, pushval, state: exit_id });
                        fun.push_insn(block, Insn::Jump(BranchEdge { target: join_block, args: vec![result] }));
                        state.stack_push(join_param);
                        block = join_block;
                    } else {
                        if let Some(profiled_shape) = (if fun.policy.no_side_exits { None } else { Some(true) })
                            .and_then(|_| fun.monomorphic_summary(&profiles, self_param, exit_id))
                            .and_then(can_optimize) {
                            self_param = fun.guard_heap(block, self_param, exit_id);
                            let shape = fun.load_shape(block, self_param);
                            fun.guard_shape(block, shape, profiled_shape, exit_id, Some(Recompile));
                            let mut ivar_index: attr_index_t = 0;
                            let result = if unsafe { rb_shape_get_iv_index(profiled_shape.0, id, &mut ivar_index) } {
                                fun.push_insn(block, Insn::Const { val: Const::Value(pushval) })
                            } else {
                                // If there is no IVAR index, then the ivar was undefined when we
                                // entered the compiler.  That means we can just return nil for this
                                // shape + iv name
                                fun.push_insn(block, Insn::Const { val: Const::Value(Qnil) })
                            };
                            state.stack_push(result);
                        } else {
                            state.stack_push(fun.push_insn(block, Insn::DefinedIvar { self_val: self_param, id, pushval, state: exit_id }));
                        }
                    }
                }
                YARVINSN_checkkeyword => {
                    // When a keyword is unspecified past index 32, a hash will be used instead.
                    // This can only happen in iseqs taking more than 32 keywords.
                    // In this case, we side exit to the interpreter.
                    if unsafe {(*rb_get_iseq_body_param_keyword(iseq)).num >= VM_KW_SPECIFIED_BITS_MAX.try_into().unwrap()} {
                        fun.push_insn(block, Insn::SideExit { state: exit_id, reason: Box::new(SideExitReason::TooManyKeywordParameters), recompile: None });
                        break;
                    }
                    let ep_offset = get_arg(pc, 0).as_u32();
                    let index = get_arg(pc, 1).as_u64();
                    let index: u8 = index.try_into().map_err(|_| ParseError::MalformedIseq(insn_idx))?;
                    // Use FrameState to get kw_bits when possible, just like getlocal_WC_0.
                    let val = if ep_escaped {
                        let ep = fun.get_ep(block, 0);
                        fun.get_local_from_ep(block, iseq, ep, ep_offset, 0, types::BasicObject)
                    } else {
                        state.getlocal(ep_offset)
                    };
                    state.stack_push(fun.push_insn(block, Insn::FixnumBitCheck { val, index }));
                }
                YARVINSN_checkmatch => {
                    let flag = get_arg(pc, 0).as_u32();
                    let pattern = state.stack_pop()?;
                    let target = state.stack_pop()?;
                    let result = fun.push_insn(block, Insn::CheckMatch { target, pattern, flag, state: exit_id });
                    state.stack_push(result);
                }
                YARVINSN_getconstant => {
                    let id = ID(get_arg(pc, 0).as_u64());
                    let allow_nil = state.stack_pop()?;
                    let klass = state.stack_pop()?;
                    let result = fun.push_insn(block, Insn::GetConstant { klass, id, allow_nil, state: exit_id });
                    state.stack_push(result);
                }
                YARVINSN_opt_getconstant_path => {
                    let ic: *const iseq_inline_constant_cache = get_arg(pc, 0).as_ptr();
                    let const_path = unsafe { (*ic).const_path };
                    let ice = unsafe { (*ic).entry };
                    let can_fold = !ice.is_null()
                        && unsafe { (*ice).ic_cref }.is_null()
                        && (unsafe { rb_jit_constcache_shareable(ice) } || fun.assume_single_ractor_mode(block, exit_id));
                    let result = if can_fold {
                        // Invalidate output code on any constant writes associated with constants
                        // referenced after the PatchPoint.
                        fun.push_insn(block, Insn::PatchPoint { invariant: Invariant::StableConstantNames { const_path, cref }, state: exit_id });
                        fun.push_insn(block, Insn::Const { val: Const::Value(unsafe { (*ice).value }) })
                    } else {
                        fun.push_insn(block, Insn::GetConstantPath { ic, state: exit_id })
                    };
                    state.stack_push(result);

                    // Check for `::RubyVM::ZJIT` for directives
                    unsafe {
                        let mut segments = [ID(0); 3 /* expected segment length */];
                        for (segment, id) in segments.iter_mut().zip(const_path_ids(const_path)) {
                            *segment = id;
                        }
                        if const_path_absolute_p(const_path) && [ID!(RubyVM), ID!(ZJIT), ID(0)] == segments {
                            let ruby_vm_mod = rb_const_lookup(rb_cObject, ID!(RubyVM));
                            if !ruby_vm_mod.is_null() && (*ruby_vm_mod).value == rb_cRubyVM {
                                let zjit_module = VALUE(state::ZJIT_MODULE.load(Ordering::Relaxed));
                                let lookedup_module = rb_const_lookup(rb_cRubyVM, ID!(ZJIT));
                                if !lookedup_module.is_null() && (*lookedup_module).value == zjit_module {
                                    fun.insn_types[result] = Type::from_value(zjit_module);
                                }
                            }
                        }
                    }
                }
                YARVINSN_once => {
                    let iseq: *const rb_iseq_t = get_arg(pc, 0).as_ptr();
                    let once_storage: VALUE = get_arg(pc, 1);
                    debug_assert!(!iseq.is_null());
                    let mut value = Qnil;
                    if unsafe { rb_vm_once_done_value(once_storage, &mut value) } {
                        let val = fun.push_insn(block, Insn::Const { val: Const::Value(value) });
                        state.stack_push(val);
                    } else {
                        fun.push_insn(block, Insn::SideExit { state: exit_id, reason: Box::new(SideExitReason::OnceNotDone), recompile: Some(Recompile) });
                        break;  // End the block
                    }
                }
                YARVINSN_branchunless | YARVINSN_branchunless_without_ints => {
                    let offset = get_arg(pc, 0).as_i64();
                    if opcode == YARVINSN_branchunless && offset < 0 {
                        fun.push_insn(block, Insn::CheckInterrupts { state: exit_id });
                    }
                    let val = state.stack_pop()?;
                    let target_idx = insn_idx_at_offset(insn_idx, offset);
                    let target = insn_idx_to_block[&target_idx];
                    let nil_false_type = types::Falsy;
                    let nil_false = fun.push_insn(block, Insn::RefineType { val, new_type: nil_false_type });
                    let mut iffalse_state = state.clone();
                    iffalse_state.replace(val, nil_false);
                    let fall_through = fun.new_block(insn_idx);

                    fun.push_insn(block, Insn::CondBranchTest {
                        val,
                        if_true: BranchEdge { target: fall_through, args: vec![] },
                        if_false: BranchEdge { target, args: iffalse_state.as_args(self_param) }
                    });

                    block = fall_through;

                    let not_nil_false_type = types::Truthy;
                    let not_nil_false = fun.push_insn(block, Insn::RefineType { val, new_type: not_nil_false_type });
                    state.replace(val, not_nil_false);
                    queue.push_back((state.locals.len(), state.stack_size(), target, target_idx));
                }
                YARVINSN_branchif | YARVINSN_branchif_without_ints => {
                    let offset = get_arg(pc, 0).as_i64();
                    if opcode == YARVINSN_branchif && offset < 0 {
                        fun.push_insn(block, Insn::CheckInterrupts { state: exit_id });
                    }
                    let val = state.stack_pop()?;
                    let target_idx = insn_idx_at_offset(insn_idx, offset);
                    let target = insn_idx_to_block[&target_idx];
                    let not_nil_false_type = types::Truthy;
                    let not_nil_false = fun.push_insn(block, Insn::RefineType { val, new_type: not_nil_false_type });
                    let mut iftrue_state = state.clone();
                    iftrue_state.replace(val, not_nil_false);

                    let fall_through = fun.new_block(insn_idx);

                    fun.push_insn(block, Insn::CondBranchTest {
                        val,
                        if_true: BranchEdge { target, args: iftrue_state.as_args(self_param) },
                        if_false: BranchEdge { target: fall_through, args: vec![] }
                    });

                    block = fall_through;

                    let nil_false_type = types::Falsy;
                    let nil_false = fun.push_insn(block, Insn::RefineType { val, new_type: nil_false_type });
                    state.replace(val, nil_false);
                    queue.push_back((state.locals.len(), state.stack_size(), target, target_idx));
                }
                YARVINSN_branchnil | YARVINSN_branchnil_without_ints => {
                    let offset = get_arg(pc, 0).as_i64();
                    if opcode == YARVINSN_branchnil && offset < 0 {
                        fun.push_insn(block, Insn::CheckInterrupts { state: exit_id });
                    }
                    let val = state.stack_pop()?;
                    let target_idx = insn_idx_at_offset(insn_idx, offset);
                    let target = insn_idx_to_block[&target_idx];
                    let nil = fun.push_insn(block, Insn::Const { val: Const::Value(Qnil) });
                    let mut iftrue_state = state.clone();
                    iftrue_state.replace(val, nil);

                    let fall_through = fun.new_block(insn_idx);

                    fun.push_insn(block, Insn::CondBranchHasType(Box::new(CondBranchHasTypeData {
                        val,
                        expected: types::NilClass,
                        if_true: BranchEdge { target, args: iftrue_state.as_args(self_param) },
                        if_false: BranchEdge { target: fall_through, args: vec![] }
                    })));

                    block = fall_through;
                    let new_type = types::NotNil;
                    let not_nil = fun.push_insn(block, Insn::RefineType { val, new_type });
                    state.replace(val, not_nil);
                    queue.push_back((state.locals.len(), state.stack_size(), target, target_idx));
                }
                YARVINSN_opt_case_dispatch => {
                    // opt_case_dispatch looks the key up in a hash of when-literals and jumps to
                    // the matching body, falling through to a chain of === checks when it can't.
                    // The chain is linear in the number of whens, which hurts large dispatches like
                    // Ragel-generated lexers. When every literal is a Fixnum, compile Fixnum keys
                    // to a binary search over the sorted literals instead, the way HotSpot and LLVM
                    // lower a sparse switch. Other keys still take the === chain.
                    let key = state.stack_pop()?;
                    let entries = case_dispatch_fixnum_entries(get_arg(pc, 0));
                    if let Some(entries) = entries.filter(|_| unsafe { rb_BASIC_OP_UNREDEFINED_P(BOP_EQQ, INTEGER_REDEFINED_OP_FLAG | FLOAT_REDEFINED_OP_FLAG) }) {
                        let else_idx = insn_idx_at_offset(insn_idx, get_arg(pc, 1).as_i64());
                        let targets: Vec<(VALUE, u32)> = entries.iter()
                            .map(|&(lit, offset)| (lit, insn_idx_at_offset(insn_idx, offset)))
                            .collect();
                        let fixnum_block = fun.new_block(insn_idx);
                        let chain_block = fun.new_block(insn_idx);
                        fun.push_insn(block, Insn::CondBranchHasType(Box::new(CondBranchHasTypeData {
                            val: key,
                            expected: types::Fixnum,
                            if_true: BranchEdge { target: fixnum_block, args: vec![] },
                            if_false: BranchEdge { target: chain_block, args: vec![] },
                        })));
                        // A Fixnum key comes from an Integer literal or from an integral Float literal
                        // (`when 2.0`), so the chain would only call Integer#=== and Float#===.
                        for klass in [INTEGER_REDEFINED_OP_FLAG, FLOAT_REDEFINED_OP_FLAG] {
                            fun.push_insn(fixnum_block, Insn::PatchPoint { invariant: Invariant::BOPRedefined { klass, bop: BOP_EQQ }, state: exit_id });
                        }
                        let fixnum_key = fun.push_insn(fixnum_block, Insn::RefineType { val: key, new_type: types::Fixnum });
                        let args = state.as_args(self_param);
                        fun.case_dispatch_binary_search(fixnum_block, fixnum_key, &targets, &insn_idx_to_block, insn_idx_to_block[&else_idx], &args);
                        for target_idx in targets.iter().map(|&(_, idx)| idx).chain(std::iter::once(else_idx)) {
                            queue.push_back((state.locals.len(), state.stack_size(), insn_idx_to_block[&target_idx], target_idx));
                        }
                        block = chain_block;
                    }
                }
                YARVINSN_opt_new => {
                    let cd: *const rb_call_data = get_arg(pc, 0).as_ptr();
                    let dst = get_arg(pc, 1).as_i64();

                    // Check if #new resolves to rb_class_new_instance_pass_kw.
                    // TODO: Guard on a profiled class and add a patch point for #new redefinition
                    let argc = crate::profile::num_arguments_on_stack(cd);
                    let ci = unsafe { (*cd).ci };
                    let flags = unsafe { rb_vm_ci_flag(ci) };
                    assert_eq!(flags & VM_CALL_ARGS_BLOCKARG, 0);
                    let mut val = state.stack_topn(argc)?;
                    // If the profile saw a single class receiving #new (whose class is the
                    // class's singleton class), guard that it is that class, like YJIT does with
                    // its compile-time receiver. That lets IsMethodCfunc fold and ObjectAlloc
                    // allocate the known class inline for e.g. `self.new` in a class method.
                    if let Some(profiled_type) = fun.monomorphic_summary(&profiles, val, exit_id) {
                        let singleton = profiled_type.class();
                        if singleton.is_singleton_class() {
                            let class = unsafe { rb_class_attached_object(singleton) };
                            if unsafe { RB_TYPE_P(class, RUBY_T_CLASS) } {
                                val = fun.push_insn(block, Insn::GuardBitEquals {
                                    val, expected: Const::Value(class), reason: Box::new(SideExitReason::GuardType(types::Class)), state: exit_id, recompile: Some(Recompile),
                                });
                                state.stack_setn(argc, val);
                            }
                        }
                    }
                    let test_id = fun.push_insn(block, Insn::IsMethodCfunc { val, cd, cfunc: rb_class_new_instance_pass_kw as *const u8, state: exit_id });

                    // Jump to the fallback block if it's not the expected function.
                    // Skip CheckInterrupts since the #new call will do it very soon anyway.
                    let target_idx = insn_idx_at_offset(insn_idx, dst);
                    let target = insn_idx_to_block[&target_idx];
                    let fall_through = fun.new_block(insn_idx);
                    fun.push_insn(block, Insn::CondBranch {
                        val: test_id,
                        if_true: BranchEdge { target: fall_through, args: vec![] },
                        if_false: BranchEdge { target, args: state.as_args(self_param) }
                    });
                    block = fall_through;
                    queue.push_back((state.locals.len(), state.stack_size(), target, target_idx));

                    // Move on to the fast path
                    let insn_id = fun.push_insn(block, Insn::ObjectAlloc { val, state: exit_id });
                    state.stack_setn(argc, insn_id);
                    state.stack_setn(argc + 1, insn_id);
                }
                YARVINSN_jump | YARVINSN_jump_without_ints => {
                    let offset = get_arg(pc, 0).as_i64();
                    if opcode == YARVINSN_jump && offset < 0 {
                        fun.push_insn(block, Insn::CheckInterrupts { state: exit_id });
                    }
                    let target_idx = insn_idx_at_offset(insn_idx, offset);
                    let target = insn_idx_to_block[&target_idx];
                    let _branch_id = fun.push_insn(block, Insn::Jump(
                        BranchEdge { target, args: state.as_args(self_param) }
                    ));
                    queue.push_back((state.locals.len(), state.stack_size(), target, target_idx));
                    break;  // Don't enqueue the next block as a successor
                }
                opcode @ (YARVINSN_getlocal | YARVINSN_getlocal_WC_0 | YARVINSN_getlocal_WC_1) => {
                    let ep_offset = get_arg(pc, 0).as_u32();
                    let level = match opcode {
                        YARVINSN_getlocal => get_arg(pc, 1).as_u32(),
                        YARVINSN_getlocal_WC_0 => 0,
                        YARVINSN_getlocal_WC_1 => 1,
                        _ => unreachable!()
                    };

                    if level != 0 {
                        // Load local from EP; no change to FrameState as it describes level 0.
                        let ep = fun.get_ep(block, level);
                        let val = fun.get_local_from_ep(block, iseq, ep, ep_offset, level, types::BasicObject);
                        state.stack_push(val);
                    } else if ep_escaped {
                        assert!(level == 0); // from place in decision tree
                        // Read the local using EP
                        let ep = fun.get_ep(block, 0);
                        let val = fun.get_local_from_ep(block, iseq, ep, ep_offset, 0, types::BasicObject);
                        state.setlocal(ep_offset, val); // remember the result to spill on side-exits
                        state.stack_push(val);
                    } else {
                        assert!(level == 0); // from place in decision tree
                        let val = state.getlocal(ep_offset);
                        state.stack_push(val);
                    }
                }
                opcode @ (YARVINSN_setlocal | YARVINSN_setlocal_WC_0 | YARVINSN_setlocal_WC_1) => {
                    let ep_offset = get_arg(pc, 0).as_u32();
                    let level = match opcode {
                        YARVINSN_setlocal => get_arg(pc, 1).as_u32(),
                        YARVINSN_setlocal_WC_0 => 0,
                        YARVINSN_setlocal_WC_1 => 1,
                        _ => unreachable!(),
                    };
                    let val = state.stack_pop()?;

                    if level != 0 {
                        fun.push_insn(block, Insn::SetLocal { val, ep_offset, level, state: exit_id });
                    } else if ep_escaped {
                        assert!(level == 0); // from place in decision tree
                        // Write the local using EP
                        fun.push_insn(block, Insn::SetLocal { val, ep_offset, level: 0, state: exit_id });
                        state.setlocal(ep_offset, val);
                    } else {
                        assert!(level == 0);  // from place in decision tree
                        assert!(!ep_escaped); // from place in decision tree
                        state.setlocal(ep_offset, val);
                    }
                }
                YARVINSN_setblockparam => {
                    let ep_offset = get_arg(pc, 0).as_u32();
                    let level = get_arg(pc, 1).as_u32();
                    let val = state.stack_pop()?;
                    fun.push_insn(block, Insn::SetLocal { val, ep_offset, level, state: exit_id });
                    if level == 0 {
                        state.setlocal(ep_offset, val);
                    }
                    let ep = fun.get_ep(block, level);
                    let flags = fun.load_field(block, ep, FieldName::VM_ENV_DATA_INDEX_FLAGS, SIZEOF_VALUE_I32 * (VM_ENV_DATA_INDEX_FLAGS as i32), types::CInt64);
                    let modified_flag = fun.push_insn(block, Insn::Const {
                        val: Const::CInt64(VM_FRAME_FLAG_MODIFIED_BLOCK_PARAM.into()),
                    });
                    let modified = fun.push_insn(block, Insn::IntOr { left: flags, right: modified_flag });
                    fun.push_insn(block, Insn::StoreField {
                        recv: ep,
                        id: FieldName::VM_ENV_DATA_INDEX_FLAGS,
                        offset: SIZEOF_VALUE_I32 * (VM_ENV_DATA_INDEX_FLAGS as i32),
                        val: modified,
                        num_bits: types::CInt64.num_bits(),
                    });
                }
                YARVINSN_getblockparamproxy => {
                    let ep_offset = get_arg(pc, 0).as_u32();
                    let level = get_arg(pc, 1).as_u32();
                    let branch_insn_idx = exit_state.insn_idx as u32;

                    // `getblockparamproxy` has two semantic paths:
                    // - modified: return the already-materialized block local from EP
                    // - unmodified: inspect the block handler and produce proxy/nil/proc
                    let modified_block = fun.new_block(branch_insn_idx);
                    let unmodified_block = fun.new_block(branch_insn_idx);
                    let join_block = fun.new_block(insn_idx);
                    let join_result = fun.push_insn(join_block, Insn::Param);
                    let join_local = if level == 0 { Some(fun.push_insn(join_block, Insn::Param)) } else { None };

                    let ep = fun.get_ep(block, level);
                    let flags = fun.load_ep_flags(block, ep);
                    let is_modified = fun.push_insn(block, Insn::IsBlockParamModified { flags });

                    fun.push_insn(block, Insn::CondBranch {
                        val: is_modified,
                        if_true: BranchEdge { target: modified_block, args: vec![] },
                        if_false: BranchEdge { target: unmodified_block, args: vec![] }
                    });

                    // Push modified block: load the block local via EP.
                    let modified_val = fun.get_local_from_ep(modified_block, iseq, ep, ep_offset, level, types::BasicObject);
                    let mut modified_args = vec![modified_val];
                    if level == 0 { modified_args.push(modified_val); }
                    fun.push_insn(modified_block, Insn::Jump(BranchEdge { target: join_block, args: modified_args }));

                    let original_local = if level == 0 { Some(state.getlocal(ep_offset)) } else { None };
                    // `block_handler & 1 == 1` accepts both ISEQ (0b01) and ifunc
                    // (0b11) handlers. Keep a compile-time check that this shortcut
                    // does not accidentally accept symbol block handlers.
                    const _: () = assert!(RUBY_SYMBOL_FLAG & 1 == 0, "guard below rejects symbol block handlers");

                    let jump_to_join_block = |fun: &mut Function, from: BlockId, val: InsnId| {
                        let mut args = vec![val];
                        if let Some(local) = original_local { args.push(local); }
                        fun.push_insn(from, Insn::Jump(BranchEdge { target: join_block, args }));
                    };

                    // Load a block_handler, which can be proxy to ISEQ/ifunc, nil, Proc, or something else.
                    let block_handler = fun.load_ep_env_field(unmodified_block, ep, FieldName::VM_ENV_DATA_INDEX_SPECVAL, VM_ENV_DATA_INDEX_SPECVAL, types::CInt64);

                    // Handle two cases that use a tagged pointer:
                    //   VM_BH_ISEQ_BLOCK_P(): block_handler & 0x03 == 0x01
                    //   VM_BH_IFUNC_P():      block_handler & 0x03 == 0x03
                    // So to check for either of those cases we can use: val & 0x1 == 0x1
                    let iseq_or_ifunc_block = fun.new_block(branch_insn_idx);
                    let nil_check_block = fun.new_block(branch_insn_idx);
                    let tag_mask = fun.push_insn(unmodified_block, Insn::Const { val: Const::CInt64(0x1) });
                    let tag_bits = fun.push_insn(unmodified_block, Insn::IntAnd { left: block_handler, right: tag_mask });
                    let is_iseq_or_ifunc = fun.push_insn(unmodified_block, Insn::IsBitEqual { left: tag_bits, right: tag_mask });
                    fun.push_insn(unmodified_block, Insn::CondBranch {
                        val: is_iseq_or_ifunc,
                        if_true: BranchEdge { target: iseq_or_ifunc_block, args: vec![] },
                        if_false: BranchEdge { target: nil_check_block, args: vec![] },
                    });
                    // TODO(Shopify/ruby#753): GC root, so we should be able to avoid unnecessary GC tracing
                    let proxy_val = fun.push_insn(iseq_or_ifunc_block, Insn::Const { val: Const::Value(unsafe { rb_block_param_proxy }) });
                    jump_to_join_block(fun, iseq_or_ifunc_block, proxy_val);

                    // Handle VM_BLOCK_HANDLER_NONE: the block param is nil.
                    let nil_block = fun.new_block(branch_insn_idx);
                    let sym_or_proc_block = fun.new_block(branch_insn_idx);
                    let none_handler = fun.push_insn(nil_check_block, Insn::Const { val: Const::CInt64(VM_BLOCK_HANDLER_NONE.into()) });
                    let is_none = fun.push_insn(nil_check_block, Insn::IsBitEqual { left: block_handler, right: none_handler });
                    fun.push_insn(nil_check_block, Insn::CondBranch {
                        val: is_none,
                        if_true: BranchEdge { target: nil_block, args: vec![] },
                        if_false: BranchEdge { target: sym_or_proc_block, args: vec![] },
                    });
                    let nil_val = fun.push_insn(nil_block, Insn::Const { val: Const::Value(Qnil) });
                    jump_to_join_block(fun, nil_block, nil_val);

                    // Prepare blocks for other cases: Everything left is a symbol or a Proc block handler.
                    let sym_block = fun.new_block(branch_insn_idx);
                    let dynsym_check_block = fun.new_block(branch_insn_idx);
                    let proc_block = fun.new_block(branch_insn_idx);

                    // RB_STATIC_SYM_P(): (block_handler & 0xff) == RUBY_SYMBOL_FLAG
                    let sym_mask = fun.push_insn(sym_or_proc_block, Insn::Const { val: Const::CInt64((1 << RUBY_SPECIAL_SHIFT) - 1) });
                    let sym_bits = fun.push_insn(sym_or_proc_block, Insn::IntAnd { left: block_handler, right: sym_mask });
                    let sym_flag = fun.push_insn(sym_or_proc_block, Insn::Const { val: Const::CInt64(RUBY_SYMBOL_FLAG.into()) });
                    let is_static_sym = fun.push_insn(sym_or_proc_block, Insn::IsBitEqual { left: sym_bits, right: sym_flag });
                    fun.push_insn(sym_or_proc_block, Insn::CondBranch {
                        val: is_static_sym,
                        if_true: BranchEdge { target: sym_block, args: vec![] },
                        if_false: BranchEdge { target: dynsym_check_block, args: vec![] },
                    });

                    // RB_DYNAMIC_SYM_P(): a dynamic symbol or a Proc is a heap object, so its builtin type can be read from the RBasic flags.
                    let rbasic_flags = fun.load_rbasic_flags(dynsym_check_block, block_handler);
                    let t_mask = fun.push_insn(dynsym_check_block, Insn::Const { val: Const::CUInt64(RUBY_T_MASK.into()) });
                    let t_bits = fun.push_insn(dynsym_check_block, Insn::IntAnd { left: rbasic_flags, right: t_mask });
                    let t_symbol = fun.push_insn(dynsym_check_block, Insn::Const { val: Const::CUInt64(RUBY_T_SYMBOL.into()) });
                    let is_dynamic_sym = fun.push_insn(dynsym_check_block, Insn::IsBitEqual { left: t_bits, right: t_symbol });
                    fun.push_insn(dynsym_check_block, Insn::CondBranch {
                        val: is_dynamic_sym,
                        if_true: BranchEdge { target: sym_block, args: vec![] },
                        if_false: BranchEdge { target: proc_block, args: vec![] },
                    });

                    // block_handler_type_symbol: Let SymToProc call rb_sym_to_proc() and memoize the result in EP.
                    let sym_val = fun.push_insn(sym_block, Insn::SymToProc { ep_offset, level, state: exit_id });
                    // Unlike the branches above, this wrote the Proc to the EP local.
                    let mut sym_args = vec![sym_val];
                    if level == 0 { sym_args.push(sym_val); }
                    fun.push_insn(sym_block, Insn::Jump(BranchEdge { target: join_block, args: sym_args }));

                    // block_handler_type_proc: VM_BH_TO_PROC() is an identity cast, so no C call is needed.
                    let proc_val = fun.load_ep_env_field(proc_block, ep, FieldName::VM_ENV_DATA_INDEX_SPECVAL, VM_ENV_DATA_INDEX_SPECVAL, types::BasicObject);
                    jump_to_join_block(fun, proc_block, proc_val);

                    if let Some(local_param) = join_local {
                        state.setlocal(ep_offset, local_param);
                    }
                    state.stack_push(join_result);
                    block = join_block;
                }
                YARVINSN_getblockparam => {
                    let ep_offset = get_arg(pc, 0).as_u32();
                    let level = get_arg(pc, 1).as_u32();
                    let branch_insn_idx = exit_state.insn_idx as u32;

                    // If the block param is already a Proc (modified), read it from EP.
                    // Otherwise, convert it to a Proc and store it to EP.
                    let modified_block = fun.new_block(branch_insn_idx);
                    let unmodified_block = fun.new_block(branch_insn_idx);
                    let join_block = fun.new_block(insn_idx);
                    let join_param = fun.push_insn(join_block, Insn::Param);

                    let ep = fun.get_ep(block, level);
                    let flags = fun.load_ep_flags(block, ep);
                    let is_modified = fun.push_insn(block, Insn::IsBlockParamModified { flags });

                    fun.push_insn(block, Insn::CondBranch {
                        val: is_modified,
                        if_true: BranchEdge { target: modified_block, args: vec![] },
                        if_false: BranchEdge { target: unmodified_block, args: vec![] }
                    });

                    // Push modified block: read Proc from EP.
                    let modified_val = fun.get_local_from_ep(modified_block, iseq, ep, ep_offset, level, types::BasicObject);
                    fun.push_insn(modified_block, Insn::Jump(BranchEdge { target: join_block, args: vec![modified_val] }));

                    // Push unmodified block: convert block handler to Proc.
                    let unmodified_val = fun.push_insn(unmodified_block, Insn::GetBlockParam {
                        ep_offset,
                        level,
                        state: exit_id,
                    });
                    fun.push_insn(unmodified_block, Insn::Jump(BranchEdge { target: join_block, args: vec![unmodified_val] }));

                    // Continue compilation from the join block at the next instruction.
                    if level == 0 {
                        state.setlocal(ep_offset, join_param);
                    }
                    state.stack_push(join_param);
                    block = join_block;
                }
                YARVINSN_pop => { state.stack_pop()?; }
                YARVINSN_dup => { state.stack_push(state.stack_top()?); }
                YARVINSN_dupn => {
                    // Duplicate the top N element of the stack. As we push, n-1 naturally
                    // points higher in the original stack.
                    let n = get_arg(pc, 0).as_usize();
                    for _ in 0..n {
                        state.stack_push(state.stack_topn(n-1)?);
                    }
                }
                YARVINSN_swap => {
                    let right = state.stack_pop()?;
                    let left = state.stack_pop()?;
                    state.stack_push(right);
                    state.stack_push(left);
                }
                YARVINSN_setn => {
                    let n = get_arg(pc, 0).as_usize();
                    let top = state.stack_top()?;
                    state.stack_setn(n, top);
                }
                YARVINSN_topn => {
                    let n = get_arg(pc, 0).as_usize();
                    let top = state.stack_topn(n)?;
                    state.stack_push(top);
                }
                YARVINSN_adjuststack => {
                    let mut n = get_arg(pc, 0).as_usize();
                    while n > 0 {
                        state.stack_pop()?;
                        n -= 1;
                    }
                }
                YARVINSN_opt_hash_freeze => {
                    let klass = HASH_REDEFINED_OP_FLAG;
                    let bop = BOP_FREEZE;
                    if !fun.guard_bop_not_redefined(block, klass, bop, exit_id) {
                        break;  // End the block
                    }
                    let recv = fun.push_insn(block, Insn::Const { val: Const::Value(get_arg(pc, 0)) });
                    state.stack_push(recv);
                }
                YARVINSN_opt_ary_freeze => {
                    let klass = ARRAY_REDEFINED_OP_FLAG;
                    let bop = BOP_FREEZE;
                    if !fun.guard_bop_not_redefined(block, klass, bop, exit_id) {
                        break;  // End the block
                    }
                    let recv = fun.push_insn(block, Insn::Const { val: Const::Value(get_arg(pc, 0)) });
                    state.stack_push(recv);
                }
                YARVINSN_opt_str_freeze => {
                    let klass = STRING_REDEFINED_OP_FLAG;
                    let bop = BOP_FREEZE;
                    if !fun.guard_bop_not_redefined(block, klass, bop, exit_id) {
                        break;  // End the block
                    }
                    let recv = fun.push_insn(block, Insn::Const { val: Const::Value(get_arg(pc, 0)) });
                    state.stack_push(recv);
                }
                YARVINSN_opt_str_uminus => {
                    let klass = STRING_REDEFINED_OP_FLAG;
                    let bop = BOP_UMINUS;
                    if !fun.guard_bop_not_redefined(block, klass, bop, exit_id) {
                        break;  // End the block
                    }
                    let recv = fun.push_insn(block, Insn::Const { val: Const::Value(get_arg(pc, 0)) });
                    state.stack_push(recv);
                }
                YARVINSN_leave => {
                    let val = state.stack_pop()?;
                    match mode {
                        AddIseqMode::Standalone | AddIseqMode::Resume { .. } => {
                            fun.push_insn(block, Insn::CheckInterrupts { state: exit_id });
                            fun.push_insn(block, Insn::Return { val })
                        },
                        AddIseqMode::Inlined { return_block, .. } => { fun.push_insn(block, Insn::Jump(BranchEdge { target: return_block, args: vec![val] })) }
                    };
                    break;  // Don't enqueue the next block as a successor
                }
                YARVINSN_throw => {
                    let throw_state = get_arg(pc, 0).as_u32();
                    let val = state.stack_pop()?;
                    // In an inlined block, turn `break` and non-local `return` into jumps when the
                    // frames they unwind to are part of this function. See inlined_block_throw_targets.
                    if let AddIseqMode::Inlined { throw_targets: Some(targets), .. } = mode {
                        // `insn_idx` is already past the throw
                        let can_unwind = block_throw_unwinds(iseq, throw_state, insn_idx);
                        let pop_block_frames = |fun: &mut Function| {
                            for pop in fun.inlined_block_unwind_pops(&targets) {
                                fun.push_insn(block, pop.insn());
                            }
                        };
                        match (throw_state & VM_THROW_STATE_MASK, targets.break_target, targets.return_yielder_pop) {
                            (RUBY_TAG_BREAK, Some(break_target), _) if can_unwind => {
                                incr_counter!(inline_throw_count);
                                pop_block_frames(fun);
                                fun.push_insn(block, Insn::Jump(BranchEdge { target: break_target, args: vec![val] }));
                                break;  // Don't enqueue the next block as a successor
                            }
                            (RUBY_TAG_RETURN, _, Some(yielder_pop)) if can_unwind => {
                                incr_counter!(inline_throw_count);
                                pop_block_frames(fun);
                                fun.push_insn(block, yielder_pop.insn());
                                match targets.local_return_block {
                                    Some(target) => fun.push_insn(block, Insn::Jump(BranchEdge { target, args: vec![val] })),
                                    None => fun.push_insn(block, Insn::Return { val }),
                                };
                                break;  // Don't enqueue the next block as a successor
                            }
                            _ => {}
                        }
                    }
                    fun.push_insn(block, Insn::Throw { throw_state, val, state: exit_id });
                    break;  // Don't enqueue the next block as a successor
                }

                // These are opt_send_without_block and all the opt_* instructions
                // specialized to a certain method that could also be serviced
                // using the general send implementation. The optimizer start from
                // a general send for all of these later in the pipeline.
                YARVINSN_opt_nil_p |
                YARVINSN_opt_plus |
                YARVINSN_opt_minus |
                YARVINSN_opt_mult |
                YARVINSN_opt_div |
                YARVINSN_opt_mod |
                YARVINSN_opt_eq |
                YARVINSN_opt_neq |
                YARVINSN_opt_lt |
                YARVINSN_opt_le |
                YARVINSN_opt_gt |
                YARVINSN_opt_ge |
                YARVINSN_opt_ltlt |
                YARVINSN_opt_aset |
                YARVINSN_opt_length |
                YARVINSN_opt_size |
                YARVINSN_opt_aref |
                YARVINSN_opt_empty_p |
                YARVINSN_opt_succ |
                YARVINSN_opt_and |
                YARVINSN_opt_or |
                YARVINSN_opt_not |
                YARVINSN_opt_regexpmatch2 |
                YARVINSN_opt_send_without_block => {
                    // NB: opt_neq has two cd; get_arg(0) is for eq and get_arg(1) is for neq
                    let cd_idx = if opcode == YARVINSN_opt_neq { 1 } else { 0 };
                    let cd: *const rb_call_data = get_arg(pc, cd_idx).as_ptr();
                    let call_info = unsafe { (*cd).ci };
                    let flags = unsafe { rb_vm_ci_flag(call_info) };
                    if let Err(call_type) = unhandled_call_type(flags) {
                        // Can't handle tailcall; side-exit into the interpreter
                        fun.push_insn(block, Insn::SideExit { state: exit_id, reason: Box::new(SideExitReason::UnhandledCallType(call_type)), recompile: None });
                        break;  // End the block
                    }
                    let argc = crate::profile::num_arguments_on_stack(cd);
                    let mid = unsafe { rb_vm_ci_mid(call_info) };

                    // Check for calls to directives
                    if argc == 0
                        && (mid == ID!(induce_side_exit_bang) || mid == ID!(induce_compile_failure_bang) || mid == ID!(induce_breakpoint_bang))
                        && fun.type_of(state.stack_top()?)
                              .ruby_object()
                              .is_some_and(|obj| obj == VALUE(state::ZJIT_MODULE.load(Ordering::Relaxed)))
                    {

                        if mid == ID!(induce_side_exit_bang)
                            && state::zjit_module_method_match_serial(ID!(induce_side_exit_bang), &state::INDUCE_SIDE_EXIT_SERIAL)
                        {
                            fun.push_insn(block, Insn::SideExit { state: exit_id, reason: Box::new(SideExitReason::DirectiveInduced), recompile: None });
                            break;  // End the block
                        }
                        if mid == ID!(induce_compile_failure_bang)
                            && state::zjit_module_method_match_serial(ID!(induce_compile_failure_bang), &state::INDUCE_COMPILE_FAILURE_SERIAL)
                        {
                            return Err(ParseError::DirectiveInduced);
                        }
                        if mid == ID!(induce_breakpoint_bang)
                            && state::zjit_module_method_match_serial(ID!(induce_breakpoint_bang), &state::INDUCE_BREAKPOINT_SERIAL)
                        {
                            fun.push_insn(block, Insn::BreakPoint);
                            state.stack_pop()?; // pop the receiver (::RubyVM::ZJIT)
                            state.stack_push(fun.push_insn(block, Insn::Const { val: Const::Value(Qnil) }));
                        }
                    }

                    // Side-exit send fallbacks while tracing to avoid FLAG_FINISH breaking throw TAG_RETURN semantics
                    if unsafe { rb_zjit_iseq_tracing_currently_enabled() } {
                        fun.push_insn(block, Insn::SideExit { state: exit_id, reason: Box::new(SideExitReason::SendWhileTracing), recompile: None });
                        break;
                    }

                    let args = state.stack_pop_n(argc)?;
                    let recv = state.stack_pop()?;
                    let lengths = fun.caller_splat_lengths(call_info, recv, exit_id, &profiles);
                    let caller_splat_length = if lengths.len() == 1 { Some(lengths[0]) } else { None };

                    if let Some(summary) = fun.polymorphic_summary(&profiles, recv, exit_id) {
                        let join_block = fun.new_block(insn_idx);
                        let join_param = fun.push_insn(join_block, Insn::Param);
                        let fallback_block = fun.new_block(insn_idx);
                        let arms = polymorphic_arms(&summary);
                        for (index, (expected, buckets)) in arms.iter().enumerate() {
                            let expected = *expected;
                            let iftrue_block = fun.new_block(insn_idx);
                            // The final receiver miss joins length misses at the shared fallback.
                            let fall_through = if index + 1 == arms.len() { fallback_block } else { fun.new_block(insn_idx) };
                            fun.push_insn(block, Insn::CondBranchHasType(Box::new(CondBranchHasTypeData {
                                val: recv,
                                expected,
                                if_true: BranchEdge { target: iftrue_block, args: vec![] },
                                if_false: BranchEdge { target: fall_through, args: vec![] }
                            })));
                            block = fall_through;
                            // Take a fresh Snapshot rather than
                            // reusing exit_id so type specialization resolves the receiver from
                            // its refined, exact type instead of the polymorphic profile that is
                            // keyed at exit_id.
                            let snapshot = fun.push_insn(iftrue_block, Insn::Snapshot { state: Box::new(exit_state.clone()) });
                            // Keep the other operands' profile entries visible at the fresh
                            // Snapshot so the specialized send can still see argument profiles
                            // (e.g. Array#[] needs a Fixnum-profiled index to be inlined). The
                            // receiver's polymorphic entry is dropped and, when this arm stands
                            // for exactly one profiled type, replaced by a monomorphic entry for
                            // it, so type_specialize sees the shape (e.g. for attr_reader).
                            // TODO(max): Specialize for polymorphic shape within a type
                            profiles.copy_entries_except(exit_id, snapshot, recv, fun);
                            if let [profiled_type] = buckets[..] {
                                profiles.add_entry(snapshot, recv, TypeDistributionSummary::monomorphic(profiled_type));
                            }
                            profiles.record_refined_receiver_types(snapshot, &summary, expected.runtime_exact_ruby_class());
                            let refined_recv = fun.push_insn(iftrue_block, Insn::RefineType { val: recv, new_type: expected });
                            // Set the refined type now; otherwise length selection sees Any and cannot
                            // identify the ISEQ callee needed for polymorphic splat dispatch.
                            fun.insn_types[refined_recv] = expected;
                            let lengths = fun.caller_splat_lengths(call_info, refined_recv, snapshot, &profiles);
                            let send = Insn::Send { recv: refined_recv, cd, block: None, args: args.clone(), caller_splat_length, state: snapshot, reason: Uncategorized(opcode.into()) };
                            if lengths.len() > 1 {
                                // Receiver and length misses share the original, unexpanded Send.
                                fun.dispatch_caller_splat(iftrue_block, send, &lengths, fallback_block, join_block);
                            } else {
                                let send = fun.push_insn(iftrue_block, send);
                                fun.push_insn(iftrue_block, Insn::Jump(BranchEdge { target: join_block, args: vec![send] }));
                            }
                        }
                        // In the fallthrough case, do a generic interpreter send and then join.
                        let reason = SendPolymorphicFallback;
                        let send = fun.push_insn(block, Insn::Send { recv, cd, block: None, args, caller_splat_length, state: exit_id, reason });
                        fun.push_insn(block, Insn::Jump(BranchEdge { target: join_block, args: vec![send] }));
                        state.stack_push(join_param);
                        // Continue compilation from the join block at the next instruction.
                        block = join_block;
                    } else if lengths.len() > 1 {
                        // Without polymorphic receiver dispatch, branch only on the profiled splat lengths.
                        let join_block = fun.new_block(insn_idx);
                        let join_param = fun.push_insn(join_block, Insn::Param);
                        let fallback_block = fun.new_block(insn_idx);
                        let send = Insn::Send { recv, cd, block: None, args, caller_splat_length: None, state: exit_id, reason: Uncategorized(opcode.into()) };
                        fun.dispatch_caller_splat(block, send.clone(), &lengths, fallback_block, join_block);
                        let send = fun.push_insn(fallback_block, send);
                        fun.push_insn(fallback_block, Insn::Jump(BranchEdge { target: join_block, args: vec![send] }));
                        state.stack_push(join_param);
                        block = join_block;
                    } else {
                        // Maybe monomorphic; handled in type_specialize
                        let send = fun.push_insn(block, Insn::Send { recv, cd, block: None, args, caller_splat_length, state: exit_id, reason: Uncategorized(opcode.into()) });
                        state.stack_push(send);
                    }
                }
                YARVINSN_send => {
                    let cd: *const rb_call_data = get_arg(pc, 0).as_ptr();
                    let blockiseq: IseqPtr = get_arg(pc, 1).as_iseq();
                    let call_info = unsafe { (*cd).ci };
                    let flags = unsafe { rb_vm_ci_flag(call_info) };
                    if let Err(call_type) = unhandled_call_type(flags) {
                        // Can't handle tailcall; side-exit into the interpreter
                        fun.push_insn(block, Insn::SideExit { state: exit_id, reason: Box::new(SideExitReason::UnhandledCallType(call_type)), recompile: None });
                        break;  // End the block
                    }
                    // Side-exit send fallbacks while tracing to avoid FLAG_FINISH breaking throw TAG_RETURN semantics
                    if unsafe { rb_zjit_iseq_tracing_currently_enabled() } {
                        fun.push_insn(block, Insn::SideExit { state: exit_id, reason: Box::new(SideExitReason::SendWhileTracing), recompile: None });
                        break;
                    }
                    let block_arg = (flags & VM_CALL_ARGS_BLOCKARG) != 0;

                    let args = state.stack_pop_n(crate::profile::num_arguments_on_stack(cd))?;
                    let recv = state.stack_pop()?;
                    let block_handler = if !blockiseq.is_null() {
                        Some(BlockHandler::BlockIseq(blockiseq))
                    } else if block_arg {
                        Some(BlockHandler::BlockArg)
                    } else {
                        None
                    };
                    let lengths = fun.caller_splat_lengths(call_info, recv, exit_id, &profiles);
                    let caller_splat_length = if lengths.len() == 1 { Some(lengths[0]) } else { None };
                    // Spill once for all arms in the polymorphic dispatch tree
                    let send_state = spill_locals_for_block(fun, &mut profiles, block, blockiseq, &exit_state, exit_id, ep_escaped);
                    if let Some(summary) = fun.polymorphic_summary(&profiles, recv, exit_id) {
                        let join_block = fun.new_block(insn_idx);
                        let join_param = fun.push_insn(join_block, Insn::Param);
                        for (expected, buckets) in polymorphic_arms(&summary) {
                            let iftrue_block = fun.new_block(insn_idx);
                            let fall_through = fun.new_block(insn_idx);
                            fun.push_insn(block, Insn::CondBranchHasType(Box::new(CondBranchHasTypeData {
                                val: recv,
                                expected,
                                if_true: BranchEdge { target: iftrue_block, args: vec![] },
                                if_false: BranchEdge { target: fall_through, args: vec![] }
                            })));
                            block = fall_through;
                            // Take a fresh Snapshot rather than
                            // reusing exit_id so type specialization resolves the receiver from
                            // its refined, exact type instead of the polymorphic profile that is
                            // keyed at exit_id.
                            let snapshot = fun.push_insn(iftrue_block, Insn::Snapshot { state: Box::new(fun.frame_state(send_state)) });
                            // Keep the other operands' profile entries visible at the fresh
                            // Snapshot so the specialized send can still see argument profiles
                            // (e.g. Array#[] needs a Fixnum-profiled index to be inlined). The
                            // receiver's polymorphic entry is dropped and, when this arm stands
                            // for exactly one profiled type, replaced by a monomorphic entry for
                            // it, so type_specialize sees the shape (e.g. for attr_reader).
                            // TODO(max): Specialize for polymorphic shape within a type
                            profiles.copy_entries_except(exit_id, snapshot, recv, fun);
                            if let [profiled_type] = buckets[..] {
                                profiles.add_entry(snapshot, recv, TypeDistributionSummary::monomorphic(profiled_type));
                            }
                            let refined_recv = fun.push_insn(iftrue_block, Insn::RefineType { val: recv, new_type: expected });
                            let send = fun.push_insn(iftrue_block, Insn::Send { recv: refined_recv, cd, block: block_handler, args: args.clone(), caller_splat_length, state: snapshot, reason: Uncategorized(opcode.into()) });
                            fun.push_insn(iftrue_block, Insn::Jump(BranchEdge { target: join_block, args: vec![send] }));
                        }
                        // In the fallthrough case, do a generic interpreter send and then join.
                        let reason = SendPolymorphicFallback;
                        let send = fun.push_insn(block, Insn::Send { recv, cd, block: block_handler, args, caller_splat_length, state: send_state, reason });
                        fun.push_insn(block, Insn::Jump(BranchEdge { target: join_block, args: vec![send] }));
                        state.stack_push(join_param);
                        // Continue compilation from the join block at the next instruction.
                        block = join_block;
                    } else {
                        // Maybe monomorphic; handled in type_specialize
                        let send = fun.push_insn(block, Insn::Send { recv, cd, block: block_handler, args, caller_splat_length, state: send_state, reason: Uncategorized(opcode.into()) });
                        state.stack_push(send);
                    }

                    // If the callee turns out to be a C method, it catches a non-local `return` from
                    // the block that returns from this frame and returns Qundef instead. Then return
                    // the caught value from this frame. See rb_zjit_ccall_catching_throw(). For other
                    // callees, the check is folded away since they don't return Qundef.
                    if let Some(BlockHandler::BlockIseq(blockiseq)) = block_handler {
                        let send_insn_idx = exit_state.insn_idx() as u32;
                        if cfunc_call_catches_return(iseq, send_insn_idx, blockiseq) {
                            fun.catch_return_sites.insert((iseq, send_insn_idx));
                            let result = state.stack_top()?;
                            let undef = fun.push_insn(block, Insn::Const { val: Const::Value(Qundef) });
                            let caught = fun.push_insn(block, Insn::IsBitEqual { left: result, right: undef });
                            let return_block = fun.new_block(insn_idx);
                            let fall_through = fun.new_block(insn_idx);
                            fun.push_insn(block, Insn::CondBranch {
                                val: caught,
                                if_true: BranchEdge { target: return_block, args: vec![] },
                                if_false: BranchEdge { target: fall_through, args: vec![] },
                            });
                            // Take the value that the helper left in ec->errinfo
                            let ec = fun.load_ec(return_block);
                            let val = fun.load_field(return_block, ec, FieldName::errinfo, RUBY_OFFSET_EC_ERRINFO, types::BasicObject);
                            let nil = fun.push_insn(return_block, Insn::Const { val: Const::Value(Qnil) });
                            fun.push_insn(return_block, Insn::StoreField { recv: ec, id: FieldName::errinfo, offset: RUBY_OFFSET_EC_ERRINFO, val: nil, num_bits: 64 });
                            // Like `leave` but without CheckInterrupts, whose side exit would resume after the call.
                            match mode {
                                AddIseqMode::Standalone | AddIseqMode::Resume { .. } => {
                                    fun.push_insn(return_block, Insn::Return { val });
                                }
                                AddIseqMode::Inlined { return_block: inlined_return_block, .. } => {
                                    fun.push_insn(return_block, Insn::Jump(BranchEdge { target: inlined_return_block, args: vec![val] }));
                                }
                            }
                            block = fall_through;
                            let refined = fun.push_insn(block, Insn::RefineType { val: result, new_type: types::BasicObject });
                            state.replace(result, refined);
                        }
                    }

                    if let Some(BlockHandler::BlockIseq(blockiseq)) = block_handler {
                        // Reload locals that may have been modified by the blockiseq.
                        fun.reload_locals_modified_by_block(block, iseq, blockiseq, &mut state, ep_escaped);
                    }
                }
                YARVINSN_sendforward => {
                    let cd: *const rb_call_data = get_arg(pc, 0).as_ptr();
                    let blockiseq: IseqPtr = get_arg(pc, 1).as_iseq();
                    let call_info = unsafe { (*cd).ci };
                    let flags = unsafe { rb_vm_ci_flag(call_info) };
                    let forwarding = (flags & VM_CALL_FORWARDING) != 0;
                    if let Err(call_type) = unhandled_call_type(flags) {
                        // Can't handle the call type; side-exit into the interpreter
                        fun.push_insn(block, Insn::SideExit { state: exit_id, reason: Box::new(SideExitReason::UnhandledCallType(call_type)), recompile: None });
                        break;  // End the block
                    }
                    // Side-exit send fallbacks while tracing to avoid FLAG_FINISH breaking throw TAG_RETURN semantics
                    if unsafe { rb_zjit_iseq_tracing_currently_enabled() } {
                        fun.push_insn(block, Insn::SideExit { state: exit_id, reason: Box::new(SideExitReason::SendWhileTracing), recompile: None });
                        break;
                    }
                    let argc = unsafe { vm_ci_argc((*cd).ci) };

                    let args = state.stack_pop_n(argc as usize + usize::from(forwarding))?;
                    let recv = state.stack_pop()?;
                    // Put locals accessed by the block into frame memory before the call.
                    let send_state = spill_locals_for_block(fun, &mut profiles, block, blockiseq, &exit_state, exit_id, ep_escaped);
                    let send_forward = fun.push_insn(block, Insn::SendForward { recv, cd, blockiseq, args, state: send_state, reason: SendForwardNotSpecialized });
                    state.stack_push(send_forward);

                    if !blockiseq.is_null() {
                        // Reload locals that may have been modified by the blockiseq.
                        fun.reload_locals_modified_by_block(block, iseq, blockiseq, &mut state, ep_escaped);
                    }
                }
                YARVINSN_invokesuper => {
                    let cd: *const rb_call_data = get_arg(pc, 0).as_ptr();
                    let call_info = unsafe { (*cd).ci };
                    let flags = unsafe { rb_vm_ci_flag(call_info) };
                    if let Err(call_type) = unhandled_call_type(flags) {
                        // Can't handle tailcall; side-exit into the interpreter
                        fun.push_insn(block, Insn::SideExit { state: exit_id, reason: Box::new(SideExitReason::UnhandledCallType(call_type)), recompile: None });
                        break;  // End the block
                    }
                    // Side-exit send fallbacks while tracing to avoid FLAG_FINISH breaking throw TAG_RETURN semantics
                    if unsafe { rb_zjit_iseq_tracing_currently_enabled() } {
                        fun.push_insn(block, Insn::SideExit { state: exit_id, reason: Box::new(SideExitReason::SendWhileTracing), recompile: None });
                        break;
                    }
                    let args = state.stack_pop_n(crate::profile::num_arguments_on_stack(cd))?;
                    let recv = state.stack_pop()?;
                    let blockiseq: IseqPtr = get_arg(pc, 1).as_ptr();
                    // Put locals accessed by the block into frame memory before the call.
                    let send_state = spill_locals_for_block(fun, &mut profiles, block, blockiseq, &exit_state, exit_id, ep_escaped);
                    let result = fun.push_insn(block, Insn::InvokeSuper { recv, cd, blockiseq, args, state: send_state, reason: Uncategorized(opcode.into()) });
                    state.stack_push(result);

                    if !blockiseq.is_null() {
                        // Reload locals that may have been modified by the blockiseq.
                        fun.reload_locals_modified_by_block(block, iseq, blockiseq, &mut state, ep_escaped);
                    }
                }
                YARVINSN_invokesuperforward => {
                    let cd: *const rb_call_data = get_arg(pc, 0).as_ptr();
                    let blockiseq: IseqPtr = get_arg(pc, 1).as_iseq();
                    let call_info = unsafe { (*cd).ci };
                    let flags = unsafe { rb_vm_ci_flag(call_info) };
                    let forwarding = (flags & VM_CALL_FORWARDING) != 0;
                    if let Err(call_type) = unhandled_call_type(flags) {
                        // Can't handle tailcall; side-exit into the interpreter
                        fun.push_insn(block, Insn::SideExit { state: exit_id, reason: Box::new(SideExitReason::UnhandledCallType(call_type)), recompile: None });
                        break;  // End the block
                    }
                    // Side-exit send fallbacks while tracing to avoid FLAG_FINISH breaking throw TAG_RETURN semantics
                    if unsafe { rb_zjit_iseq_tracing_currently_enabled() } {
                        fun.push_insn(block, Insn::SideExit { state: exit_id, reason: Box::new(SideExitReason::SendWhileTracing), recompile: None });
                        break;
                    }
                    let argc = unsafe { vm_ci_argc((*cd).ci) };
                    let args = state.stack_pop_n(argc as usize + usize::from(forwarding))?;
                    let recv = state.stack_pop()?;
                    // Put locals accessed by the block into frame memory before the call.
                    let send_state = spill_locals_for_block(fun, &mut profiles, block, blockiseq, &exit_state, exit_id, ep_escaped);
                    let result = fun.push_insn(block, Insn::InvokeSuperForward { recv, cd, blockiseq, args, state: send_state, reason: InvokeSuperForwardNotSpecialized });
                    state.stack_push(result);

                    if !blockiseq.is_null() {
                        // Reload locals that may have been modified by the blockiseq.
                        fun.reload_locals_modified_by_block(block, iseq, blockiseq, &mut state, ep_escaped);
                    }
                }
                YARVINSN_invokeblock => {
                    let cd: *const rb_call_data = get_arg(pc, 0).as_ptr();
                    let call_info = unsafe { (*cd).ci };
                    let flags = unsafe { rb_vm_ci_flag(call_info) };
                    if let Err(call_type) = unhandled_call_type(flags) {
                        // Can't handle tailcall; side-exit into the interpreter
                        fun.push_insn(block, Insn::SideExit { state: exit_id, reason: Box::new(SideExitReason::UnhandledCallType(call_type)), recompile: None });
                        break;  // End the block
                    }
                    // Side-exit send fallbacks while tracing to avoid FLAG_FINISH breaking throw TAG_RETURN semantics
                    if unsafe { rb_zjit_iseq_tracing_currently_enabled() } {
                        fun.push_insn(block, Insn::SideExit { state: exit_id, reason: Box::new(SideExitReason::SendWhileTracing), recompile: None });
                        break;
                    }
                    let args = state.stack_pop_n(crate::profile::num_arguments_on_stack(cd))?;

                    // The profiled block handler distribution. All the specializations below
                    // (IFUNC, inline-ISEQ, and polymorphic ISEQ dispatch) key off this summary.
                    let block_handler_summary = payload.profile.get_operand_types(exit_state.insn_idx).and_then(|types| {
                        if let [block_handler_distribution] = types {
                            Some(TypeDistributionSummary::new(block_handler_distribution))
                        } else {
                            None
                        }
                    });

                    // The profile is per callee ISEQ and may describe other callers' blocks.
                    // For a known &proc or &:sym its IFUNC/ISEQ guards would always fail.
                    let inlined_blockarg = matches!(mode, AddIseqMode::Inlined { block: Some(BlockHandler::BlockArgProc(_) | BlockHandler::BlockArgSymbol(_)), .. });

                    // Collect the profiled ISEQ blocks that can be invoked directly with a JIT-to-JIT call.
                    let mut fallback_reason = InvokeBlockNotSpecialized;
                    // The first entry of buckets is the most common type, so it will be inserted to direct_iseqs first too.
                    let mut direct_iseqs: Vec<IseqPtr> = vec![];
                    if let Some(summary) = block_handler_summary.as_ref().filter(|_| !inlined_blockarg) {
                        if can_direct_invoke_block(flags)
                            && (summary.is_monomorphic() || summary.is_polymorphic() || summary.is_skewed_polymorphic()) {
                            for &profiled_type in summary.buckets() {
                                if profiled_type.is_empty() {
                                    break;
                                }
                                let obj = profiled_type.class();
                                if unsafe { rb_IMEMO_TYPE_P(obj, imemo_iseq) == 1 } {
                                    let iseq = obj.as_iseq();
                                    match can_direct_invoke_block_iseq(iseq, args.len(), false) {
                                        // Push an ISEQ that can be dispatched directly, deduplicating direct_iseqs.
                                        Ok(()) => if !direct_iseqs.contains(&iseq) {
                                            direct_iseqs.push(iseq);
                                        }
                                        Err(reason) => fallback_reason = reason,
                                    }
                                }
                            }
                        }
                    }

                    let inlined_known_block = if let AddIseqMode::Inlined { block: Some(BlockHandler::BlockIseq(bi)), .. } = mode {
                        if can_direct_invoke_block(flags)
                            // `blockiseq` is only set for inlined methods, so exit_state.iseq is a method iseq and this is
                            // always 0. That matters because the emit below is guard-free and bakes in both level 0
                            // and *this* frame's block (bi) — sound only when the yield resolves to this exact frame.
                            // Inlined blocks don't set `blockiseq` since their yield resolves to an ancestor frame (level > 0),
                            // whose block is found from the inline caller chain below.
                            && get_lvar_level(exit_state.iseq) == 0 {
                            // Allow a literal block that may `throw`. Its `break` and non-local `return` unwind the
                            // frames like the interpreter, and the iterations that don't throw skip the generic dispatch.
                            match can_direct_invoke_block_iseq(bi, args.len(), true) {
                                Ok(()) => Some(bi),
                                Err(reason) => {
                                    fallback_reason = reason;
                                    None
                                }
                            }
                        } else { None }
                    } else if let AddIseqMode::Inlined { block: None, caller, .. } = mode {
                        // A `yield` in an inlined block goes to the block of its local method frame. If that
                        // frame is an inlined method that was passed a literal block, and the frames in between
                        // are inlined too, PushInlineFrame wrote that block into the frame's EP, so it's known
                        // like `bi` above. This frame isn't in inlined_frames yet, so start from its `yield`.
                        fun.yielded_block_local_frame(iseq, fun.frame_state_ref(caller), None)
                            .filter(|_| can_direct_invoke_block(flags))
                            .and_then(|(local_frame, _)| local_frame.blockiseq)
                            .and_then(|bi| match can_direct_invoke_block_iseq(bi, args.len(), true) {
                                Ok(()) => Some(bi),
                                Err(reason) => {
                                    fallback_reason = reason;
                                    None
                                }
                            })
                    } else { None };

                    let result = if let Some(block_iseq) = inlined_known_block {
                        // An EP escape replaces the block handler with a Proc, so leave the code when
                        // a call before this `yield` may have escaped it. A frame with locals already
                        // has this patch point after every such call. A `yield` from a block reads the
                        // block handler of its local method frame, and the calls in the block and in the
                        // frames between the two aren't followed by a patch point for the method.
                        let ep_may_escape = has_backward_branch
                            || first_ep_escape_idx.is_some_and(|idx| idx.to_usize() < exit_state.insn_idx);
                        let level = get_lvar_level(exit_state.iseq);
                        if level > 0 || (state.locals.is_empty() && ep_may_escape) {
                            let local_iseq = unsafe { rb_get_iseq_body_local_iseq(iseq) };
                            fun.push_insn(block, Insn::PatchPoint { invariant: Invariant::NoEPEscape(local_iseq), state: exit_id });
                        }
                        fun.push_invoke_block_iseq_direct(block, block_iseq, level, args, exit_id)
                    } else if inlined_blockarg {
                        // TODO: Specialize a known BlockArgProc/BlockArgSymbol. InvokeBlockIseqDirect assumes a non-lambda
                        // ISEQ block, so it needs guards on what the Proc wraps.
                        fun.push_insn(block, Insn::InvokeBlock { cd, args, state: exit_id, reason: fallback_reason })
                    } else {
                        let level = get_lvar_level(exit_state.iseq);
                        let (continue_block, result) = if !direct_iseqs.is_empty() {
                            let monomorphic_iseq = block_handler_summary.as_ref().is_some_and(|summary| summary.is_monomorphic());
                            fun.dispatch_invoke_block_iseqs(&direct_iseqs, monomorphic_iseq, block, insn_idx, level, cd, flags, args, exit_id)
                        } else {
                            fun.dispatch_invoke_block_fallback(block, insn_idx, level, None, cd, flags, args, exit_id, fallback_reason)
                        };
                        // Continue compilation from the block the dispatch ended in
                        block = continue_block;
                        result
                    };
                    state.stack_push(result);
                }
                YARVINSN_getglobal => {
                    let id = ID(get_arg(pc, 0).as_u64());
                    let result = fun.push_insn(block, Insn::GetGlobal { id, state: exit_id });
                    state.stack_push(result);
                }
                YARVINSN_setglobal => {
                    let id = ID(get_arg(pc, 0).as_u64());
                    let val = state.stack_pop()?;
                    fun.push_insn(block, Insn::SetGlobal { id, val, state: exit_id });
                }
                YARVINSN_getinstancevariable => {
                    let id = ID(get_arg(pc, 0).as_u64());
                    let ic = get_arg(pc, 1).as_ptr();
                    // ic is in arg 1
                    let summary = fun.profile_summary(&profiles, self_param, exit_id);
                    let self_param = fun.guard_heap(block, self_param, exit_id);
                    // Filter out profiled types we don't care to optimize
                    let profiled_types = summary.buckets().iter().filter(|profiled_type| {
                        // Don't read past the end of the profiled types
                        !profiled_type.is_empty()
                        // Instance variable lookups on immediate values are always nil; don't bother
                        && !profiled_type.flags().is_immediate()
                        // Too-complex shapes use hash tables for ivars;
                        // rb_shape_get_iv_index doesn't work for them.
                        // Let the fallthrough GetIvar handle these.
                        && !profiled_type.shape().is_complex()
                    }).collect::<Vec<_>>();
                    // We might have two objects of class A and B with the same shape; de-duplicate
                    // profiled types by shape. This is just an optimization to reduce code size.
                    let mut profiled_types_unique_shapes = Vec::with_capacity(profiled_types.len());
                    for &profiled_type in profiled_types {
                        if profiled_types_unique_shapes.iter().any(|t: &ProfiledType| t.shape() == profiled_type.shape()) {
                            continue;
                        }
                        profiled_types_unique_shapes.push(profiled_type);
                    }
                    let Some((new_block, result)) = fun.dispatch_getivar(
                        &profiled_types_unique_shapes,
                        block,
                        insn_idx,
                        self_param,
                        id,
                        ic,
                        exit_id,
                        !fun.policy.no_side_exits,
                        Counter::getivar_fallback_no_side_exits,
                    ) else {
                        // Side-exiting unconditionally; end the block
                        break;
                    };
                    block = new_block;
                    state.stack_push(result);
                }
                YARVINSN_setinstancevariable => {
                    let id = ID(get_arg(pc, 0).as_u64());
                    let ic: *const iseq_inline_iv_cache_entry = get_arg(pc, 1).as_ptr();
                    let val = state.stack_pop()?;
                    let unrefined_self_param = self_param;
                    let summary = fun.profile_summary(&profiles, self_param, exit_id);
                    // Filter out profiled types we don't know how to optimize and de-duplicate shapes.
                    let mut seen_shapes = Vec::with_capacity(summary.buckets().len());
                    let mut specs = Vec::with_capacity(summary.buckets().len());
                    let mut unoptimized_reason = None;
                    for &profiled_type in summary.buckets() {
                        if profiled_type.is_empty() {
                            continue;
                        }
                        let shape = if profiled_type.flags().is_immediate() {
                            INVALID_SHAPE_ID
                        } else {
                            profiled_type.shape()
                        };
                        if seen_shapes.contains(&shape) {
                            continue;
                        }
                        seen_shapes.push(shape);
                        match fun.prepare_optimized_setivar(id, profiled_type) {
                            Ok(spec) => specs.push(spec),
                            Err(counter) => {
                                unoptimized_reason.get_or_insert(counter);
                            },
                        }
                    }
                    if !specs.is_empty() || unoptimized_reason.is_none() {
                        self_param = fun.guard_heap(block, self_param, exit_id);
                    }
                    let Some(new_block) = fun.dispatch_setivar(
                        &specs,
                        unoptimized_reason,
                        block,
                        insn_idx,
                        self_param,
                        id,
                        ic,
                        val,
                        exit_id,
                        !fun.policy.no_side_exits,
                        Counter::setivar_fallback_no_side_exits,
                    ) else {
                        // Side-exiting unconditionally; end the block.
                        break;
                    };
                    block = new_block;
                    // SetIvar will raise if self is an immediate. If it raises, we will have
                    // exited JIT code. So upgrade the type within JIT code to a heap object.
                    self_param = fun.push_insn(block, Insn::RefineType { val: unrefined_self_param, new_type: types::HeapBasicObject });
                }
                YARVINSN_getclassvariable => {
                    let id = ID(get_arg(pc, 0).as_u64());
                    let ic = get_arg(pc, 1).as_ptr();
                    let result = fun.push_insn(block, Insn::GetClassVar { id, ic, state: exit_id });
                    state.stack_push(result);
                }
                YARVINSN_setclassvariable => {
                    let id = ID(get_arg(pc, 0).as_u64());
                    let ic = get_arg(pc, 1).as_ptr();
                    let val = state.stack_pop()?;
                    fun.push_insn(block, Insn::SetClassVar { id, val, ic, state: exit_id });
                }
                YARVINSN_opt_reverse => {
                    // Reverse the order of the top N stack items.
                    let n = get_arg(pc, 0).as_usize();
                    for i in 0..n/2 {
                        let bottom = state.stack_topn(n - 1 - i)?;
                        let top = state.stack_topn(i)?;
                        state.stack_setn(i, bottom);
                        state.stack_setn(n - 1 - i, top);
                    }
                }
                YARVINSN_newrange => {
                    let flag = RangeType::from(get_arg(pc, 0).as_u32());
                    let high = state.stack_pop()?;
                    let low = state.stack_pop()?;
                    let insn_id = fun.push_insn(block, Insn::NewRange { low, high, flag, state: exit_id });
                    state.stack_push(insn_id);
                }
                YARVINSN_invokebuiltin => {
                    let bf: *const rb_builtin_function = get_arg(pc, 0).as_ptr();
                    let mut args = vec![];
                    for _ in 0..unsafe { (*bf).argc } {
                        args.push(state.stack_pop()?);
                    }
                    args.push(self_param);
                    args.reverse();

                    // Check if this builtin is annotated
                    let return_type = ZJITState::get_method_annotations()
                        .get_builtin_return_type(bf);

                    let builtin_attrs = unsafe { rb_jit_iseq_builtin_attrs(iseq) };
                    let leaf = builtin_attrs & BUILTIN_ATTR_LEAF != 0;

                    let insn_id = fun.try_inline_invoke_builtin(block, Insn::InvokeBuiltin {
                        bf,
                        recv: self_param,
                        args,
                        state: exit_id,
                        leaf,
                        return_type,
                    });
                    state.stack_push(insn_id);
                }
                YARVINSN_opt_invokebuiltin_delegate |
                YARVINSN_opt_invokebuiltin_delegate_leave => {
                    let bf: *const rb_builtin_function = get_arg(pc, 0).as_ptr();
                    let argc = unsafe { (*bf).argc } as usize;
                    let index = get_arg(pc, 1).as_usize();

                    let mut args = vec![self_param];
                    for &local in state.locals().skip(index).take(argc) {
                        args.push(local);
                    }

                    // Check if this builtin is annotated
                    let return_type = ZJITState::get_method_annotations()
                        .get_builtin_return_type(bf);

                    let builtin_attrs = unsafe { rb_jit_iseq_builtin_attrs(iseq) };
                    let leaf = builtin_attrs & BUILTIN_ATTR_LEAF != 0;

                    let insn_id = fun.try_inline_invoke_builtin(block, Insn::InvokeBuiltin {
                        bf,
                        recv: self_param,
                        args,
                        state: exit_id,
                        leaf,
                        return_type,
                    });
                    state.stack_push(insn_id);
                }
                YARVINSN_objtostring => {
                    let cd: *const rb_call_data = get_arg(pc, 0).as_ptr();
                    let argc = crate::profile::num_arguments_on_stack(cd);
                    assert_eq!(0, argc, "objtostring should not have args");
                    let recv = state.stack_pop()?;
                    // TODO(max): Handle polymorphic profiles
                    let result = if let Some(profiled_type) = fun.monomorphic_summary(&profiles, recv, exit_id) {
                        if profiled_type.is_string() {
                            // TODO(max): Do we need PatchPoint? We are checking T_STRING-ness.
                            fun.push_insn(block, Insn::PatchPoint { invariant: Invariant::NoSingletonClass { klass: profiled_type.class() }, state: exit_id });
                            fun.guard_type_recompile(block, recv, types::String, exit_id, Recompile)
                        } else if let Some(str) = fun.try_objtostring_cfunc(block, recv, profiled_type, cd, exit_id) {
                            str
                        } else {
                            let recv = fun.push_insn(block, Insn::GuardType { val: recv, guard_type: Type::from_profiled_type(profiled_type), state: exit_id, recompile: None });
                            fun.push_insn(block, Insn::Send { recv, cd, block: None, args: vec![], caller_splat_length: None, state: exit_id, reason: ObjToStringNotString })
                        }
                    } else {
                        let iftrue_block = fun.new_block(insn_idx);
                        let mut iffalse_block = fun.new_block(insn_idx);
                        let join_block = fun.new_block(insn_idx);
                        fun.push_insn(block, Insn::CondBranchHasType(Box::new(CondBranchHasTypeData {
                            val: recv,
                            expected: types::String,
                            if_true: BranchEdge { target: iftrue_block, args: vec![] },
                            if_false: BranchEdge { target: iffalse_block, args: vec![] }
                        })));
                        // true block
                        let refined = fun.push_insn(iftrue_block, Insn::RefineType { val: recv, new_type: types::String });
                        fun.push_insn(iftrue_block, Insn::Jump(BranchEdge { target: join_block, args: vec![refined] }));
                        if let Some(summary) = fun.polymorphic_summary(&profiles, recv, exit_id) {
                            for (expected, buckets) in polymorphic_arms(&summary) {
                                if buckets[0].is_string() {
                                    continue;
                                }
                                let arm_block = fun.new_block(insn_idx);
                                let refined = fun.push_insn(arm_block, Insn::RefineType { val: recv, new_type: expected });
                                if let Some(str) = fun.try_objtostring_cfunc(arm_block, refined, buckets[0], cd, exit_id) {
                                    let next_block = fun.new_block(insn_idx);
                                    fun.push_insn(iffalse_block, Insn::CondBranchHasType(Box::new(CondBranchHasTypeData {
                                        val: recv,
                                        expected,
                                        if_true: BranchEdge { target: arm_block, args: vec![] },
                                        if_false: BranchEdge { target: next_block, args: vec![] }
                                    })));
                                    fun.push_insn(arm_block, Insn::Jump(BranchEdge { target: join_block, args: vec![str] }));
                                    iffalse_block = next_block;
                                }
                            }
                        }
                        // false block
                        let refined = fun.push_insn(iffalse_block, Insn::RefineType { val: recv, new_type: types::NotString });
                        let send = fun.push_insn(iffalse_block, Insn::Send { recv: refined, cd, block: None, args: vec![], caller_splat_length: None, state: exit_id, reason: ObjToStringNotString });
                        fun.push_insn(iffalse_block, Insn::Jump(BranchEdge { target: join_block, args: vec![send] }));
                        // join block
                        block = join_block;
                        fun.push_insn(join_block, Insn::Param)
                    };
                    state.stack_push(result);
                }
                YARVINSN_anytostring => {
                    let str = state.stack_pop()?;
                    let val = state.stack_pop()?;

                    // Mirror logic of rb_obj_as_string_result() (`anytostring` in insns.def)
                    let iftrue_block = fun.new_block(insn_idx);
                    let iffalse_block = fun.new_block(insn_idx);
                    let join_block = fun.new_block(insn_idx);
                    fun.push_insn(block, Insn::CondBranchHasType(Box::new(CondBranchHasTypeData {
                        val: str,
                        expected: types::String,
                        if_true: BranchEdge { target: iftrue_block, args: vec![] },
                        if_false: BranchEdge { target: iffalse_block, args: vec![] }
                    })));
                    // true block
                    let refined = fun.push_insn(iftrue_block, Insn::RefineType { val: str, new_type: types::String });
                    fun.push_insn(iftrue_block, Insn::Jump(BranchEdge { target: join_block, args: vec![refined] }));
                    // false block
                    let anytostring = fun.push_insn(iffalse_block, Insn::AnyToString { val, state: exit_id });
                    fun.push_insn(iffalse_block, Insn::Jump(BranchEdge { target: join_block, args: vec![anytostring] }));
                    // join block
                    block = join_block;
                    let result = fun.push_insn(join_block, Insn::Param);
                    state.stack_push(result);
                }
                YARVINSN_getspecial => {
                    let key = get_arg(pc, 0).as_u64();
                    let svar = get_arg(pc, 1).as_u64();

                    if svar == 0 {
                        // TODO: Handle non-backref
                        fun.push_insn(block, Insn::SideExit { state: exit_id, reason: Box::new(SideExitReason::UnknownSpecialVariable(key)), recompile: None });
                        // End the block
                        break;
                    } else if svar & 0x01 != 0 {
                        // Handle symbol backrefs like $&, $`, $', $+
                        let shifted_svar: u8 = (svar >> 1).try_into().unwrap();
                        let symbol_type = SpecialBackrefSymbol::try_from(shifted_svar).expect("invalid backref symbol");
                        let result = fun.push_insn(block, Insn::GetSpecialSymbol { symbol_type, state: exit_id });
                        state.stack_push(result);
                    } else {
                        // Handle number backrefs like $1, $2, $3
                        let result = fun.push_insn(block, Insn::GetSpecialNumber { nth: svar, state: exit_id });
                        state.stack_push(result);
                    }
                }
                YARVINSN_expandarray => {
                    let num = get_arg(pc, 0).as_u64();
                    let flag = get_arg(pc, 1).as_u64();
                    if flag != 0 && flag != 1 {
                        // Post arguments (0x02 and 0x03) are not supported.
                        fun.push_insn(block, Insn::SideExit { state: exit_id, reason: Box::new(SideExitReason::UnhandledYARVInsn(opcode)), recompile: None });
                        break;  // End the block
                    }
                    let val = state.stack_pop()?;
                    let is_splat = flag & 0x01 != 0;
                    let static_nil = matches!(fun.find(val), Insn::Const { val: Const::Value(v) } if v == Qnil);
                    // e.g. the ISEQ's (GC-hidden) literal Array pushed by `putobject` for `a, b = 1, 2`
                    let static_array = matches!(fun.find(val), Insn::Const { val: Const::Value(v) }
                        if !v.special_const_p() && unsafe { RB_TYPE_P(v, RUBY_T_ARRAY) });
                    let profiled_type = if fun.policy.no_side_exits || static_nil || static_array { None } else {
                        fun.monomorphic_summary(&profiles, val, exit_id).map(Type::from_profiled_type)
                    };
                    if (static_nil || profiled_type.is_some_and(|ty| ty.is_subtype(types::NilClass)))
                        && fun.assume_nil_has_no_to_ary(block, exit_id) {
                        // Like the interpreter, nil (which has no #to_ary) is expanded as [nil].
                        if !static_nil {
                            fun.push_insn(block, Insn::GuardType { val, guard_type: types::NilClass, state: exit_id, recompile: Some(Recompile) });
                        }
                        if is_splat {
                            // `*a = nil` makes a = [nil]
                            let elements = if num == 0 { vec![fun.push_insn(block, Insn::Const { val: Const::Value(Qnil) })] } else { vec![] };
                            let rest = fun.push_insn(block, Insn::NewArray { elements, state: exit_id });
                            state.stack_push(rest);
                        }
                        for _ in 0..num {
                            let nil = fun.push_insn(block, Insn::Const { val: Const::Value(Qnil) });
                            state.stack_push(nil);
                        }
                    } else {
                        let array = if static_array {
                            val
                        } else if profiled_type.is_some_and(|ty| ty.is_subtype(types::ArrayExact)) {
                            fun.push_insn(block, Insn::GuardType { val, guard_type: types::ArrayExact, state: exit_id, recompile: Some(Recompile) })
                        } else {
                            // Polymorphic, non-Array, or unprofiled: convert the operand like vm_expandarray.
                            fun.push_insn(block, Insn::ExpandArrayToAry { val, state: exit_id })
                        };
                        let length = fun.push_insn(block, Insn::ArrayLength { array });
                        // Build the rest Array as in vm_expandarray's normal-path is_splat branch:
                        // rb_ary_new() when num > len, otherwise rb_ary_new4(len - num, ptr + num).
                        if is_splat {
                            let rest = fun.push_insn(block, Insn::NewArray { elements: vec![], state: exit_id });
                            let start = fun.push_insn(block, Insn::Const { val: Const::CInt64(num.try_into().unwrap()) });
                            let one = fun.push_insn(block, Insn::Const { val: Const::CInt64(1) });
                            let loop_block = fun.new_block(insn_idx);
                            let body_block = fun.new_block(insn_idx);
                            let join_block = fun.new_block(insn_idx);
                            fun.push_insn(block, Insn::Jump(BranchEdge { target: loop_block, args: vec![start] }));

                            let index = fun.push_insn(loop_block, Insn::Param);
                            let in_bounds = fun.push_insn(loop_block, Insn::IntLt { left: index, right: length });
                            // Continue copying into the rest Array while source elements remain.
                            fun.push_insn(loop_block, Insn::CondBranch {
                                val: in_bounds,
                                if_true: BranchEdge { target: body_block, args: vec![] },
                                if_false: BranchEdge { target: join_block, args: vec![] },
                            });

                            let element = fun.push_insn(body_block, Insn::ArrayAref { array, index });
                            fun.push_insn(body_block, Insn::ArrayPush { array: rest, val: element, state: exit_id });
                            // index < array length <= ARY_MAX_SIZE < i64::MAX, so this cannot overflow.
                            let next_index = fun.push_insn(body_block, Insn::IntAdd { left: index, right: one });
                            fun.push_insn(body_block, Insn::Jump(BranchEdge { target: loop_block, args: vec![next_index] }));

                            block = join_block;
                            state.stack_push(rest);
                        }
                        for i in (0..num).rev() {
                            let index = fun.push_insn(block, Insn::Const { val: Const::CInt64(i.try_into().unwrap()) });
                            let element = fun.push_insn(block, Insn::ArrayArefChecked { array, index, length });
                            state.stack_push(element);
                        }
                    }
                }
                _ => {
                    // Unhandled opcode; side-exit into the interpreter
                    fun.push_insn(block, Insn::SideExit { state: exit_id, reason: Box::new(SideExitReason::UnhandledYARVInsn(opcode)), recompile: None });
                    break;  // End the block
                }
            }

            // Patch point right after the call rather than lazily at the next local access:
            // a lazy flag needs dataflow to be correct at merge points and can emit duplicates.
            if !ep_escaped && !state.locals.is_empty() && insn_idx < iseq_size
                && invalidates_locals(opcode, unsafe { pc.offset(1) }) {
                fun.gen_post_send_no_ep_escape_patch_point(block, &state, insn_idx);
            }

            if insn_idx_to_block.contains_key(&insn_idx) {
                let target = insn_idx_to_block[&insn_idx];
                fun.push_insn(block, Insn::Jump(BranchEdge { target, args: state.as_args(self_param) }));
                queue.push_back((state.locals.len(), state.stack_size(), target, insn_idx));
                break;  // End the block
            }
        }
    }

    if matches!(mode, AddIseqMode::Standalone | AddIseqMode::Resume { .. }) {
        // Populate the entries superblock with an Entries instruction targeting all entry blocks
        fun.seal_entries();

        fun.set_param_types();
        fun.infer_types();

        match get_option!(dump_hir_init) {
            Some(DumpHIR::WithoutSnapshot) => print_hir_dump("Initial HIR", &FunctionPrinter::without_snapshot(fun)),
            Some(DumpHIR::All) => print_hir_dump("Initial HIR", &FunctionPrinter::with_snapshot(fun)),
            Some(DumpHIR::Debug) => print_hir_dump("Initial HIR", &format_args!("{:#?}", fun)),
            None => {},
        }
    }
    if matches!(mode, AddIseqMode::Inlined { .. }) {
        // Materialized inlined frames also need fresh interpreter profiles.
        reset_profiles_remaining(iseq);
    }

    Ok(AddIseqResult { body_entry_block, profiles })
}

/// Compile the entry_block of a resumed frame. It loads every local from the frame's EP and the
/// operand stack from its SP, since the frame may be resumed at any instruction.
fn compile_resume_entry_block(fun: &mut Function, insn_idx: u16, stack_size: u8, target_block: BlockId) -> FrameState {
    let entry_block = fun.entry_block;
    fun.push_insn(entry_block, Insn::ResumeEntryPoint { insn_idx, stack_size });

    let iseq = fun.iseq;
    let self_param = fun.load_self(entry_block);
    let mut entry_state = FrameState::new(iseq);
    entry_state.insn_idx = insn_idx.into();
    entry_state.pc = unsafe { rb_iseq_pc_at_idx(iseq, insn_idx.into()) };

    let ep = fun.get_ep(entry_block, 0);
    for local_idx in 0..num_locals(iseq) {
        let ep_offset = local_idx_to_ep_offset(iseq, local_idx);
        let ep_offset = u32::try_from(ep_offset)
            .unwrap_or_else(|_| panic!("Could not convert ep_offset {ep_offset} to u32"));
        let local = fun.get_local_from_ep(entry_block, iseq, ep, ep_offset, 0, types::BasicObject);
        entry_state.locals.push(local);
    }

    // The resume entry point moves the SP register to the bottom of the operand stack.
    if stack_size > 0 {
        let sp = fun.load_sp(entry_block);
        for stack_idx in 0..u16::from(stack_size) {
            let offset = SIZEOF_VALUE_I32 * i32::from(stack_idx);
            let val = fun.load_field(entry_block, sp, FieldName::Stack(stack_idx), offset, types::BasicObject);
            entry_state.stack_push(val);
        }
    }

    if get_option!(stats) {
        fun.count_iseq_calls(entry_block);
    }
    fun.push_insn(entry_block, Insn::Jump(BranchEdge { target: target_block, args: entry_state.as_args(self_param) }));
    entry_state
}

/// Compile an entry_block for the interpreter
fn compile_entry_block(fun: &mut Function, jit_entry_insns: &[u32], insn_idx_to_block: &HashMap<u32, BlockId>) {
    let mut entry_block = fun.entry_block;
    let (self_param, entry_state) = compile_entry_state(fun);
    let mut pc: Option<InsnId> = None;
    let &all_opts_passed_insn_idx = jit_entry_insns.last().unwrap();

    if get_option!(stats) {
        fun.count_iseq_calls(entry_block);
    }

    // Check-and-jump for each missing optional PC
    let mut iter = jit_entry_insns.iter().peekable();
    while let Some(&jit_entry_insn) = iter.next() {
        if jit_entry_insn == all_opts_passed_insn_idx {
            continue;
        }
        let target_block = insn_idx_to_block.get(&jit_entry_insn)
            .copied()
            .expect("we make a block for each jump target and \
                     each entry in the ISEQ opt_table is a jump target");
        // Load PC once at the start of the block, shared among all cases
        let pc = *pc.get_or_insert_with(|| fun.load_pc(entry_block));
        let expected_pc = fun.push_insn(entry_block, Insn::Const {
            val: Const::CPtr(unsafe { rb_iseq_pc_at_idx(fun.iseq, jit_entry_insn) } as *const u8),
        });
        let test_id = fun.push_insn(entry_block, Insn::IsBitEqual { left: pc, right: expected_pc });

        let next_insn_idx = **iter.peek().expect("last entry is skipped so there is always a next");
        let fall_through = fun.new_block(next_insn_idx);

        fun.push_insn(entry_block, Insn::CondBranch {
            val: test_id,
            if_true: BranchEdge { target: target_block, args: entry_state.as_args(self_param) },
            if_false: BranchEdge { target: fall_through, args: vec![] }
        });
        entry_block = fall_through;
    }

    // Terminate the block with a jump to the block with all optionals passed
    let target_block = insn_idx_to_block.get(&all_opts_passed_insn_idx)
        .copied()
        .expect("we make a block for each jump target and \
                 each entry in the ISEQ opt_table is a jump target");
    fun.push_insn(entry_block, Insn::Jump(BranchEdge { target: target_block, args: entry_state.as_args(self_param) }));
}

/// Compile initial locals for an entry_block for the interpreter
fn compile_entry_state(fun: &mut Function) -> (InsnId, FrameState) {
    let entry_block = fun.entry_block;
    fun.push_insn(entry_block, Insn::EntryPoint { jit_entry_idx: None });

    let iseq = fun.iseq;
    let params = unsafe { iseq.params() };
    let param_size = params.size.to_usize();
    let rest_param_idx = iseq_rest_param_idx(params);

    let self_param = fun.load_self(entry_block);
    let mut entry_state = FrameState::new(iseq);
    // If the ISEQ does not escape EP, we can assume EP + 1 == SP
    // TODO: This should maybe also consider if the EP has historically been escaped in this iseq.
    // (see: https://github.com/Shopify/ruby/issues/774)
    let use_sp = !iseq_ep_starts_escaped(iseq);
    let mut base: Option<InsnId> = None;
    for local_idx in 0..num_locals(iseq) {
        if local_idx < param_size {
            let ep_offset = local_idx_to_ep_offset(iseq, local_idx);
            let ep_offset_u32 = u32::try_from(ep_offset)
                .unwrap_or_else(|_| panic!("Could not convert ep_offset {ep_offset} to u32"));
            let return_type = if Some(local_idx as i32) == rest_param_idx {
                types::ArrayExact
            } else {
                types::BasicObject
            };
            let recv = *base.get_or_insert_with(|| {
                if use_sp { fun.load_sp(entry_block) } else { fun.get_ep(entry_block, 0) }
            });
            let val = if use_sp {
                fun.get_local_from_sp(entry_block, iseq, recv, ep_offset_u32, return_type)
            } else {
                fun.get_local_from_ep(entry_block, iseq, recv, ep_offset_u32, 0, return_type)
            };
            entry_state.locals.push(val);
        } else {
            entry_state.locals.push(fun.push_insn(entry_block, Insn::Const { val: Const::Value(Qnil) }));
        }
    }
    (self_param, entry_state)
}

/// Compile a jit_entry_block
fn compile_jit_entry_block(fun: &mut Function, jit_entry_idx: usize, target_block: BlockId) {
    let jit_entry_block = fun.jit_entry_blocks[jit_entry_idx];
    fun.push_insn(jit_entry_block, Insn::EntryPoint { jit_entry_idx: Some(jit_entry_idx) });

    // Prepare entry_state with basic block params
    let (self_param, entry_state) = compile_jit_entry_state(fun, jit_entry_block, jit_entry_idx);

    if get_option!(stats) {
        fun.count_iseq_calls(jit_entry_block);
    }
    // Jump to target_block
    fun.push_insn(jit_entry_block, Insn::Jump(BranchEdge { target: target_block, args: entry_state.as_args(self_param) }));
}

/// Compile params and initial locals for a jit_entry_block
fn compile_jit_entry_state(fun: &mut Function, jit_entry_block: BlockId, jit_entry_idx: usize) -> (InsnId, FrameState) {
    let iseq = fun.iseq;
    let params = unsafe { iseq.params() };
    let param_size = params.size.to_usize();
    let opt_num: usize = params.opt_num.try_into().expect("iseq param opt_num >= 0");
    let lead_num: usize = params.lead_num.try_into().expect("iseq param lead_num >= 0");
    let passed_opt_num = jit_entry_idx;
    // We don't need to check iseq_ep_starts_escaped() because we
    // don't compile JIT entries for ISEQ_TYPE_MAIN/ISEQ_TYPE_EVAL.
    let seen_ep_escape = iseq_seen_ep_escape(iseq);

    let mut arg_idx: u32 = 0;
    // For `def` methods on classes that can only produce heap (non-immediate)
    // instances, `self` is a HeapBasicObject. See `iseq_self_is_heap_object`.
    let self_type = if fun.self_is_heap_object { types::HeapBasicObject } else { types::BasicObject };
    let self_param = fun.push_insn(jit_entry_block, Insn::LoadArg { idx: arg_idx, id: FieldName::SelfParam, val_type: self_type });
    arg_idx += 1;
    let mut entry_state = FrameState::new(iseq);
    let mut ep: Option<InsnId> = None;
    for local_idx in 0..num_locals(iseq) {
        let local = if (lead_num + passed_opt_num..lead_num + opt_num).contains(&local_idx) {
            // Omitted optionals are locals, so they start as nils before their code run
            fun.push_insn(jit_entry_block, Insn::Const { val: Const::Value(Qnil) })
        } else if local_idx < param_size {
            let id = unsafe { rb_zjit_local_id(iseq, local_idx.try_into().unwrap()) };
            let local = fun.push_insn(jit_entry_block, Insn::LoadArg { idx: arg_idx, id: id.into(), val_type: types::BasicObject });
            arg_idx += 1;
            local
        } else {
            fun.push_insn(jit_entry_block, Insn::Const { val: Const::Value(Qnil) })
        };
        entry_state.locals.push(local);

        // Once an ISEQ has escaped EP, HIR getlocal may need to read from the
        // VM frame instead of FrameState. Direct JIT-to-JIT entry passes locals
        // as C arguments, so initialize the frame slots here before such reads.
        if seen_ep_escape {
            let ep_offset = local_idx_to_ep_offset(iseq, local_idx);
            let local_id = unsafe { rb_zjit_local_id(iseq, local_idx.try_into().unwrap()) };
            let ep = *ep.get_or_insert_with(|| fun.get_ep(jit_entry_block, 0));
            fun.push_insn(jit_entry_block, Insn::StoreField {
                recv: ep,
                id: local_id.into(),
                offset: -(SIZEOF_VALUE_I32 * ep_offset),
                val: local,
                num_bits: types::BasicObject.num_bits(),
            });
        }
    }
    (self_param, entry_state)
}

pub struct Dominators {
    /// Immediate dominator for each block, indexed by BlockId.
    /// idom(root) = root (self-loop is sentinel), idom[unreachable] == IDOM_NONE.
    idoms: Vec<BlockId>,
    cfi: ControlFlowInfo,
}

/// Sentinel value for "no idom computed yet".
const IDOM_NONE: BlockId = BlockId(u32::MAX);

impl Dominators {
    pub fn new(f: &Function) -> Self {
        let cfi = ControlFlowInfo::new(f);
        Self::with_cfi(f, cfi)
    }

    /// Compute immediate dominators using the "engineered algorithm" from
    /// Cooper, Harvey & Kennedy, "A Simple, Fast Dominance Algorithm" (2001),
    /// Figure 3: <https://www.cs.tufts.edu/~nr/cs257/archive/keith-cooper/dom14.pdf>
    pub fn with_cfi(f: &Function, cfi: ControlFlowInfo) -> Self {
        let rpo = cfi.reverse_post_order();
        let num_blocks = f.blocks.len();

        // Map BlockId -> RPO index for O(1) lookup in intersect.
        let mut rpo_order = vec![usize::MAX; num_blocks];
        for (idx, &block) in rpo.iter().enumerate() {
            rpo_order[block] = idx;
        }

        // Initialize idom: root's idom is itself, everything else is undefined.
        let mut idoms = vec![IDOM_NONE; num_blocks];
        let root = f.entries_block;
        idoms[root] = root;

        let mut changed = true;
        while changed {
            changed = false;
            for &block in rpo {
                if block == root { continue; }

                // Find the first predecessor that already has an idom computed.
                let preds = cfi.predecessors(block);
                let mut new_idom = IDOM_NONE;
                for &p in preds {
                    if idoms[p] != IDOM_NONE {
                        new_idom = p;
                        break;
                    }
                }
                if new_idom == IDOM_NONE { continue; }

                // Intersect with remaining processed predecessors.
                for &p in preds {
                    if p == new_idom { continue; }
                    if idoms[p] != IDOM_NONE {
                        new_idom = Self::intersect(&idoms, &rpo_order, p, new_idom);
                    }
                }

                if idoms[block] != new_idom {
                    idoms[block] = new_idom;
                    changed = true;
                }
            }
        }

        Self { idoms, cfi }
    }

    /// Walk up the dominator tree from two fingers until they meet.
    /// Uses RPO indices: a node with a *lower* RPO index is *higher* in the tree.
    fn intersect(idoms: &[BlockId], rpo_order: &[usize], mut b1: BlockId, mut b2: BlockId) -> BlockId {
        while b1 != b2 {
            while rpo_order[b1] > rpo_order[b2] {
                b1 = idoms[b1];
            }
            while rpo_order[b2] > rpo_order[b1] {
                b2 = idoms[b2];
            }
        }
        b1
    }

    /// Number the dominator tree in preorder. For each block (indexed by BlockId), return its
    /// preorder index and the largest preorder index in its subtree, so that `a` dominates `b`
    /// iff `pre(a) <= pre(b) <= last(a)`. Unreachable blocks get `(u32::MAX, 0)`, so they neither
    /// dominate nor are dominated by any block.
    pub fn tree_intervals(&self) -> Vec<(u32, u32)> {
        let num_blocks = self.idoms.len();
        let rpo = self.cfi.reverse_post_order();
        // Children of each block in the dominator tree, in RPO
        let mut num_children = vec![0u32; num_blocks + 1];
        for &block in rpo {
            let idom = self.idoms[block];
            if idom != block {
                num_children[idom.0 as usize] += 1;
            }
        }
        let mut child_starts = vec![0u32; num_blocks + 1];
        for idx in 0..num_blocks {
            child_starts[idx + 1] = child_starts[idx] + num_children[idx];
        }
        let mut fill = child_starts.clone();
        let mut children = vec![BlockId(0); child_starts[num_blocks] as usize];
        for &block in rpo {
            let idom = self.idoms[block];
            if idom != block {
                let slot = &mut fill[idom.0 as usize];
                children[*slot as usize] = block;
                *slot += 1;
            }
        }

        let mut intervals = vec![(u32::MAX, 0); num_blocks];
        let Some(&root) = rpo.first() else { return intervals };
        let mut next_pre = 0;
        // (block, whether its children have been pushed)
        let mut stack = Vec::with_capacity(num_blocks * 2);
        stack.push((root, false));
        while let Some((block, visited)) = stack.pop() {
            if visited {
                intervals[block.0 as usize].1 = next_pre - 1;
                continue;
            }
            intervals[block.0 as usize].0 = next_pre;
            next_pre += 1;
            stack.push((block, true));
            let start = child_starts[block.0 as usize] as usize;
            let end = child_starts[block.0 as usize + 1] as usize;
            for &child in children[start..end].iter().rev() {
                stack.push((child, false));
            }
        }
        intervals
    }

    /// Return the immediate dominator of `block`.
    pub fn idom(&self, block: BlockId) -> BlockId {
        self.idoms[block]
    }

    /// Return true if `left` is dominated by `right`.
    pub fn is_dominated_by(&self, left: BlockId, right: BlockId) -> bool {
        if self.idom(left) == IDOM_NONE { return false; }
        let mut block = left;
        loop {
            if block == right { return true; }
            if self.idom(block) == block { return false; }
            block = self.idom(block);
        }
    }

    /// Compute the full dominator set for `block` by walking the idom chain to the root.
    /// Returns dominators sorted by BlockId (ascending). Only used in tests;
    /// production code should use `idom()` or `is_dominated_by()` instead.
    pub fn dominators(&self, block: BlockId) -> Vec<BlockId> {
        let mut doms = Vec::new();
        if self.idom(block) != IDOM_NONE {
            let mut b = block;
            loop {
                doms.push(b);
                if self.idom(b) == b { break; }
                b = self.idom(b);
            }
        }
        doms.sort();
        doms
    }
}

pub struct ControlFlowInfo {
    num_blocks: usize,
    reverse_post_order: Vec<BlockId>,
    /// The successors of block `b` are `successors[successor_ranges[b].0..successor_ranges[b].1]`.
    /// Indexed by BlockId. Unreachable blocks have none.
    successor_ranges: Vec<(u32, u32)>,
    successors: Vec<BlockId>,
    /// The predecessors of block `b` are `predecessors[predecessor_starts[b]..predecessor_starts[b + 1]]`
    predecessor_starts: Vec<u32>,
    predecessors: Vec<BlockId>,
}

impl ControlFlowInfo {
    pub fn new(function: &Function) -> Self {
        let num_blocks = function.num_blocks();
        let reverse_post_order = function.reverse_post_order();

        // Successors of each reachable block, without consecutive duplicates
        let mut successor_ranges = vec![(0u32, 0u32); num_blocks];
        let mut successors: Vec<BlockId> = Vec::with_capacity(reverse_post_order.len() * 2);
        let mut predecessor_starts = vec![0u32; num_blocks + 1];
        for &block_id in &reverse_post_order {
            let start = successors.len();
            for succ_id in function.successors(block_id) {
                if successors.len() > start && *successors.last().unwrap() == succ_id {
                    continue;
                }
                successors.push(succ_id);
                predecessor_starts[succ_id.0 as usize + 1] += 1;
            }
            successor_ranges[block_id.0 as usize] = (start as u32, successors.len() as u32);
        }

        // Predecessors of each block, in the RPO order of their sources
        for block_idx in 0..num_blocks {
            predecessor_starts[block_idx + 1] += predecessor_starts[block_idx];
        }
        let mut next_slots = predecessor_starts.clone();
        let mut predecessors = vec![BlockId(0); successors.len()];
        for &block_id in &reverse_post_order {
            let (start, end) = successor_ranges[block_id.0 as usize];
            for &succ_id in &successors[start as usize..end as usize] {
                let slot = &mut next_slots[succ_id.0 as usize];
                predecessors[*slot as usize] = block_id;
                *slot += 1;
            }
        }

        Self {
            num_blocks,
            reverse_post_order,
            successor_ranges,
            successors,
            predecessor_starts,
            predecessors,
        }
    }

    pub fn is_succeeded_by(&self, left: BlockId, right: BlockId) -> bool {
        self.successors(right).contains(&left)
    }

    pub fn is_preceded_by(&self, left: BlockId, right: BlockId) -> bool {
        self.predecessors(right).contains(&left)
    }

    pub fn predecessors(&self, block: BlockId) -> &[BlockId] {
        let block = block.0 as usize;
        &self.predecessors[self.predecessor_starts[block] as usize..self.predecessor_starts[block + 1] as usize]
    }

    pub fn successors(&self, block: BlockId) -> &[BlockId] {
        let (start, end) = self.successor_ranges[block.0 as usize];
        &self.successors[start as usize..end as usize]
    }

    pub fn num_blocks(&self) -> usize {
        self.num_blocks
    }

    pub fn reverse_post_order(&self) -> &[BlockId] {
        &self.reverse_post_order
    }
}

pub struct LoopInfo<'a> {
    cfi: &'a ControlFlowInfo,
    dominators: &'a Dominators,
    loop_depths: HashMap<BlockId, u32>,
    loop_headers: BlockSet,
    back_edge_sources: BlockSet,
}

impl<'a> LoopInfo<'a> {
    pub fn new(dominators: &'a Dominators) -> Self {
        let cfi = &dominators.cfi;
        let mut loop_headers: BlockSet = BlockSet::with_capacity(cfi.num_blocks());
        let mut loop_depths: HashMap<BlockId, u32> = HashMap::default();
        let mut back_edge_sources: BlockSet = BlockSet::with_capacity(cfi.num_blocks());
        let rpo = cfi.reverse_post_order();

        for &block in rpo {
            loop_depths.insert(block, 0);
        }

        // Collect loop headers.
        for &block in rpo {
            // Initialize the loop depths.
            for &predecessor in cfi.predecessors(block) {
                if dominators.is_dominated_by(predecessor, block) {
                    // Found a loop header, so then identify the natural loop.
                    loop_headers.insert(block);
                    back_edge_sources.insert(predecessor);
                    let loop_blocks = Self::find_natural_loop(cfi, block, predecessor);
                    // Increment the loop depth.
                    for loop_block in &loop_blocks {
                        *loop_depths.get_mut(loop_block).expect("Loop block should be populated.") += 1;
                    }
                }
            }
        }

        Self {
            cfi,
            dominators,
            loop_depths,
            loop_headers,
            back_edge_sources,
        }
    }

    fn find_natural_loop(
        cfi: &ControlFlowInfo,
        header: BlockId,
        back_edge_source: BlockId,
    ) -> HashSet<BlockId> {
        // todo(aidenfoxivey): Reimplement using BlockSet
        let mut loop_blocks = HashSet::default();
        let mut stack = vec![back_edge_source];

        loop_blocks.insert(header);
        loop_blocks.insert(back_edge_source);

        while let Some(block) = stack.pop() {
            for &pred in cfi.predecessors(block) {
                // Pushes to stack only if `pred` wasn't already in `loop_blocks`.
                if loop_blocks.insert(pred) {
                    stack.push(pred)
                }
            }
        }

        loop_blocks
    }

    pub fn loop_depth(&self, block: BlockId) -> u32 {
        self.loop_depths.get(&block).copied().unwrap_or(0)
    }

    pub fn is_back_edge_source(&self, block: BlockId) -> bool {
        self.back_edge_sources.get(block)
    }

    pub fn is_loop_header(&self, block: BlockId) -> bool {
        self.loop_headers.get(block)
    }
}

#[cfg(test)]
mod union_find_tests {
    use super::UnionFind;

    #[test]
    fn test_find_returns_self() {
        let mut uf = UnionFind::new();
        assert_eq!(uf.find(3usize), 3);
    }

    #[test]
    fn test_find_returns_target() {
        let mut uf = UnionFind::new();
        uf.make_equal_to(3, 4);
        assert_eq!(uf.find(3usize), 4);
    }

    #[test]
    fn test_find_with_unknown_element_returns_self() {
        let mut uf = UnionFind::new();
        assert_eq!(uf.find(10usize), 10);
    }

    #[test]
    fn test_find_halts_with_identity_make_equal_to() {
        let mut uf = UnionFind::<usize>::new();
        uf.make_equal_to(0, 0);
        assert_eq!(uf.find(0), 0);
    }

    #[test]
    fn test_find_returns_transitive_target() {
        let mut uf = UnionFind::new();
        uf.make_equal_to(3, 4);
        uf.make_equal_to(4, 5);
        assert_eq!(uf.find(3usize), 5);
        assert_eq!(uf.find(4usize), 5);
    }

    #[test]
    fn test_find_compresses_path() {
        let mut uf = UnionFind::new();
        uf.make_equal_to(3, 4);
        uf.make_equal_to(4, 5);
        assert_eq!(uf.at(3usize), 4);
        assert_eq!(uf.find(3usize), 5);
        assert_eq!(uf.at(3usize), 5);
    }

    #[test]
    fn test_make_equal_to_does_not_create_cycles() {
        let mut uf = UnionFind::new();
        uf.make_equal_to(3, 4);
        uf.make_equal_to(4, 5);
        uf.make_equal_to(5, 3);
        assert_eq!(uf.find(3usize), 5);
        assert_eq!(uf.find(4usize), 5);
        assert_eq!(uf.find(5usize), 5);
    }
}

#[cfg(test)]
mod rpo_tests {
    use super::*;

    #[test]
    fn one_block() {
        let mut function = Function::new(std::ptr::null());
        let entries = function.entries_block;
        let entry = function.entry_block;
        let val = function.push_insn(entry, Insn::Const { val: Const::Value(Qnil) });
        function.push_insn(entry, Insn::Return { val });
        function.seal_entries();
        assert_eq!(function.reverse_post_order(), vec![entries, entry]);
    }

    #[test]
    fn jump() {
        let mut function = Function::new(std::ptr::null());
        let entries = function.entries_block;
        let entry = function.entry_block;
        let exit = function.new_block(0);
        function.push_insn(entry, Insn::Jump(BranchEdge { target: exit, args: vec![] }));
        let val = function.push_insn(exit, Insn::Const { val: Const::Value(Qnil) });
        function.push_insn(exit, Insn::Return { val });
        function.seal_entries();
        assert_eq!(function.reverse_post_order(), vec![entries, entry, exit]);
    }

    #[test]
    fn diamond_iftrue() {
        let mut function = Function::new(std::ptr::null());
        let entries = function.entries_block;
        let entry = function.entry_block;
        let side = function.new_block(0);
        let exit = function.new_block(0);
        function.push_insn(side, Insn::Jump(BranchEdge { target: exit, args: vec![] }));
        let val = function.push_insn(entry, Insn::Const { val: Const::Value(Qnil) });
        function.push_insn(entry, Insn::CondBranch {
            val,
            if_true: BranchEdge { target: side, args: vec![] },
            if_false: BranchEdge { target: exit, args: vec![] }
        });
        let val = function.push_insn(exit, Insn::Const { val: Const::Value(Qnil) });
        function.push_insn(exit, Insn::Return { val });
        function.seal_entries();
        assert_eq!(function.reverse_post_order(), vec![entries, entry, side, exit]);
    }

    #[test]
    fn diamond_iffalse() {
        let mut function = Function::new(std::ptr::null());
        let entries = function.entries_block;
        let entry = function.entry_block;
        let side = function.new_block(0);
        let exit = function.new_block(0);
        function.push_insn(side, Insn::Jump(BranchEdge { target: exit, args: vec![] }));
        let val = function.push_insn(entry, Insn::Const { val: Const::Value(Qnil) });
        function.push_insn(entry, Insn::CondBranch {
            val,
            if_true: BranchEdge { target: exit, args: vec![] },
            if_false: BranchEdge { target: side, args: vec![] },
        });
        let val = function.push_insn(exit, Insn::Const { val: Const::Value(Qnil) });
        function.push_insn(exit, Insn::Return { val });
        function.seal_entries();
        assert_eq!(function.reverse_post_order(), vec![entries, entry, side, exit]);
    }

    #[test]
    fn a_loop() {
        let mut function = Function::new(std::ptr::null());
        let entries = function.entries_block;
        let entry = function.entry_block;
        function.push_insn(entry, Insn::Jump(BranchEdge { target: entry, args: vec![] }));
        function.seal_entries();
        assert_eq!(function.reverse_post_order(), vec![entries, entry]);
    }
}

#[cfg(test)]
mod validation_tests {
    use super::*;

    #[track_caller]
    fn assert_matches_err(res: Result<(), ValidationError>, expected: ValidationError) {
        match res {
            Err(validation_err) => {
                assert_eq!(validation_err, expected);
            }
            Ok(_) => panic!("Expected validation error"),
        }
    }

    #[test]
    fn one_block_no_terminator() {
        let mut function = Function::new(std::ptr::null());
        let entry = function.entry_block;
        function.push_insn(entry, Insn::Const { val: Const::Value(Qnil) });
        function.seal_entries();
        assert_matches_err(function.validate(), ValidationError::BlockHasNoTerminator(entry));
    }

    #[test]
    fn one_block_terminator_not_at_end() {
        let mut function = Function::new(std::ptr::null());
        let entry = function.entry_block;
        let val = function.push_insn(entry, Insn::Const { val: Const::Value(Qnil) });
        let insn_id = function.push_insn(entry, Insn::Return { val });
        function.push_insn(entry, Insn::Const { val: Const::Value(Qnil) });
        function.push_insn(entry, Insn::Unreachable);
        function.seal_entries();
        assert_matches_err(function.validate(), ValidationError::TerminatorNotAtEnd(entry, insn_id, 1));
    }

    #[test]
    fn iftrue_mismatch_args() {
        let mut function = Function::new(std::ptr::null());
        let entry = function.entry_block;
        let side = function.new_block(0);
        let val = function.push_insn(entry, Insn::Const { val: Const::Value(Qnil) });
        let fall_through = function.new_block(1);
        function.push_insn(fall_through, Insn::Unreachable);
        function.push_insn(side, Insn::Unreachable);
        function.push_insn(entry, Insn::CondBranch {
            val,
            if_true: BranchEdge { target: side, args: vec![val, val, val] },
            if_false: BranchEdge { target: fall_through, args: vec![] }
        });
        function.seal_entries();
        assert_matches_err(function.validate(), ValidationError::MismatchedBlockArity(entry, 0, 3));
    }

    #[test]
    fn iffalse_mismatch_args() {
        let mut function = Function::new(std::ptr::null());
        let entry = function.entry_block;
        let side = function.new_block(0);
        let val = function.push_insn(entry, Insn::Const { val: Const::Value(Qnil) });
        let fall_through = function.new_block(1);
        function.push_insn(fall_through, Insn::Unreachable);
        function.push_insn(side, Insn::Unreachable);
        function.push_insn(entry, Insn::CondBranch {
            val,
            if_true: BranchEdge { target: fall_through, args: vec![] },
            if_false: BranchEdge { target: side, args: vec![val, val, val] },
        });
        function.seal_entries();
        assert_matches_err(function.validate(), ValidationError::MismatchedBlockArity(entry, 0, 3));
    }

    #[test]
    fn jump_mismatch_args() {
        let mut function = Function::new(std::ptr::null());
        let entry = function.entry_block;
        let side = function.new_block(0);
        let val = function.push_insn(entry, Insn::Const { val: Const::Value(Qnil) });
        function.push_insn(entry, Insn::Jump ( BranchEdge { target: side, args: vec![val, val, val] } ));
        function.push_insn(side, Insn::Unreachable);
        function.seal_entries();
        assert_matches_err(function.validate(), ValidationError::MismatchedBlockArity(entry, 0, 3));
    }

    #[test]
    fn not_defined_within_bb() {
        let mut function = Function::new(std::ptr::null());
        let entry = function.entry_block;
        // Create an instruction without making it belong to anything.
        let dangling = function.new_insn(Insn::Const{val: Const::CBool(true)});
        let val = function.push_insn(function.entry_block, Insn::ArrayDup { val: dangling, state: InsnId(0) });
        function.push_insn(function.entry_block, Insn::Unreachable);
        function.seal_entries();
        assert_matches_err(function.validate_definite_assignment(), ValidationError::OperandNotDefined(entry, val, dangling));
    }

    #[test]
    fn using_non_output_insn() {
        let mut function = Function::new(std::ptr::null());
        let entry = function.entry_block;
        let const_ = function.push_insn(function.entry_block, Insn::Const{val: Const::CBool(true)});
        // Ret is a non-output instruction.
        let ret = function.push_insn(function.entry_block, Insn::Return { val: const_ });
        let val = function.push_insn(function.entry_block, Insn::ArrayDup { val: ret, state: InsnId(0) });
        function.push_insn(function.entry_block, Insn::Unreachable);
        function.seal_entries();
        assert_matches_err(function.validate_definite_assignment(), ValidationError::OperandNotDefined(entry, val, ret));
    }

    #[test]
    fn not_dominated_by_diamond() {
        // This tests that one branch is missing a definition which fails.
        let mut function = Function::new(std::ptr::null());
        let entry = function.entry_block;
        let side = function.new_block(0);
        let exit = function.new_block(0);
        let v0 = function.push_insn(side, Insn::Const { val: Const::Value(VALUE::fixnum_from_usize(3)) });
        function.push_insn(side, Insn::Jump(BranchEdge { target: exit, args: vec![] }));
        let val1 = function.push_insn(entry, Insn::Const { val: Const::CBool(false) });
        function.push_insn(entry, Insn::CondBranch {
            val: val1,
            if_true: BranchEdge { target: exit, args: vec![] },
            if_false: BranchEdge { target: side, args: vec![] },
        });
        let val2 = function.push_insn(exit, Insn::ArrayDup { val: v0, state: v0 });
        let const_ = function.push_insn(exit, Insn::Const{val: Const::CBool(true)});
        function.push_insn(exit, Insn::Return { val: const_ });

        function.seal_entries();
        crate::cruby::with_rubyvm(|| {
            function.infer_types();
            assert_matches_err(function.validate_definite_assignment(), ValidationError::OperandNotDefined(exit, val2, v0));
        });
    }

    #[test]
    fn dominated_by_diamond() {
        // This tests that both branches with a definition succeeds.
        let mut function = Function::new(std::ptr::null());
        let entry = function.entry_block;
        let side = function.new_block(0);
        let exit = function.new_block(0);
        let v0 = function.push_insn(entry, Insn::Const { val: Const::Value(VALUE::fixnum_from_usize(3)) });
        function.push_insn(side, Insn::Jump(BranchEdge { target: exit, args: vec![] }));
        let val = function.push_insn(entry, Insn::Const { val: Const::CBool(false) });
        function.push_insn(entry, Insn::CondBranch {
            val,
            if_true: BranchEdge { target: exit, args: vec![] },
            if_false: BranchEdge { target: side, args: vec![] }
        });
        let _val = function.push_insn(exit, Insn::ArrayDup { val: v0, state: v0 });
        let const_ = function.push_insn(exit, Insn::Const{val: Const::CBool(true)});
        function.push_insn(exit, Insn::Return { val: const_ });
        function.seal_entries();
        crate::cruby::with_rubyvm(|| {
            function.infer_types();
            // Just checking that we don't panic.
            assert!(function.validate_definite_assignment().is_ok());
        });
    }

    // A `CondBranchHasType` whose `val` has been refined to a disjoint type is
    // `Empty` (Bottom): an impossible value, so the branch is dead. `infer_types`
    // uses `could_be` and so marks neither edge reachable (both params stay
    // `Empty`), and `fold_constants` folds the branch to `Unreachable` to match.
    #[test]
    fn condbranchhastype_bottom_val_folds_to_unreachable() {
        let mut function = Function::new(std::ptr::null());
        let entry = function.entry_block;
        let if_true = function.new_block(0);
        let if_false = function.new_block(0);
        let p_true = function.push_insn(if_true, Insn::Param);
        function.push_insn(if_true, Insn::Return { val: p_true });
        let p_false = function.push_insn(if_false, Insn::Param);
        function.push_insn(if_false, Insn::Return { val: p_false });
        // Refine a nil to Fixnum: NilClass ∩ Fixnum = Empty (Bottom).
        let nil = function.push_insn(entry, Insn::Const { val: Const::Value(Qnil) });
        let bottom = function.push_insn(entry, Insn::RefineType { val: nil, new_type: types::Fixnum });
        let arg = function.push_insn(entry, Insn::Const { val: Const::Value(VALUE::fixnum_from_usize(3)) });
        function.push_insn(entry, Insn::CondBranchHasType(Box::new(CondBranchHasTypeData {
            val: bottom,
            expected: types::Fixnum,
            if_true: BranchEdge { target: if_true, args: vec![arg] },
            if_false: BranchEdge { target: if_false, args: vec![arg] },
        })));
        function.seal_entries();
        crate::cruby::with_rubyvm(|| {
            function.infer_types();
            assert!(function.type_of(bottom).bit_equal(types::Empty), "refine to disjoint type should be Bottom");
            // `could_be`-only means neither edge is reachable, so both params are Empty.
            assert!(function.type_of(p_true).bit_equal(types::Empty),
                "if_true param should be Empty, got {}", function.type_of(p_true));
            assert!(function.type_of(p_false).bit_equal(types::Empty),
                "if_false param should be Empty, got {}", function.type_of(p_false));
            // The dead branch folds to Unreachable, agreeing with infer_types.
            function.fold_constants();
            let last = *function.blocks[entry].insns.last().unwrap();
            assert!(matches!(function.find_ref(last), Insn::Unreachable),
                "expected entry terminator to fold to Unreachable");
        });
    }

    // `CondBranchFixnumCmp` on two constant fixnums folds to a `Jump`, and an
    // Empty operand folds it to `Unreachable`, matching `infer_types`.
    #[test]
    fn condbranchfixnumcmp_folds() {
        use FixnumCmpOp::*;
        let cases: [(FixnumCmpOp, i64, i64, bool); 8] = [
            (Lt, 1, 2, true), (Lt, 2, 2, false),
            (Le, 2, 2, true), (Gt, 2, 1, true),
            (Ge, 1, 2, false), (Eq, 5, 5, true),
            (Eq, 5, 6, false), (Lt, -3, 1, true),
        ];
        for (op, l, r, expect_true) in cases {
            let mut function = Function::new(std::ptr::null());
            let entry = function.entry_block;
            let if_true = function.new_block(0);
            let if_false = function.new_block(0);
            let p_true = function.push_insn(if_true, Insn::Param);
            function.push_insn(if_true, Insn::Return { val: p_true });
            let p_false = function.push_insn(if_false, Insn::Param);
            function.push_insn(if_false, Insn::Return { val: p_false });
            let left = function.push_insn(entry, Insn::Const { val: Const::Value(VALUE::fixnum_from_isize(l as isize)) });
            let right = function.push_insn(entry, Insn::Const { val: Const::Value(VALUE::fixnum_from_isize(r as isize)) });
            let arg = function.push_insn(entry, Insn::Const { val: Const::Value(VALUE::fixnum_from_usize(3)) });
            function.push_insn(entry, Insn::CondBranchFixnumCmp(Box::new(CondBranchFixnumCmpData {
                op, left, right,
                if_true: BranchEdge { target: if_true, args: vec![arg] },
                if_false: BranchEdge { target: if_false, args: vec![arg] },
            })));
            function.seal_entries();
            crate::cruby::with_rubyvm(|| {
                function.infer_types();
                let (taken, not_taken) = if expect_true { (p_true, p_false) } else { (p_false, p_true) };
                assert!(function.type_of(taken).is_subtype(types::Fixnum), "{op}: taken edge param should be Fixnum");
                assert!(function.type_of(not_taken).bit_equal(types::Empty), "{op}: untaken edge param should be Empty");
                function.fold_constants();
                let last = *function.blocks[entry].insns.last().unwrap();
                let expected_target = if expect_true { if_true } else { if_false };
                assert!(matches!(function.find_ref(last), Insn::Jump(BranchEdge { target, .. }) if *target == expected_target),
                    "{op} {l} {r}: expected entry terminator to fold to Jump {expected_target}");
            });
        }

        // Empty operand
        let mut function = Function::new(std::ptr::null());
        let entry = function.entry_block;
        let if_true = function.new_block(0);
        let if_false = function.new_block(0);
        function.push_insn(if_true, Insn::Unreachable);
        function.push_insn(if_false, Insn::Unreachable);
        let nil = function.push_insn(entry, Insn::Const { val: Const::Value(Qnil) });
        let bottom = function.push_insn(entry, Insn::RefineType { val: nil, new_type: types::Fixnum });
        let right = function.push_insn(entry, Insn::Const { val: Const::Value(VALUE::fixnum_from_usize(1)) });
        function.push_insn(entry, Insn::CondBranchFixnumCmp(Box::new(CondBranchFixnumCmpData {
            op: Lt, left: bottom, right,
            if_true: BranchEdge { target: if_true, args: vec![] },
            if_false: BranchEdge { target: if_false, args: vec![] },
        })));
        function.seal_entries();
        crate::cruby::with_rubyvm(|| {
            function.infer_types();
            function.fold_constants();
            let last = *function.blocks[entry].insns.last().unwrap();
            assert!(matches!(function.find_ref(last), Insn::Unreachable),
                "expected entry terminator to fold to Unreachable");
        });
    }

    #[test]
    fn instruction_appears_twice_in_same_block() {
        let mut function = Function::new(std::ptr::null());
        let block = function.new_block(0);
        function.push_insn(function.entry_block, Insn::Jump(BranchEdge { target: block, args: vec![] }));
        let val = function.push_insn(block, Insn::Const { val: Const::Value(Qnil) });
        function.push_insn_id(block, val);
        function.push_insn(block, Insn::Return { val });
        function.seal_entries();
        assert_matches_err(function.validate(), ValidationError::DuplicateInstruction(block, val));
    }

    #[test]
    fn instruction_appears_twice_with_different_ids() {
        let mut function = Function::new(std::ptr::null());
        let block = function.new_block(0);
        function.push_insn(function.entry_block, Insn::Jump(BranchEdge { target: block, args: vec![] }));
        let val0 = function.push_insn(block, Insn::Const { val: Const::Value(Qnil) });
        let val1 = function.push_insn(block, Insn::Const { val: Const::Value(Qnil) });
        function.make_equal_to(val1, val0);
        function.push_insn(block, Insn::Return { val: val0 });
        function.seal_entries();
        assert_matches_err(function.validate(), ValidationError::DuplicateInstruction(block, val0));
    }

    #[test]
    fn instruction_appears_twice_in_different_blocks() {
        let mut function = Function::new(std::ptr::null());
        let block = function.new_block(0);
        function.push_insn(function.entry_block, Insn::Jump(BranchEdge { target: block, args: vec![] }));
        let val = function.push_insn(block, Insn::Const { val: Const::Value(Qnil) });
        let exit = function.new_block(0);
        function.push_insn(block, Insn::Jump(BranchEdge { target: exit, args: vec![] }));
        function.push_insn_id(exit, val);
        function.push_insn(exit, Insn::Return { val });
        function.seal_entries();
        assert_matches_err(function.validate(), ValidationError::DuplicateInstruction(exit, val));
    }

    #[test]
    fn irreducible_loop() {
        // left and right jump to each other and both are reachable from the
        // entry block: a loop with two entry points. Neither block dominates
        // the other, so the CFG is irreducible.
        let mut function = Function::new(std::ptr::null());
        let entry = function.entry_block;
        let left = function.new_block(0);
        let right = function.new_block(0);
        let val = function.push_insn(entry, Insn::Const { val: Const::CBool(true) });
        function.push_insn(entry, Insn::CondBranch {
            val,
            if_true: BranchEdge { target: left, args: vec![] },
            if_false: BranchEdge { target: right, args: vec![] },
        });
        function.push_insn(left, Insn::Jump(BranchEdge { target: right, args: vec![] }));
        function.push_insn(right, Insn::Jump(BranchEdge { target: left, args: vec![] }));
        function.seal_entries();
        assert_matches_err(function.validate(), ValidationError::IrreducibleLoopEdge(left, right));
    }

    // The heap-fields pointer (`as_heap`, a CPtr) and the first embedded
    // instance variable both live at ROBJECT_OFFSET_AS_HEAP_FIELDS ==
    // ROBJECT_OFFSET_AS_ARY == 0x10 on a Ruby object. They are distinct fields
    // with incompatible value types that happen to share a base and an offset.
    // Since we could end up with two `LoadField` on different shape types
    // (e.g., as the result of inlining), `optimize_load_store` must not satisfy
    // one load from another cached load with a different return type. The fault
    // surfaces here as the forwarded value flowing into a `Return` with the
    // wrong type (`CPtr` rather than `BasicObject`).
    #[test]
    fn optimize_load_store_does_not_alias_loads_with_incompatible_return_types() {
        assert_eq!(ROBJECT_OFFSET_AS_HEAP_FIELDS, ROBJECT_OFFSET_AS_ARY,
            "Conflicting field offsets changed, rendering the rest of this test incorrect");

        let mut function = Function::new(std::ptr::null());
        let entry = function.entry_block;
        let recv = function.push_insn(entry, Insn::Const { val: Const::Value(Qnil) });
        function.load_field(entry, recv, FieldName::as_heap, ROBJECT_OFFSET_AS_HEAP_FIELDS, types::CPtr);
        let ivar = function.load_field(entry, recv, FieldName::Id(ID(1)), ROBJECT_OFFSET_AS_ARY, types::BasicObject);
        function.push_insn(entry, Insn::Return { val: ivar });
        function.seal_entries();

        function.infer_types();
        function.optimize_load_store();

        assert!(
            function.validate().is_ok(),
            "optimize_load_store aliased two loads with different return types: {:?}",
            function.validate(),
        );
    }

    #[test]
    fn optimize_load_store_does_not_alias_loads_with_compatible_return_types() {
        assert_eq!(ROBJECT_OFFSET_AS_HEAP_FIELDS, ROBJECT_OFFSET_AS_ARY,
                   "Conflicting field offsets changed, rendering the rest of this test incorrect");

        let mut function = Function::new(std::ptr::null());
        let entry = function.entry_block;
        let recv = function.push_insn(entry, Insn::Const { val: Const::Value(Qnil) });
        function.load_field(entry, recv, FieldName::as_heap, ROBJECT_OFFSET_AS_HEAP_FIELDS, types::BasicObject);
        let ivar = function.load_field(entry, recv, FieldName::Id(ID(1)), ROBJECT_OFFSET_AS_ARY, types::Array);
        function.push_insn(entry, Insn::Return { val: ivar });
        function.seal_entries();

        function.infer_types();
        function.optimize_load_store();

        assert!(
            function.validate().is_ok(),
            "optimize_load_store failed to alias two loads with different, but compatible, return types: {:?}",
            function.validate(),
        );
    }
}

#[cfg(test)]
mod infer_tests {
    use super::*;

    #[track_caller]
    fn assert_subtype(left: Type, right: Type) {
        assert!(left.is_subtype(right), "{left} is not a subtype of {right}");
    }

    #[track_caller]
    fn assert_bit_equal(left: Type, right: Type) {
        assert!(left.bit_equal(right), "{left} != {right}");
    }

    #[test]
    fn test_const() {
        let mut function = Function::new(std::ptr::null());
        let val = function.push_insn(function.entry_block, Insn::Const { val: Const::Value(Qnil) });
        function.push_insn(function.entry_block, Insn::Unreachable);
        assert_bit_equal(function.infer_type(val), types::NilClass);
    }

    #[test]
    fn test_nil() {
        crate::cruby::with_rubyvm(|| {
            let mut function = Function::new(std::ptr::null());
            let nil = function.push_insn(function.entry_block, Insn::Const { val: Const::Value(Qnil) });
            let val = function.push_insn(function.entry_block, Insn::Test { val: nil });
            function.push_insn(function.entry_block, Insn::Unreachable);
            function.seal_entries();
            function.infer_types();
            assert_bit_equal(function.type_of(val), Type::from_cbool(false));
        });
    }

    #[test]
    fn test_false() {
        crate::cruby::with_rubyvm(|| {
            let mut function = Function::new(std::ptr::null());
            let false_ = function.push_insn(function.entry_block, Insn::Const { val: Const::Value(Qfalse) });
            let val = function.push_insn(function.entry_block, Insn::Test { val: false_ });
            function.push_insn(function.entry_block, Insn::Unreachable);
            function.seal_entries();
            function.infer_types();
            assert_bit_equal(function.type_of(val), Type::from_cbool(false));
        });
    }

    #[test]
    fn test_truthy() {
        crate::cruby::with_rubyvm(|| {
            let mut function = Function::new(std::ptr::null());
            let true_ = function.push_insn(function.entry_block, Insn::Const { val: Const::Value(Qtrue) });
            let val = function.push_insn(function.entry_block, Insn::Test { val: true_ });
            function.push_insn(function.entry_block, Insn::Unreachable);
            function.seal_entries();
            function.infer_types();
            assert_bit_equal(function.type_of(val), Type::from_cbool(true));
        });
    }

    #[test]
    fn newarray() {
        let mut function = Function::new(std::ptr::null());
        // Fake FrameState index of 0usize
        let val = function.push_insn(function.entry_block, Insn::NewArray { elements: vec![], state: InsnId(0) });
        assert_bit_equal(function.infer_type(val), types::ArrayExact);
    }

    #[test]
    fn arraydup() {
        let mut function = Function::new(std::ptr::null());
        // Fake FrameState index of 0usize
        let arr = function.push_insn(function.entry_block, Insn::NewArray { elements: vec![], state: InsnId(0) });
        let val = function.push_insn(function.entry_block, Insn::ArrayDup { val: arr, state: InsnId(0) });
        assert_bit_equal(function.infer_type(val), types::ArrayExact);
    }

    #[test]
    fn diamond_iffalse_merge_fixnum() {
        let mut function = Function::new(std::ptr::null());
        let entry = function.entry_block;
        let side = function.new_block(0);
        let exit = function.new_block(0);
        let v0 = function.push_insn(side, Insn::Const { val: Const::Value(VALUE::fixnum_from_usize(3)) });
        function.push_insn(side, Insn::Jump(BranchEdge { target: exit, args: vec![v0] }));
        let val = function.push_insn(entry, Insn::Const { val: Const::CBool(false) });
        let v1 = function.push_insn(entry, Insn::Const { val: Const::Value(VALUE::fixnum_from_usize(4)) });
        function.push_insn(entry, Insn::CondBranch {
            val,
            if_true: BranchEdge { target: exit, args: vec![v1] },
            if_false: BranchEdge { target: side, args: vec![] },
        });
        let param = function.push_insn(exit, Insn::Param);
        function.push_insn(exit, Insn::Unreachable);
        function.seal_entries();
        crate::cruby::with_rubyvm(|| {
            function.infer_types();
        });
        assert_bit_equal(function.type_of(param), Type::fixnum(3));
    }

    #[test]
    fn self_loop_param_rotation_reaches_full_union() {
        // bb_entry:  jump bb_loop(c1, c2, c3, c4)   // 4 distinct types
        // bb_loop(p1, p2, p3, p4):
        //   jump bb_loop(p2, p3, p4, p1)            // 4-cycle rotation
        //
        // Every param transitively flows into every other across enough trips
        // around the loop, so the fixpoint for every param is the full union
        // of all four input types. The fixpoint loop must not exit while a
        // branch arm is still widening a param's type.
        let mut function = Function::new(std::ptr::null());
        let entry = function.entry_block;
        let loop_block = function.new_block(0);

        let c1 = function.push_insn(entry, Insn::Const { val: Const::Value(Qtrue) });
        let c2 = function.push_insn(entry, Insn::Const { val: Const::Value(Qfalse) });
        let c3 = function.push_insn(entry, Insn::Const { val: Const::Value(Qnil) });
        let c4 = function.push_insn(entry, Insn::Const { val: Const::Value(VALUE::fixnum_from_usize(7)) });
        function.push_insn(entry, Insn::Jump(BranchEdge {
            target: loop_block,
            args: vec![c1, c2, c3, c4],
        }));

        let p1 = function.push_insn(loop_block, Insn::Param);
        let p2 = function.push_insn(loop_block, Insn::Param);
        let p3 = function.push_insn(loop_block, Insn::Param);
        let p4 = function.push_insn(loop_block, Insn::Param);
        function.push_insn(loop_block, Insn::Jump(BranchEdge {
            target: loop_block,
            args: vec![p2, p3, p4, p1],
        }));

        function.seal_entries();
        crate::cruby::with_rubyvm(|| {
            function.infer_types();
        });

        let full = types::TrueClass
            .union(types::FalseClass)
            .union(types::NilClass)
            .union(types::Fixnum);
        assert_bit_equal(function.type_of(p1), full);
        assert_bit_equal(function.type_of(p2), full);
        assert_bit_equal(function.type_of(p3), full);
        assert_bit_equal(function.type_of(p4), full);
    }

    #[test]
    fn diamond_iffalse_merge_bool() {
        let mut function = Function::new(std::ptr::null());
        let entry = function.entry_block;
        let side = function.new_block(0);
        let exit = function.new_block(0);
        let v0 = function.push_insn(side, Insn::Const { val: Const::Value(Qtrue) });
        function.push_insn(side, Insn::Jump(BranchEdge { target: exit, args: vec![v0] }));
        let val = function.push_insn(entry, Insn::Const { val: Const::CBool(false) });
        let v1 = function.push_insn(entry, Insn::Const { val: Const::Value(Qfalse) });
        function.push_insn(entry, Insn::CondBranch {
            val,
            if_true: BranchEdge { target: exit, args: vec![v1] },
            if_false: BranchEdge { target: side, args: vec![] },
        });
        let param = function.push_insn(exit, Insn::Param);
        function.push_insn(exit, Insn::Unreachable);
        function.seal_entries();
        crate::cruby::with_rubyvm(|| {
            function.infer_types();
            assert_bit_equal(function.type_of(param), types::TrueClass);
        });
    }
}
