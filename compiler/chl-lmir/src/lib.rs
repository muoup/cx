use crate::types::{LMIRFloatType, LMIRIntegerType, LMIRType, TypeSize};
use chl_compile_config::ArchitectureConfig;
use chl_util::{identifier::CHLIdent, unsafe_float::FloatWrapper};
use std::collections::BTreeMap;

pub mod compiler_functions;
pub mod types;

mod format;

pub type LMIRFunctionMap = BTreeMap<String, LMIRFunctionPrototype>;

#[derive(Debug, Clone)]
pub struct LMIRUnit {
    pub architecture: ArchitectureConfig,

    pub fn_map: LMIRFunctionMap,
    pub fn_defs: Vec<LMIRFunction>,

    pub global_vars: Vec<LMIRGlobalValue>,
}

#[derive(Debug, Clone, Copy, Hash, PartialEq, Eq)]
pub enum LinkageType {
    ODR,
    Static,
    Standard,
    External,
}

pub type ElementID = u32;

#[derive(Debug, Clone)]
pub struct LMIRGlobalValue {
    pub name: CHLIdent,
    pub ty: LMIRGlobalType,
    pub linkage: LinkageType,
    pub section: Option<String>,
}

#[derive(Debug, Clone)]
pub enum LMIRGlobalType {
    StringLiteral(String),
    Variable {
        ty: LMIRType,
        state: LMIRGlobalState,
    },
}

#[derive(Debug, Clone)]
pub enum LMIRGlobalState {
    External,
    ZeroInitialized,
    Initialized(LMIRGlobalInitializer),
}

#[derive(Debug, Clone)]
pub enum LMIRGlobalInitializer {
    Integer {
        value: i128,
        ty: LMIRIntegerType,
    },
    Float {
        value: FloatWrapper,
        ty: LMIRFloatType,
    },
    Aggregate {
        fields: Vec<(usize, LMIRGlobalInitializer)>,
    },
    /// A value of type `ty` at the start of an opaque destination, the rest of which is zero.
    Overlay {
        ty: LMIRType,
        value: Box<LMIRGlobalInitializer>,
    },
    Global {
        global: u32,
        offset: i64,
    },
    Function(String),
    BlockAddress {
        function: String,
        block: LMIRBlockID,
    },
    Null,
}

#[derive(Debug, Clone, Hash, PartialEq, Eq)]
pub enum LMIRValue {
    NULL,
    Register {
        register: LMIRRegister,
        ty: LMIRType,
    },
    ParameterRef(u32),
    IntImmediate {
        ty: LMIRType,
        val: i64,
    },
    FloatImmediate {
        ty: LMIRType,
        val: FloatWrapper,
    },
    Global(ElementID),
    BlockAddress {
        function: CHLIdent,
        block: LMIRBlockID,
    },
}

#[derive(Debug, Clone, Hash, PartialEq, Eq)]
pub struct LMIRRegister {
    pub name: CHLIdent,
}

pub type LMIRBlockID = CHLIdent;

impl LMIRRegister {
    pub fn new<T: Into<CHLIdent>>(name: T) -> Self {
        LMIRRegister { name: name.into() }
    }
}

impl From<LMIRRegister> for CHLIdent {
    fn from(val: LMIRRegister) -> Self {
        val.name
    }
}

#[derive(Debug, Clone)]
pub struct LMIRParameter {
    pub name: Option<CHLIdent>,
    pub ty: LMIRType,
    pub abi: LMIRParameterABI,
}

#[derive(Debug, Clone)]
pub enum LMIRParameterABI {
    Direct { slots: Vec<LMIRABISlot> },
    Indirect { alignment: u32 },
    ByValue { alignment: u32 },
}

#[derive(Debug, Clone)]
pub struct LMIRFunctionSignature {
    pub return_type: LMIRType,
    pub return_abi: LMIRReturnABI,
    pub params: Vec<LMIRParameter>,
    pub var_args: bool,
}

#[derive(Debug, Clone)]
pub enum LMIRReturnABI {
    Void,
    Direct { slots: Vec<LMIRABISlot> },
    IndirectSret { alignment: u32 },
}

#[derive(Debug, Clone)]
pub struct LMIRABISlot {
    pub ty: LMIRType,
    pub offset: usize,
}

impl LMIRParameterABI {
    pub fn slot_count(&self) -> usize {
        match self {
            LMIRParameterABI::Direct { slots } => slots.len(),
            LMIRParameterABI::Indirect { .. } | LMIRParameterABI::ByValue { .. } => 1,
        }
    }
}

impl LMIRReturnABI {
    pub fn has_indirect_return_param(&self) -> bool {
        matches!(self, LMIRReturnABI::IndirectSret { .. })
    }
}

impl LMIRFunctionSignature {
    pub fn has_indirect_return_param(&self) -> bool {
        self.return_abi.has_indirect_return_param()
    }

    pub fn expanded_param_count(&self) -> usize {
        self.params
            .iter()
            .map(|param| param.abi.slot_count())
            .sum::<usize>()
            + usize::from(self.has_indirect_return_param())
    }

    pub fn expanded_param_type(
        &self,
        target: &ArchitectureConfig,
        index: usize,
    ) -> Option<LMIRType> {
        let mut index = index;
        if self.has_indirect_return_param() {
            if index == 0 {
                return Some(LMIRType::default_pointer(target));
            }
            index -= 1;
        }

        for param in &self.params {
            match &param.abi {
                LMIRParameterABI::Direct { slots } => {
                    if index < slots.len() {
                        return Some(slots[index].ty.clone());
                    }
                    index -= slots.len();
                }
                LMIRParameterABI::Indirect { .. } | LMIRParameterABI::ByValue { .. } => {
                    if index == 0 {
                        return Some(LMIRType::default_pointer(target));
                    }
                    index -= 1;
                }
            }
        }

        None
    }
}

#[derive(Debug, Clone)]
pub struct LMIRFunctionPrototype {
    pub name: CHLIdent,
    pub linkage: LinkageType,
    pub section: Option<String>,
    pub signature: LMIRFunctionSignature,
}

impl LMIRFunctionPrototype {
    pub fn signature(&self) -> &LMIRFunctionSignature {
        &self.signature
    }
}

#[derive(Debug, Clone)]
pub struct LMIRFunction {
    pub prototype: LMIRFunctionPrototype,
    pub blocks: Vec<LMIRBasicBlock>,
}

#[derive(Debug, Clone)]
pub struct LMIRBlockParameter {
    pub register: LMIRRegister,
    pub ty: LMIRType,
}

#[derive(Debug, Clone)]
pub struct LMIRBlockTarget {
    pub block: LMIRBlockID,
    pub args: Vec<LMIRValue>,
}

impl LMIRBlockTarget {
    pub fn new(block: LMIRBlockID) -> Self {
        Self {
            block,
            args: Vec::new(),
        }
    }

    pub fn with_args(block: LMIRBlockID, args: Vec<LMIRValue>) -> Self {
        Self { block, args }
    }
}

impl From<LMIRBlockID> for LMIRBlockTarget {
    fn from(block: LMIRBlockID) -> Self {
        Self::new(block)
    }
}

#[derive(Debug, Clone)]
pub struct LMIRBasicBlock {
    pub id: LMIRBlockID,
    pub debug_name: Option<CHLIdent>,
    pub params: Vec<LMIRBlockParameter>,
    pub body: Vec<LMIRInstruction>,
}

#[derive(Debug, Clone)]
pub struct LMIRInstruction {
    pub kind: LMIRInstructionKind,
    pub value_type: LMIRType,
    pub result: Option<LMIRRegister>,
}

#[derive(Debug, Clone)]
pub enum LMIRInstructionKind {
    Allocate {
        ty: LMIRType,
        alignment: u32,
    },

    StructAccess {
        struct_: LMIRValue,
        struct_type: LMIRType,
        field_index: usize,
        field_offset: usize,
    },

    Alias {
        value: LMIRValue,
    },

    Store {
        memory: LMIRValue,
        value: LMIRValue,
        ty: LMIRType,
        volatile: bool,
    },

    Memcpy {
        dest: LMIRValue,
        src: LMIRValue,
        size: LMIRValue,
        alignment: u32,
        volatile: bool,
    },

    Load {
        memory: LMIRValue,
        ty: LMIRType,
        volatile: bool,
    },

    ZeroMemory {
        memory: LMIRValue,
        ty: LMIRType,
        volatile: bool,
    },

    Coercion {
        value: LMIRValue,
        coercion_type: LMIRCoercionType,
    },

    PointerBinOp {
        op: LMIRPtrBinOp,
        ptr_type: LMIRType,
        type_size: TypeSize,
        left: LMIRValue,
        right: LMIRValue,
    },

    IntegerBinOp {
        op: LMIRIntBinOp,
        left: LMIRValue,
        right: LMIRValue,
    },

    IntegerUnOp {
        op: LMIRIntUnOp,
        value: LMIRValue,
    },

    FloatBinOp {
        op: LMIRFloatBinOp,
        left: LMIRValue,
        right: LMIRValue,
    },

    FloatUnOp {
        op: LMIRFloatUnOp,
        value: LMIRValue,
    },

    DirectCall {
        func: CHLIdent,
        args: Vec<LMIRValue>,
        method_sig: LMIRFunctionSignature,
    },

    IndirectCall {
        func_ptr: LMIRValue,
        args: Vec<LMIRValue>,
        method_sig: LMIRFunctionSignature,
    },

    VaStart {
        list: LMIRValue,
        last: LMIRValue,
    },
    VaEnd {
        list: LMIRValue,
    },
    VaArg {
        list: LMIRValue,
        ty: LMIRType,
    },

    GetFunctionAddr {
        func: String,
    },

    Branch {
        condition: LMIRValue,
        true_target: LMIRBlockTarget,
        false_target: LMIRBlockTarget,
    },

    Jump {
        target: LMIRBlockTarget,
    },

    JumpTable {
        value: LMIRValue,
        targets: Vec<(u64, LMIRBlockTarget)>,
        default: LMIRBlockTarget,
    },

    /// Jumps to the block that `address` is a block address of, which is one of `targets`.
    IndirectJump {
        address: LMIRValue,
        targets: Vec<LMIRBlockTarget>,
    },

    Return {
        value: Option<LMIRValue>,
    },

    CompilerAssumption {
        condition: LMIRValue,
    },

    Assert {
        condition: LMIRValue,
        message: LMIRValue,
    },

    Trap,

    Unreachable,
}

impl LMIRInstructionKind {
    pub fn is_block_terminating(&self) -> bool {
        matches!(
            self,
            LMIRInstructionKind::JumpTable { .. }
                | LMIRInstructionKind::IndirectJump { .. }
                | LMIRInstructionKind::Branch { .. }
                | LMIRInstructionKind::Jump { .. }
                | LMIRInstructionKind::Return { .. }
                | LMIRInstructionKind::Trap
                | LMIRInstructionKind::Unreachable
        )
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum LMIRPtrBinOp {
    ADD,
    SUB,
    /// Pointer minus pointer, yielding a pointer-sized signed integer counted in
    /// elements of `type_size` bytes.
    DIFF,

    EQ,
    NE,
    LT,
    GT,
    LE,
    GE,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum LMIRIntBinOp {
    ADD,
    SUB,
    IMUL,
    MUL,
    IDIV,
    UDIV,
    IREM,
    UREM,

    ASHR,
    LSHR,
    SHL,

    BAND,
    BOR,
    BXOR,
    LAND,
    LOR,

    EQ,
    NE,
    ILT,
    IGT,
    ULT,
    UGT,
    ILE,
    IGE,
    ULE,
    UGE,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum LMIRIntUnOp {
    BNOT,
    LNOT,
    NEG,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum LMIRFloatBinOp {
    ADD,
    SUB,
    FMUL,
    FDIV,

    EQ,
    NEQ,
    FLT,
    FLE,
    FGT,
    FGE,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum LMIRFloatUnOp {
    NEG,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum LMIRCoercionType {
    ZExtend,
    SExtend,
    Trunc,
    FloatCast {
        from: LMIRFloatType,
    },
    IntToPtr {
        from: LMIRIntegerType,
        sextend: bool,
    },
    IntToFloat {
        from: LMIRIntegerType,
        sextend: bool,
    },
    FloatToInt {
        from: LMIRFloatType,
        sextend: bool,
    },
    PtrToInt,
    BitCast,
}
