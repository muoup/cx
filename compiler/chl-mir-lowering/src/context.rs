use std::path::{Path, PathBuf};

use rustc_hash::FxHashMap;

use chl_lmir::types::{LMIRIntegerType, LMIRType, LMIRTypeKind};
use chl_lmir::{
    LMIRBasicBlock, LMIRBlockID, LMIRBlockTarget, LMIRFunction, LMIRFunctionMap,
    LMIRFunctionPrototype,
    LMIRGlobalType, LMIRGlobalValue, LMIRInstruction, LMIRInstructionKind, LMIRRegister, LMIRUnit,
    LMIRValue, LinkageType,
};
use chl_mir::ty::interface::MTRegistry;
use chl_mir::ty::registry::MIRTypeRegistry;
use chl_mir::{
    MIRBasicBlockID, MIRBody, MIRFunction, MIRFunctionID, MIRGlobalID, MIRPlaceID, MIRRegister,
    MIRTypeID, MIRTypeMetadata, MIRUnit,
};
use chl_util::identifier::CHLIdent;

use crate::lowering::typing::convert_type;

/// The LMIR name of a MIR block, which a block address elsewhere in the unit names it by.
pub(crate) fn block_id(block: MIRBasicBlockID) -> LMIRBlockID {
    CHLIdent::new(format!("block.{}", block.index()))
}

pub(crate) struct GlobalContext<'mir> {
    pub unit: &'mir MIRUnit,
    pub sse_enabled: bool,
    pub prototypes: LMIRFunctionMap,
    pub functions: Vec<LMIRFunction>,
    pub globals: Vec<LMIRGlobalValue>,
    pub global_indices: FxHashMap<MIRGlobalID, u32>,
    strings: FxHashMap<String, u32>,
    source_lines: FxHashMap<PathBuf, Option<SourceLines>>,
}

struct SourceLines {
    byte_len: usize,
    newlines: Vec<usize>,
}

impl<'mir> GlobalContext<'mir> {
    pub fn new(unit: &'mir MIRUnit, sse_enabled: bool) -> Self {
        Self {
            unit,
            sse_enabled,
            prototypes: LMIRFunctionMap::new(),
            functions: Vec::new(),
            globals: Vec::new(),
            global_indices: FxHashMap::default(),
            strings: FxHashMap::default(),
            source_lines: FxHashMap::default(),
        }
    }

    pub fn string(&mut self, text: &str) -> u32 {
        if let Some(index) = self.strings.get(text) {
            return *index;
        }
        let index = self.globals.len() as u32;
        self.globals.push(LMIRGlobalValue {
            name: CHLIdent::new(format!(".str.{index}")),
            ty: LMIRGlobalType::StringLiteral(text.to_owned()),
            linkage: LinkageType::Static,
            section: None,
        });
        self.strings.insert(text.to_owned(), index);
        index
    }

    pub fn source_line(&mut self, path: &Path, offset: usize) -> Option<usize> {
        let source = self
            .source_lines
            .entry(path.to_path_buf())
            .or_insert_with(|| {
                let bytes = std::fs::read(path).ok()?;
                let newlines = bytes
                    .iter()
                    .enumerate()
                    .filter_map(|(index, &byte)| (byte == b'\n').then_some(index))
                    .collect();
                Some(SourceLines {
                    byte_len: bytes.len(),
                    newlines,
                })
            })
            .as_ref()?;
        (offset <= source.byte_len)
            .then(|| source.newlines.partition_point(|&newline| newline < offset) + 1)
    }

    /// The function and block that the address of one of its labels refers to.
    pub fn block_address(&self, function: MIRFunctionID, label: &str) -> (CHLIdent, LMIRBlockID) {
        let function = self
            .unit
            .function(function)
            .expect("block address of an unknown function");
        let block = function
            .body()
            .and_then(|body| body.address_label(label))
            .expect("block address of an unknown label");
        (function.prototype().symbol_name.clone(), block_id(block))
    }

    pub fn finish(self) -> LMIRUnit {
        LMIRUnit {
            architecture: self.unit.types().architecture().clone(),
            fn_map: self.prototypes,
            fn_defs: self.functions,
            global_vars: self.globals,
        }
    }
}

pub(crate) struct FunctionContext<'a, 'mir> {
    pub global: &'a mut GlobalContext<'mir>,
    pub function: &'mir MIRFunction,
    pub body: &'mir MIRBody,
    pub prototype: LMIRFunctionPrototype,
    pub blocks: Vec<LMIRBasicBlock>,
    pub block_indices: FxHashMap<MIRBasicBlockID, usize>,
    pub current_block: usize,
    pub next_register: usize,
    pub places: FxHashMap<MIRPlaceID, LMIRValue>,
}

impl<'a, 'mir> FunctionContext<'a, 'mir> {
    pub fn new(
        global: &'a mut GlobalContext<'mir>,
        function: &'mir MIRFunction,
        body: &'mir MIRBody,
        prototype: LMIRFunctionPrototype,
    ) -> Self {
        Self {
            global,
            function,
            body,
            prototype,
            blocks: Vec::new(),
            block_indices: FxHashMap::default(),
            current_block: 0,
            next_register: 0,
            places: FxHashMap::default(),
        }
    }

    pub fn types(&self) -> &MIRTypeRegistry {
        self.global.unit.types()
    }

    pub fn ty(&self, ty: MIRTypeID) -> LMIRType {
        convert_type(ty, self.types())
    }

    pub fn is_volatile(&self, ty: MIRTypeID) -> bool {
        self.types()
            .definition(ty)
            .is_some_and(|def| def.metadata().contains(MIRTypeMetadata::VOLATILE))
    }

    pub fn pointer(&self) -> LMIRType {
        LMIRType::default_pointer(self.types().architecture())
    }

    pub fn reg(&self, id: MIRRegister) -> LMIRValue {
        LMIRValue::Register {
            register: LMIRRegister::new(format!("mir.{}", id.index())),
            ty: self.ty(self.body.register(id).ty()),
        }
    }

    pub fn emit(&mut self, kind: LMIRInstructionKind, ty: LMIRType, result: Option<LMIRRegister>) {
        self.blocks[self.current_block].body.push(LMIRInstruction {
            kind,
            value_type: ty,
            result,
        });
    }

    pub fn integer(&self, value: i128, ty: LMIRIntegerType) -> LMIRValue {
        LMIRValue::IntImmediate {
            ty: LMIRType::with_implicit_abi(self.types().architecture(), LMIRTypeKind::Integer(ty)),
            val: value as i64,
        }
    }

    pub fn target(&self, target: &chl_mir::MIRBlockTarget) -> LMIRBlockTarget {
        LMIRBlockTarget::new(self.blocks[self.block_indices[&target.block]].id.clone())
    }

    pub fn finish(self) -> LMIRFunction {
        LMIRFunction {
            prototype: self.prototype,
            blocks: self.blocks,
        }
    }
}
