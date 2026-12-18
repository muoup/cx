use chl_namespace::{
    mangling::mangle_namespace_symbol,
    module::{NamespacePath, QualifiedName},
};
use chl_compile_config::ArchitectureConfig;
use chl_util::identifier::CHLIdent;

use crate::{LMIRABISlot, LMIRFunctionPrototype, LMIRFunctionSignature, LMIRParameter, LMIRParameterABI, LMIRReturnABI, LinkageType, types::LMIRType};

#[derive(Debug, Clone, Copy)]
pub struct LMIRCompilerFunction {
    pub module_path: &'static str,
    pub name: &'static str,

    pub prototype_factory: fn(ArchitectureConfig) -> LMIRFunctionPrototype,
}

impl LMIRCompilerFunction {
    pub fn qualified_name(self) -> QualifiedName {
        QualifiedName::new(
            NamespacePath::from(self.module_path),
            CHLIdent::new(self.name),
        )
    }

    pub fn symbol_name(self) -> String {
        mangle_namespace_symbol(&QualifiedName {
            namespace: NamespacePath::from(self.module_path),
            name: CHLIdent::new(self.name),
        })
    }
}

pub const ASSERTION: LMIRCompilerFunction = LMIRCompilerFunction {
    module_path: "core::intrinsic::assertion",
    name: "__compiler_assert",

    prototype_factory: assertion_prototype,
};

pub const COMPILER_FUNCTIONS: &[LMIRCompilerFunction] = &[ASSERTION];

fn assertion_prototype(arch: ArchitectureConfig) -> LMIRFunctionPrototype {
    let pointer = LMIRType::default_pointer(&arch);
    
    LMIRFunctionPrototype {
        name: CHLIdent::new(ASSERTION.symbol_name()),
        linkage: LinkageType::External,
        section: None,
        signature: LMIRFunctionSignature {
            return_type: LMIRType::unit(),
            return_abi: LMIRReturnABI::Void,
            params: vec![
                LMIRParameter {
                    name: Some(CHLIdent::new("condition")),
                    ty: LMIRType::bool(),
                    abi: LMIRParameterABI::Direct {
                        slots: vec![LMIRABISlot {
                            ty: LMIRType::bool(),
                            offset: 0,
                        }],
                    },
                },
                LMIRParameter {
                    name: Some(CHLIdent::new("message")),
                    ty: pointer.clone(),
                    abi: LMIRParameterABI::Direct {
                        slots: vec![LMIRABISlot {
                            ty: pointer,
                            offset: 0,
                        }],
                    },
                },
            ],
            var_args: false,
        },
    }
}
