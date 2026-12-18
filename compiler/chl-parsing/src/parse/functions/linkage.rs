use crate::parse::ParserData;
use chl_hir::ast::{
    function::{HIRFunctionKind, HIRFunctionPrototype},
    modifiers::{HIRSymbolNameScheme, LinkageMode},
};
use chl_namespace::module::QualifiedName;

pub(crate) fn resolve(
    data: &mut ParserData,
    prototype: &mut HIRFunctionPrototype,
    file_scope: bool,
) -> HIRSymbolNameScheme {
    if !data.c_mode {
        return data.naming(prototype.linkage);
    }
    let HIRFunctionKind::Standard(name) = &prototype.kind else {
        return data.naming(prototype.linkage);
    };
    let name = QualifiedName::new(
        data.pp_contents.module_symbols.namespace.clone(),
        name.clone(),
    );
    if prototype.linkage != LinkageMode::Static
        && data.c_function_linkages.get(&name) == Some(&LinkageMode::Static)
    {
        prototype.linkage = LinkageMode::Static;
    }
    if file_scope {
        data.c_function_linkages
            .entry(name)
            .or_insert(prototype.linkage);
    }
    data.naming(prototype.linkage)
}
