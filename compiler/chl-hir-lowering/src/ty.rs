use chl_hir::ast::types::Qualifier;
use chl_hir::ast::{
    function::HIRFunctionPrototype,
    modifiers::{HIR_CONST, HIR_VOLATILE},
    types::{
        ANONYMOUS_MEMBER_PREFIX, HIRAggregateAttributes, HIRAlignment, HIRField, HIRMoveSemantics,
        HIRTagKind, HIRType, HIRTypeKind,
    },
};
use chl_hmir::{
    HMIRContract, HMIRFnSignature, HMIRFunctionStage,
    expr::{HMIRExprID, HMIRExprKind, literal::HMIRLiteral, op::HMIRTypeOp},
    ty::{
        HMIRExprTypeKind,
        aggregate::{HMIRDeclaredMove, HMIRFieldDef, HMIRMoveSemantics, HMIRTypeSemantics},
    },
    unit::function::HMIRFnParam,
};
use chl_log::{CHLResult, catalogue::typecheck};
use chl_namespace::module::QualifiedName;
use chl_tokens::TokenRange;
use chl_util::identifier::CHLIdent;

use crate::{
    body::{BodyLowering, Symbol},
    def::declared_params,
    expr::{call::lower_arguments, lower_expr},
    log::log_hir_error,
};

pub(crate) fn lower_type<'a>(context: &mut BodyLowering<'a>, ty: &'a HIRType) -> CHLResult<HMIRExprID> {
    let lowered = lower_unqualified_type(context, ty)?;
    if matches!(ty.kind, HIRTypeKind::Auto) {
        return Ok(lowered);
    }

    let semantics = HMIRTypeSemantics {
        constant: ty.specifiers & HIR_CONST != 0,
        volatile: ty.specifiers & HIR_VOLATILE != 0,
        ..HMIRTypeSemantics::default()
    };
    if !semantics.constant && !semantics.volatile {
        return Ok(lowered);
    }
    let kind = HMIRExprTypeKind::Nominal { inner: lowered, strong_identifier: None };
    Ok(context.expr_type(kind, semantics, None, &ty.range))
}

pub(crate) fn lower_return_type<'a>(
    context: &mut BodyLowering<'a>,
    prototype: &'a HIRFunctionPrototype,
) -> CHLResult<HMIRExprID> {
    if prototype.noreturn {
        return Ok(context.type_ref(HMIRExprTypeKind::Unreachable, &prototype.return_type.range));
    }
    lower_type(context, &prototype.return_type)
}

fn lower_unqualified_type<'a>(context: &mut BodyLowering<'a>, ty: &'a HIRType) -> CHLResult<HMIRExprID> {
    let span = &ty.range;
    if let Some((params, result, qualifier)) = staged_signature(ty) {
        return lower_staged_type(context, params, result, qualifier, span);
    }

    let kind = match &ty.kind {
        HIRTypeKind::Identifier { name, args, .. } => {
            let callee = lower_type_name(context, name, ty.tag_kind(), span)?;
            let Some(args) = args else {
                return Ok(callee);
            };

            let (args, named) = lower_arguments(context, args)?;
            return Ok(context.push(HMIRExprKind::Call { callee, args, named }, span));
        }
        HIRTypeKind::Universe(q) => HMIRExprTypeKind::Type(*q),
        HIRTypeKind::Auto => return Ok(context.hole(span)),
        HIRTypeKind::Computed(expr) => {
            let operand = lower_expr(context, expr)?;
            return Ok(context.type_op(HMIRTypeOp::AsType(operand), span));
        }
        HIRTypeKind::Strong(inner) => HMIRExprTypeKind::Strong {
            inner: lower_type(context, inner)?,
            binding: None,
        },
        HIRTypeKind::ScopedTag(tag, ty) => {
            let name = ty.get_name().expect("a scoped tag has a name");
            let (local, new) = context.declare_tag(*tag, name, &ty.range)?;
            if !new {
                return Ok(context.push(HMIRExprKind::Local(local), span));
            }
            HMIRExprTypeKind::Strong {
                inner: lower_type(context, ty)?,
                binding: Some(local),
            }
        }
        HIRTypeKind::Staged(..) => unreachable!("handled as a staged signature above"),
        HIRTypeKind::ExplicitSizedArray(element, length) => {
            let element = lower_type(context, element)?;
            let length = lower_expr(context, length)?;
            HMIRExprTypeKind::Array { element, length }
        }
        HIRTypeKind::ImplicitSizedArray(element) => {
            let element = lower_type(context, element)?;
            let length = context.push(HMIRExprKind::Literal(HMIRLiteral::Unit), span);
            HMIRExprTypeKind::Array { element, length }
        }
        HIRTypeKind::MemoryReference { inner_type, .. } => HMIRExprTypeKind::ReferenceTo {
            inner: lower_type(context, inner_type)?,
            bitfield: None,
            unaligned: false,
        },
        HIRTypeKind::Aligned { inner, alignment } => {
            let inner = lower_type(context, inner)?;
            let alignment = match alignment {
                HIRAlignment::Expr(expr) => lower_expr(context, expr)?,
                HIRAlignment::Type(ty) => lower_type(context, ty)?,
            };
            HMIRExprTypeKind::Aligned { inner, alignment }
        }
        HIRTypeKind::PointerTo { inner_type, kind } => HMIRExprTypeKind::PointerTo {
            inner: lower_type(context, inner_type)?,
            kind: *kind,
        },
        HIRTypeKind::Structured {
            name,
            attributes,
            fields,
        } => {
            let fields = lower_fields(context, fields)?;
            let kind = HMIRExprTypeKind::Struct {
                fields,
                packed: attributes.packed,
            };
            return lower_aggregate_type(context, name.as_ref(), kind, attributes, span);
        }
        HIRTypeKind::Union {
            name,
            fields,
            attributes,
        } => {
            let fields = lower_fields(context, fields)?;
            let kind = HMIRExprTypeKind::Union {
                fields,
                packed: attributes.packed,
            };
            return lower_aggregate_type(context, name.as_ref(), kind, attributes, span);
        }
        HIRTypeKind::TaggedUnion {
            name,
            attributes,
            variants,
        } => {
            let fields = variants
                .iter()
                .map(|variant| {
                    let name = variant.name.clone();
                    Ok(match &variant.payload {
                        Some(ty) => HMIRFieldDef::new(Some(name), lower_type(context, ty)?, None),
                        None => {
                            let void = context.type_ref(HMIRExprTypeKind::Void, &variant.range);
                            HMIRFieldDef::payloadless(name, void)
                        }
                    })
                })
                .collect::<CHLResult<_>>()?;
            let kind = HMIRExprTypeKind::TaggedUnion { fields };
            return lower_aggregate_type(context, name.as_ref(), kind, attributes, span);
        }
        HIRTypeKind::Function { prototype, c_form } => HMIRExprTypeKind::Function {
            signature: lower_function_type(context, prototype)?,
            decays: *c_form,
        },
    };

    Ok(context.expr_type(kind, HMIRTypeSemantics::default(), None, span))
}

fn lower_type_name(
    context: &mut BodyLowering<'_>,
    name: &QualifiedName,
    tag: Option<HIRTagKind>,
    span: &TokenRange,
) -> CHLResult<HMIRExprID> {
    Ok(match context.lookup(name, tag) {
        Symbol::Local(local) => context.push(HMIRExprKind::Local(local), span),
        Symbol::Def(def) => context.push(HMIRExprKind::Def(def), span),
        Symbol::Name => context.push(
            HMIRExprKind::Name {
                name: name.clone(),
                tag,
            },
            span,
        ),
    })
}

// The shape of a staged value: '^T', or a comptime function over code such as 'fn(^A) -> ^T'.
// The result is listed by the type of code it carries; parameters are as declared.
fn staged_signature(ty: &HIRType) -> Option<(Vec<&HIRType>, &HIRType, Qualifier)> {
    match &ty.kind {
        HIRTypeKind::Staged(result, qualifier) => Some((Vec::new(), result, *qualifier)),
        HIRTypeKind::Function { prototype, .. } if !prototype.noreturn => {
            let HIRTypeKind::Staged(result, qualifier) = &prototype.return_type.kind else {
                return None;
            };
            Some((
                prototype.params.iter().map(|param| &param.ty).collect(),
                result,
                *qualifier,
            ))
        }
        _ => None,
    }
}

fn lower_staged_type<'a>(
    context: &mut BodyLowering<'a>,
    params: Vec<&'a HIRType>,
    result: &'a HIRType,
    qualifier: Qualifier,
    span: &TokenRange,
) -> CHLResult<HMIRExprID> {
    let kind = HMIRExprTypeKind::Staged(lower_type(context, result)?, qualifier);
    let result = context.expr_type(kind, HMIRTypeSemantics::default(), None, span);
    if params.is_empty() {
        return Ok(result);
    }
    let params = params
        .into_iter()
        .map(|param| Ok(HMIRFnParam::new(false, lower_type(context, param)?)))
        .collect::<CHLResult<_>>()?;
    let stage = HMIRFunctionStage::Comptime;
    let signature = HMIRFnSignature::new(stage, params, result, false, HMIRContract::default());

    let kind = HMIRExprTypeKind::Function { signature, decays: false };
    Ok(context.expr_type(kind, HMIRTypeSemantics::default(), None, span))
}

fn lower_function_type<'a>(
    context: &mut BodyLowering<'a>,
    prototype: &'a HIRFunctionPrototype,
) -> CHLResult<HMIRFnSignature<HMIRExprID>> {
    let params = declared_params(prototype)
        .iter()
        .map(|param| {
            if let Some(default) = &param.default {
                return log_hir_error(
                    &default.range,
                    &typecheck::INVALID_CONTEXT,
                    ("a default".into(), "a function type".into()),
                );
            }
            let ty = lower_type(context, &param.ty)?;
            Ok(HMIRFnParam::new(param.comptime, ty))
        })
        .collect::<CHLResult<_>>()?;
    let return_type = lower_return_type(context, prototype)?;
    let stage = if prototype.comptime {
        HMIRFunctionStage::Comptime
    } else {
        HMIRFunctionStage::Runtime
    };

    Ok(HMIRFnSignature::new(
        stage,
        params,
        return_type,
        prototype.var_args,
        HMIRContract::default(),
    ))
}

fn lower_fields<'a>(
    context: &mut BodyLowering<'a>,
    fields: &'a [HIRField],
) -> CHLResult<Vec<HMIRFieldDef<HMIRExprID>>> {
    fields
        .iter()
        .map(|field| {
            Ok(match field {
                // An anonymous member has no name of its own; its members are found through it
                HIRField::Standard { name, ty } => HMIRFieldDef::new(
                    (!name.starts_with(ANONYMOUS_MEMBER_PREFIX))
                        .then(|| CHLIdent::from(name.as_str())),
                    lower_type(context, ty)?,
                    None,
                ),
                HIRField::Bitfield {
                    name,
                    integer_type,
                    width,
                } => HMIRFieldDef::new(
                    name.as_deref().map(CHLIdent::from),
                    lower_type(context, integer_type)?,
                    Some(*width),
                ),
            })
        })
        .collect()
}

// Each declaration is a type of its own, which the expression it lowers to identifies
fn lower_aggregate_type(
    context: &mut BodyLowering<'_>,
    name: Option<&CHLIdent>,
    kind: HMIRExprTypeKind,
    attributes: &HIRAggregateAttributes,
    span: &TokenRange,
) -> CHLResult<HMIRExprID> {
    let move_semantics = match &attributes.copy_traits {
        Some(source) => {
            let source = QualifiedName::new_raw(CHLIdent::from(source.as_str()));
            HMIRDeclaredMove::CopyTraits(lower_type_name(context, &source, None, span)?)
        }
        None => HMIRDeclaredMove::Explicit(match attributes.semantics {
            HIRMoveSemantics::POD => HMIRMoveSemantics::POD,
            HIRMoveSemantics::Nocopy => HMIRMoveSemantics::Nocopy,
            HIRMoveSemantics::Nodrop => HMIRMoveSemantics::Nodrop,
        }),
    };
    let semantics = HMIRTypeSemantics {
        constant: false,
        volatile: false,
        unsafe_move: attributes.unsafe_move,
        comptime: attributes.comptime,
        contextual: Default::default(),
        move_semantics,
        alignment: None,
    };

    Ok(context.expr_type(kind, semantics, name, span))
}
