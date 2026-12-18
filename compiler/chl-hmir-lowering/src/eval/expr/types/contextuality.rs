use chl_hmir::{
    HMIRFnSignature, HMIRFunctionStage,
    ty::{Contextuality, HMIRTypeID, HMIRTypeKind, context::HMIRTypeContext},
};
use chl_log::CHLResult;
use chl_tokens::TokenRange;

use crate::{
    env::HMIREnvironment,
    eval::{staged, types},
};

pub(crate) fn polymorphic(env: &HMIREnvironment, ty: HMIRTypeID) -> bool {
    matches!(
        env.resolve_kind(ty),
        HMIRTypeKind::Type(Contextuality::Polymorphic)
            | HMIRTypeKind::Staged(_, Contextuality::Polymorphic)
    )
}

pub(crate) fn instantiate(
    env: &mut HMIREnvironment,
    ty: HMIRTypeID,
    mode: Contextuality,
    span: &TokenRange,
) -> CHLResult<HMIRTypeID> {
    match *env.resolve_kind(ty) {
        HMIRTypeKind::Type(Contextuality::Polymorphic) => {
            Ok(types::realize(env, HMIRTypeKind::Type(mode), span))
        }
        HMIRTypeKind::Staged(inner, Contextuality::Polymorphic) => {
            staged::code_type(env, inner, mode, span)
        }
        _ => Ok(ty),
    }
}

pub(crate) fn infer(
    env: &mut HMIREnvironment,
    target: HMIRTypeID,
    actual: HMIRTypeID,
    span: &TokenRange,
) -> CHLResult<HMIRTypeID> {
    if !polymorphic(env, target) {
        return Ok(target);
    }
    let mode = types::contextuality(env, env.referent(actual));
    instantiate(env, target, mode, span)
}

pub(crate) fn accepts_callback(
    env: &HMIREnvironment,
    supplied: &HMIRFnSignature<HMIRTypeID>,
    expected: &HMIRFnSignature<HMIRTypeID>,
) -> bool {
    if supplied.stage() != HMIRFunctionStage::Comptime
        || expected.stage() != HMIRFunctionStage::Comptime
        || supplied.is_variadic() != expected.is_variadic()
        || supplied.contract().is_safe() != expected.contract().is_safe()
        || supplied.params().len() != expected.params().len()
    {
        return false;
    }
    let mode = |ty, binding| match env.resolve_kind(ty) {
        HMIRTypeKind::Type(m) | HMIRTypeKind::Staged(_, m) if *m != Contextuality::Polymorphic => {
            *m
        }
        _ => binding,
    };
    let compatible = |from, to, input, output| match (env.resolve_kind(from), env.resolve_kind(to))
    {
        (HMIRTypeKind::Staged(a, _), HMIRTypeKind::Staged(b, _)) if env.same_type(*a, *b) => {
            input <= output
        }
        (HMIRTypeKind::Type(_), HMIRTypeKind::Type(_)) => input <= output,
        _ => env.same_type(from, to),
    };
    [Contextuality::Independent, Contextuality::Contextual]
        .into_iter()
        .all(|binding| {
            let mut inferred = Contextuality::Independent;
            for (param, arg) in supplied.params().iter().zip(expected.params()) {
                let input = mode(*arg.ty(), binding);
                if param.comptime() != arg.comptime()
                    || !compatible(*arg.ty(), *param.ty(), input, mode(*param.ty(), input))
                {
                    return false;
                }
                if polymorphic(env, *param.ty()) {
                    inferred = inferred.max(input);
                }
            }
            let (from, to) = (*supplied.return_type(), *expected.return_type());
            compatible(from, to, mode(from, inferred), mode(to, binding))
        })
}
