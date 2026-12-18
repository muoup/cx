pub mod float;
pub mod int;
pub mod intrinsics;
pub mod storage;

use crate::env::function::{LocalLoweringContext, comptime::ComptimeScope, scope::Bindings};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ScalarFault {
    ZeroDivisor,
    Undefined,
}

pub fn open_scope(context: &mut LocalLoweringContext) -> usize {
    let scopes = context.comptime_mut().scopes_mut();
    let parent = scopes.top();

    scopes.push(ComptimeScope::default(), Some(parent), Bindings::default())
}

pub fn close_scope(context: &mut LocalLoweringContext) {
    context.comptime_mut().scopes_mut().pop();
}
