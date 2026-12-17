#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Permission {
    Safe,
    Nonsafe,
    Unsafe,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Expectations {
    permission: Permission,
    pure: bool,
    escaping: bool,
    constexpr_only: bool,
    unevaluated: bool,
}

impl Expectations {
    pub fn new(permission: Permission) -> Self {
        Self {
            permission,
            pure: false,
            escaping: false,
            constexpr_only: false,
            unevaluated: false,
        }
    }

    pub fn unevaluated(mut self) -> Self {
        self.unevaluated = true;
        self
    }

    pub fn is_unevaluated(self) -> bool {
        self.unevaluated
    }

    pub fn allowing_escape(mut self) -> Self {
        self.escaping = true;
        self
    }

    pub(crate) fn without_escape(mut self) -> Self {
        self.escaping = false;
        self
    }

    pub fn allows_escape(self) -> bool {
        self.escaping
    }

    pub(crate) fn expecting_constexpr(mut self) -> Self {
        self.constexpr_only = true;
        self
    }

    pub(crate) fn requires_constexpr(self) -> bool {
        self.constexpr_only
    }

    pub fn permitting(mut self, permission: Permission) -> Self {
        self.permission = permission;
        self
    }

    pub fn expecting_pure(mut self) -> Self {
        self.pure = true;
        self
    }

    pub fn allows_impure(self) -> bool {
        self.unevaluated || !self.pure || self.permission == Permission::Unsafe
    }

    pub fn allows_nonsafe(self) -> bool {
        self.unevaluated || self.permission >= Permission::Nonsafe
    }
}
