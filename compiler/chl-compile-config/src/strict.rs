#[derive(Debug, Default, Clone, Copy)]
pub struct StrictFlags<T = bool> {
    pub explicit_return: T,
}

impl StrictFlags<Option<bool>> {
    pub fn set(&mut self, name: &str, enabled: bool) -> Result<(), String> {
        match name {
            "explicit-return" => self.explicit_return = Some(enabled),
            _ => return Err(format!("unknown strict flag '{name}'")),
        }
        Ok(())
    }

    pub fn inherit(self, base: Self) -> Self {
        Self {
            explicit_return: self.explicit_return.or(base.explicit_return),
        }
    }

    pub fn resolve(self) -> StrictFlags {
        StrictFlags {
            explicit_return: self.explicit_return.unwrap_or_default(),
        }
    }
}
