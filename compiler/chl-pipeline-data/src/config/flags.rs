use chl_target::{CodeModel, CodegenOptions, RelocModel};

#[derive(Debug, Clone, Default, PartialEq, Eq, Hash)]
pub struct CompilationFlags {
    pub freestanding: bool,
    pub nostdlib: bool,
    pub nostdinc: bool,
    pub no_red_zone: bool,
    pub code_model: Option<CodeModel>,
    pub reloc_model: Option<RelocModel>,
    pub target_features: Vec<String>,
}

impl CompilationFlags {
    pub fn apply(&mut self, flag: &str) -> Result<(), String> {
        match flag {
            "--freestanding" => self.freestanding = true,
            "--nostdlib" => self.nostdlib = true,
            "--nostdinc" => self.nostdinc = true,
            "--no-red-zone" => self.no_red_zone = true,
            _ if flag.starts_with("--code-model=") => {
                let value = &flag["--code-model=".len()..];
                self.code_model = Some(parse_code_model(value)?);
            }
            _ if flag.starts_with("--reloc-model=") => {
                let value = &flag["--reloc-model=".len()..];
                self.reloc_model = Some(parse_reloc_model(value)?);
            }
            _ if flag.starts_with("--target-features=") => {
                let value = &flag["--target-features=".len()..];
                self.push_target_features(value)?;
            }
            other => return Err(format!("unknown compilation flag '{other}'")),
        }
        Ok(())
    }

    pub fn push_target_features(&mut self, value: &str) -> Result<(), String> {
        let mut added = false;
        for feature in value.split(',').map(str::trim).filter(|f| !f.is_empty()) {
            if !feature.starts_with('+') && !feature.starts_with('-') {
                return Err(format!(
                    "invalid target feature '{feature}', expected '+feature' or '-feature'"
                ));
            }
            self.target_features.push(feature.to_string());
            added = true;
        }
        if !added {
            return Err("option '--target-features' requires at least one feature".into());
        }
        Ok(())
    }

    pub fn is_flag(arg: &str) -> bool {
        matches!(
            arg,
            "--freestanding" | "--nostdlib" | "--nostdinc" | "--no-red-zone"
        ) || arg.starts_with("--code-model=")
            || arg.starts_with("--reloc-model=")
            || arg.starts_with("--target-features=")
    }

    pub fn merge(&self, overlay: &Self) -> Self {
        let mut target_features = self.target_features.clone();
        target_features.extend(overlay.target_features.iter().cloned());
        Self {
            freestanding: self.freestanding || overlay.freestanding,
            nostdlib: self.nostdlib || overlay.nostdlib,
            nostdinc: self.nostdinc || overlay.nostdinc,
            no_red_zone: self.no_red_zone || overlay.no_red_zone,
            code_model: overlay.code_model.or(self.code_model),
            reloc_model: overlay.reloc_model.or(self.reloc_model),
            target_features,
        }
    }

    pub fn codegen_options(&self) -> CodegenOptions {
        CodegenOptions {
            freestanding: self.freestanding,
            no_red_zone: self.no_red_zone,
            code_model: self.code_model.unwrap_or_default(),
            reloc_model: self.reloc_model.unwrap_or_default(),
            target_features: self.target_features.join(","),
        }
    }
}

pub fn parse_code_model(value: &str) -> Result<CodeModel, String> {
    match value {
        "default" => Ok(CodeModel::Default),
        "small" => Ok(CodeModel::Small),
        "kernel" => Ok(CodeModel::Kernel),
        "medium" => Ok(CodeModel::Medium),
        "large" => Ok(CodeModel::Large),
        other => Err(format!(
            "unknown code model '{other}', expected default, small, kernel, medium, or large"
        )),
    }
}

pub fn parse_reloc_model(value: &str) -> Result<RelocModel, String> {
    match value {
        "default" => Ok(RelocModel::Default),
        "static" => Ok(RelocModel::Static),
        "pic" => Ok(RelocModel::Pic),
        "dynamic-no-pic" => Ok(RelocModel::DynamicNoPic),
        other => Err(format!(
            "unknown relocation model '{other}', expected default, static, pic, or dynamic-no-pic"
        )),
    }
}
