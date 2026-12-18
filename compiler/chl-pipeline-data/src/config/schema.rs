use std::path::PathBuf;

use chl_compile_config::{
    CompilationFlags, CompilerBackend, CompilerConfig, OptimizationLevel, StrictFlags, UnsafeFlags,
};
use chl_namespace::chl_library_directory;

pub const DEBUG_PROFILE: &str = "debug";

#[derive(Debug, Clone)]
pub struct ProjectConfig {
    pub root: PathBuf,
    pub packages: Vec<PackageConfig>,
    pub profiles: Vec<ProfileConfig>,
    pub targets: Vec<TargetConfig>,
}

#[derive(Debug, Clone)]
pub struct PackageConfig {
    pub name: String,
    pub root: PathBuf,
    pub source_root: PathBuf,
    pub mounts: Vec<Mount>,
    pub deps: Vec<usize>,
    pub library: Option<LibraryConfig>,
    pub includes: Vec<IncludeSpec>,
    pub defines: Vec<(String, String)>,
    pub objects: Vec<PathBuf>,
    pub links: Vec<LinkEntry>,
    pub core_adapter: Option<CoreAdapter>,
    pub flags: CompilationFlags,
}

#[derive(Debug, Clone, Default)]
pub struct LibraryConfig {
    pub matches: Vec<String>,
    pub excludes: Vec<String>,
}

#[derive(Debug, Clone)]
pub struct Mount {
    pub prefix: String,
    pub target: MountTarget,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MountTarget {
    Std,
    Package(usize),
}

#[derive(Debug, Clone)]
pub struct IncludeSpec {
    pub source: IncludeSpecSource,
    pub alias: Option<String>,
}

#[derive(Debug, Clone)]
pub enum IncludeSpecSource {
    Directory(PathBuf),
    Glob { base: PathBuf, pattern: String },
}

#[derive(Debug, Clone)]
pub struct ProfileConfig {
    pub name: String,
    pub settings: ProfileSettings,
}

#[derive(Debug, Clone, Default)]
pub struct ProfileSettings {
    pub optimization: Option<OptimizationLevel>,
    pub backend: Option<CompilerBackend>,
    pub no_analysis: Option<bool>,
    pub no_assert: Option<bool>,
    pub strict_flags: StrictFlags<Option<bool>>,
    pub defines: Vec<(String, String)>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum CoreAdapter {
    Hosted,
    Bare,
    Target(usize),
}

impl CoreAdapter {
    pub fn parse_builtin(name: &str) -> Result<Self, String> {
        match name {
            "hosted" => Ok(Self::Hosted),
            "bare" => Ok(Self::Bare),
            other => Err(format!("unknown core adapter '{other}', expected hosted or bare")),
        }
    }

    pub fn builtin_path(self) -> Option<PathBuf> {
        match self {
            Self::Hosted => Some(PathBuf::from(chl_library_directory("core/adapters/hosted"))),
            Self::Bare => Some(PathBuf::from(chl_library_directory("core/adapters/bare"))),
            Self::Target(_) => None,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TargetKind {
    Executable,
    FfiLib,
    CoreAdapter,
}

#[derive(Debug, Clone)]
pub struct TargetConfig {
    pub name: String,
    pub kind: TargetKind,
    pub package: usize,
    pub matches: Vec<String>,
    pub excludes: Vec<String>,
    pub headers: Vec<String>,
    pub ffi_includes: Vec<FfiInclude>,
    pub core_adapter: Option<CoreAdapter>,
    pub flags: CompilationFlags,
}

#[derive(Debug, Clone)]
pub struct FfiInclude {
    pub target: usize,
    pub prefix: Option<String>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LinkEntry {
    pub name: String,
    pub kind: LinkKind,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LinkKind {
    System,
    Static,
    Dynamic,
}

impl ProfileSettings {
    pub fn compiler(&self, backend: CompilerBackend) -> CompilerConfig {
        CompilerConfig {
            optimization_level: self.optimization.unwrap_or_default(),
            strict_flags: self.strict_flags.resolve(),
            unsafe_flags: UnsafeFlags {
                no_assert: self.no_assert.unwrap_or_default(),
                no_analysis: self.no_analysis.unwrap_or_default(),
            },
            ..CompilerConfig::new(backend)
        }
    }

    pub fn inherit(mut self, base: &ProfileSettings) -> Self {
        self.optimization = self.optimization.or(base.optimization);
        self.backend = self.backend.or(base.backend);
        self.no_analysis = self.no_analysis.or(base.no_analysis);
        self.no_assert = self.no_assert.or(base.no_assert);
        self.strict_flags = self.strict_flags.inherit(base.strict_flags);
        self.defines = base.defines.iter().cloned().chain(self.defines).collect();
        self
    }
}

impl ProjectConfig {
    pub fn profile(&self, name: &str) -> Option<&ProfileConfig> {
        self.profiles.iter().find(|profile| profile.name == name)
    }

    pub fn target(&self, name: &str) -> Option<usize> {
        self.selectable().find(|index| self.targets[*index].name == name)
    }

    pub fn executables(&self) -> Vec<usize> {
        self.selectable()
            .filter(|index| self.targets[*index].kind == TargetKind::Executable)
            .collect()
    }

    pub fn selectable(&self) -> impl Iterator<Item = usize> + '_ {
        (0..self.targets.len()).filter(|index| {
            let target = &self.targets[*index];
            target.package == 0 && target.kind != TargetKind::CoreAdapter
        })
    }

    pub fn dep_closure(&self, package: usize) -> Vec<usize> {
        let mut closure = vec![package];
        let mut index = 0;
        while index < closure.len() {
            for dep in &self.packages[closure[index]].deps {
                if !closure.contains(dep) {
                    closure.push(*dep);
                }
            }
            index += 1;
        }
        closure
    }
}
