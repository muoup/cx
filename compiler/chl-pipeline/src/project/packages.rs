use std::path::{Path, PathBuf};

use chl_lexer::{IncludeRoot, IncludeSource};
use chl_log::CHLResult;
use chl_pipeline_data::config::{
    CoreAdapter, IncludeSpec, IncludeSpecSource, MountTarget, ProfileSettings, ProjectConfig,
    TargetKind,
};
use chl_pipeline_data::package::{Package, PackageId, Packages};
use chl_util::identifier::CHLIdent;

use super::sources::{is_c, library_sources, target_sources};
use crate::sources::expand_headers;

pub struct ProjectPackages {
    pub packages: Packages,
    ids: Vec<PackageId>,
}

impl ProjectPackages {
    pub fn new(
        project: &ProjectConfig,
        profile: &ProfileSettings,
        profile_directory: &Path,
        core_adapter: CoreAdapter,
    ) -> CHLResult<Self> {
        let mut packages = Packages::new(profile.defines.clone(), core_adapter.builtin_path());
        let mut ids = Vec::new();
        for (index, package) in project.packages.iter().enumerate() {
            let includes = package.includes.iter().map(include_root).collect::<CHLResult<Vec<_>>>()?;
            let exports = library_sources(project, index)?.into_iter().filter(|path| !is_c(path)).collect();
            ids.push(packages.push(Package {
                includes,
                defines: profile.defines.iter().chain(&package.defines).cloned().collect(),
                exports: Some(exports),
                ..Package::new(Some(CHLIdent::new(package.name.as_str())), package.source_root.clone())
            }));
        }
        for (package, id) in project.packages.iter().zip(&ids) {
            let mut mounts = package
                .mounts
                .iter()
                .map(|mount| {
                    let target = match mount.target {
                        MountTarget::Std => PackageId::STD,
                        MountTarget::Package(index) => ids[index],
                    };
                    (CHLIdent::new(mount.prefix.as_str()), target)
                })
                .collect::<Vec<_>>();
            let core = CHLIdent::new("core");
            if !mounts.iter().any(|(prefix, _)| prefix == &core) {
                mounts.push((core, PackageId::CORE));
            }
            packages.get_mut(*id).mounts = mounts;
        }
        if let CoreAdapter::Target(target_index) = core_adapter {
            configure_custom_adapter(project, profile, &mut packages, &ids, target_index)?;
        }
        for (index, target) in project.targets.iter().enumerate() {
            if target.ffi_includes.is_empty() {
                continue;
            }
            let roots = target
                .ffi_includes
                .iter()
                .map(|include| IncludeRoot {
                    source: IncludeSource::Generated {
                        directory: header_directory(project, profile_directory, include.target),
                        library: project.targets[include.target].name.clone(),
                    },
                    alias: include.prefix.clone(),
                })
                .collect::<Vec<_>>();
            let unit_includes = &mut packages.get_mut(ids[target.package]).unit_includes;
            for source in target_sources(project, index)?.into_iter().filter(|path| is_c(path)) {
                let existing = unit_includes.entry(source).or_default();
                for root in &roots {
                    if !existing.contains(root) {
                        existing.push(root.clone());
                    }
                }
            }
        }
        Ok(Self { packages, ids })
    }

    pub fn id(&self, package: usize) -> PackageId {
        self.ids[package]
    }
}

pub fn header_directory(project: &ProjectConfig, profile_directory: &Path, ffi_lib: usize) -> PathBuf {
    let target = &project.targets[ffi_lib];
    profile_directory.join("include").join(&project.packages[target.package].name).join(&target.name)
}

pub fn artifact_path(project: &ProjectConfig, profile_directory: &Path, target: usize) -> PathBuf {
    let config = &project.targets[target];
    let name = match config.kind {
        TargetKind::Executable => config.name.clone(),
        TargetKind::FfiLib => format!("{}.o", config.name),
        TargetKind::CoreAdapter => unreachable!("core-adapter targets do not produce artifacts"),
    };
    match config.package {
        0 => profile_directory.join(name),
        package => profile_directory.join("deps").join(&project.packages[package].name).join(name),
    }
}

fn configure_custom_adapter(
    project: &ProjectConfig,
    profile: &ProfileSettings,
    packages: &mut Packages,
    ids: &[PackageId],
    target_index: usize,
) -> CHLResult<()> {
    let sources = target_sources(project, target_index)?;
    let owner_index = project.targets[target_index].package;
    let owner = &project.packages[owner_index];
    let source_root = common_parent(&sources).unwrap_or_else(|| owner.source_root.clone());
    let includes = owner.includes.iter().map(include_root).collect::<CHLResult<Vec<_>>>()?;
    let mut mounts = vec![
        (CHLIdent::new("core_adapter"), PackageId::CORE_ADAPTER),
        (CHLIdent::new("core"), PackageId::CORE),
    ];
    for (prefix, target) in packages.get(ids[owner_index]).mounts.clone() {
        if !mounts.iter().any(|(existing, _)| existing == &prefix) {
            mounts.push((prefix, target));
        }
    }
    let owner_ident = CHLIdent::new(owner.name.as_str());
    if !mounts.iter().any(|(existing, _)| existing == &owner_ident) {
        mounts.push((owner_ident, ids[owner_index]));
    }
    let adapter = packages.get_mut(PackageId::CORE_ADAPTER);
    adapter.source_root = source_root;
    adapter.mounts = mounts;
    adapter.includes = includes;
    adapter.defines = profile.defines.iter().chain(&owner.defines).cloned().collect();
    adapter.exports = Some(sources.into_iter().collect());
    Ok(())
}

fn common_parent(paths: &[PathBuf]) -> Option<PathBuf> {
    let mut iter = paths.iter().filter_map(|path| path.parent());
    let mut prefix = iter.next()?.to_path_buf();
    for parent in iter {
        let mut common = PathBuf::new();
        for (a, b) in prefix.components().zip(parent.components()) {
            if a != b {
                break;
            }
            common.push(a.as_os_str());
        }
        prefix = common;
    }
    Some(prefix)
}

fn include_root(spec: &IncludeSpec) -> CHLResult<IncludeRoot> {
    let source = match &spec.source {
        IncludeSpecSource::Directory(directory) => IncludeSource::Directory(directory.clone()),
        IncludeSpecSource::Glob { base, pattern } => {
            let (fixed, files) = expand_headers(base, pattern)?;
            IncludeSource::Files { base: fixed, files: files.into_iter().collect() }
        }
    };
    Ok(IncludeRoot { source, alias: spec.alias.clone() })
}
