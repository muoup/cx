use crate::log::pipeline_error;
use chl_log::{CHLResult, catalogue::driver as catalogue};
use std::collections::BTreeSet;
use std::fs;
use std::path::{Path, PathBuf};

pub(crate) fn expand_patterns(
    base: &Path,
    matches: &[String],
    excludes: &[String],
) -> CHLResult<Vec<PathBuf>> {
    let mut selected = BTreeSet::new();
    for pattern in matches {
        selected.extend(pattern_matches(base, pattern)?);
    }
    for pattern in excludes {
        for path in pattern_matches(base, pattern)? {
            selected.remove(&path);
        }
    }

    if selected.is_empty() {
        return Err(pipeline_error(
            &catalogue::NO_SOURCES,
            Some(matches.join(", ")),
        ));
    }

    Ok(selected.into_iter().collect())
}

pub(crate) fn expand_headers(base: &Path, pattern: &str) -> CHLResult<(PathBuf, Vec<PathBuf>)> {
    let fixed = search_root(base, &normalize_pattern(pattern));
    let files = pattern_matches(base, pattern)?
        .into_iter()
        .filter_map(|path| base.join(path).strip_prefix(&fixed).ok().map(Path::to_path_buf))
        .collect::<Vec<_>>();
    if files.is_empty() {
        return Err(pipeline_error(&catalogue::NO_SOURCES, Some(pattern.to_string())));
    }
    Ok((fixed, files))
}

fn pattern_matches(base: &Path, raw_pattern: &str) -> CHLResult<BTreeSet<PathBuf>> {
    let pattern = normalize_pattern(raw_pattern);
    if pattern.is_empty() {
        return Err(pipeline_error(&catalogue::EMPTY_MATCH_PATTERN, ()));
    }
    if Path::new(pattern.as_str()).is_absolute() {
        return Err(pipeline_error(&catalogue::ABSOLUTE_MATCH_PATTERN, pattern));
    }

    let mut matches = BTreeSet::new();
    let root = search_root(base, pattern.as_str());
    if root.exists() {
        collect_matches(base, &root, pattern.as_str(), &mut matches)?;
    }
    Ok(matches)
}

fn normalize_pattern(pattern: &str) -> String {
    pattern
        .replace('\\', "/")
        .trim_start_matches("./")
        .to_string()
}

fn search_root(base: &Path, pattern: &str) -> PathBuf {
    let mut root = base.to_path_buf();
    let mut has_wildcard = false;

    for component in Path::new(pattern).components() {
        let component = component.as_os_str().to_string_lossy();
        if component.contains('*') || component.contains('?') {
            has_wildcard = true;
            break;
        }
        root.push(component.as_ref());
    }

    if has_wildcard {
        root
    } else {
        root.parent().unwrap_or(base).to_path_buf()
    }
}

fn collect_matches(
    base: &Path,
    current: &Path,
    pattern: &str,
    matches: &mut BTreeSet<PathBuf>,
) -> CHLResult<()> {
    if current.is_file() {
        add_match(base, current, pattern, matches)?;
        return Ok(());
    }

    let entries = fs::read_dir(current).map_err(|error| {
        pipeline_error(
            &catalogue::FILE_OPERATION,
            (
                "read".into(),
                "match directory".into(),
                Some(current.display().to_string()),
                error.to_string(),
            ),
        )
    })?;
    for entry in entries {
        let entry = entry
            .map_err(|error| {
                pipeline_error(
                    &catalogue::FILE_OPERATION,
                    (
                        "read".into(),
                        "match entry".into(),
                        None,
                        error.to_string(),
                    ),
                )
            })?;
        let path = entry.path();
        let hidden = entry.file_name().to_string_lossy().starts_with('.');
        if path.is_dir() {
            if !hidden {
                collect_matches(base, &path, pattern, matches)?;
            }
        } else {
            add_match(base, &path, pattern, matches)?;
        }
    }

    Ok(())
}

fn add_match(
    base: &Path,
    path: &Path,
    pattern: &str,
    matches: &mut BTreeSet<PathBuf>,
) -> CHLResult<()> {
    let relative = path.strip_prefix(base).map_err(|error| {
        pipeline_error(
            &catalogue::RELATIVE_MATCH_PATH,
            (
                path.display().to_string(),
                base.display().to_string(),
                error.to_string(),
            ),
        )
    })?;
    let relative = relative.to_string_lossy().replace('\\', "/");
    if wildcard_match(pattern, relative.as_str()) {
        matches.insert(relative.into());
    }
    Ok(())
}

fn wildcard_match(pattern: &str, value: &str) -> bool {
    fn matches(pattern: &[u8], value: &[u8]) -> bool {
        match pattern.first() {
            None => value.is_empty(),
            Some(b'*') if pattern.get(1) == Some(&b'*') => {
                if let Some(rest) = pattern[2..].strip_prefix(b"/") {
                    (0..=value.len()).any(|index| {
                        (index == 0 || value[index - 1] == b'/') && matches(rest, &value[index..])
                    })
                } else {
                    matches(&pattern[2..], value)
                        || !value.is_empty() && matches(pattern, &value[1..])
                }
            }
            Some(b'*') => {
                matches(&pattern[1..], value)
                    || value.first().is_some_and(|character| *character != b'/')
                        && matches(pattern, &value[1..])
            }
            Some(b'?') => {
                value.first().is_some_and(|character| *character != b'/')
                    && matches(&pattern[1..], &value[1..])
            }
            Some(character) => {
                value.first() == Some(character) && matches(&pattern[1..], &value[1..])
            }
        }
    }

    matches(pattern.as_bytes(), value.as_bytes())
}
