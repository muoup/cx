use std::{collections::HashMap, io, path::Path};

use chl_tokens::TokenRange;

use crate::{error::note::CHLNote, format::utils::get_error_loc};

#[derive(Clone, Debug)]
pub struct CHLCallFrame {
    pub function: String,
    pub message: String,
    pub span: TokenRange,
}

impl CHLCallFrame {
    pub fn note(&self) -> CHLNote {
        CHLNote::new(&self.message, Some(&self.span))
    }
}

pub(crate) fn dump(frames: &[CHLCallFrame], f: &mut dyn io::Write) -> io::Result<()> {
    for frame in frames.iter().take(2) {
        frame.note().dump(f)?;
    }
    if frames.len() > 3 {
        writeln!(f, "note: instantiation stack")?;
        let mut sources = HashMap::new();
        for frame in &frames[2..frames.len() - 1] {
            let Some((path, start, _)) = frame.span.source_bounds() else {
                continue;
            };
            let source = sources
                .entry(path)
                .or_insert_with(|| std::fs::read_to_string(path).ok());
            let file = path.file_name().map(Path::new).unwrap_or(path);
            write!(f, "    {} at {}", frame.function, file.display())?;
            if let Some(source) = source {
                write!(f, ":{}", get_error_loc(source, start).0)?;
            }
            writeln!(f)?;
        }
    }
    if frames.len() > 2 {
        frames[frames.len() - 1].note().dump(f)?;
    }
    Ok(())
}
