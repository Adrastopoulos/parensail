use std::ops::Range;
use std::path::Path;
use std::sync::OnceLock;

use gpui::{HighlightStyle, Hsla, Rgba, StyledText};
use syntect::easy::HighlightLines;
use syntect::highlighting::{Style, Theme, ThemeSet};
use syntect::parsing::{SyntaxReference, SyntaxSet};

struct SyntaxEngine {
    ps: SyntaxSet,
    theme: Theme,
}

static ENGINE: OnceLock<SyntaxEngine> = OnceLock::new();

fn engine() -> &'static SyntaxEngine {
    ENGINE.get_or_init(|| {
        let ps = SyntaxSet::load_defaults_newlines();
        let ts = ThemeSet::load_defaults();
        let theme = ts
            .themes
            .get("base16-ocean.dark")
            .or_else(|| ts.themes.values().next())
            .cloned()
            .expect("syntect default theme");
        SyntaxEngine { ps, theme }
    })
}

fn syntax_for_path<'a>(ps: &'a SyntaxSet, path: &str) -> &'a SyntaxReference {
    if let Some(s) = ps.find_syntax_for_file(Path::new(path)).ok().flatten() {
        return s;
    }
    if let Some(ext) = Path::new(path).extension().and_then(|e| e.to_str())
        && let Some(s) = ps.find_syntax_by_extension(ext)
    {
        return s;
    }
    ps.find_syntax_plain_text()
}

fn syntect_to_hsla(c: syntect::highlighting::Color) -> Hsla {
    Rgba {
        r: f32::from(c.r) / 255.0,
        g: f32::from(c.g) / 255.0,
        b: f32::from(c.b) / 255.0,
        a: f32::from(c.a) / 255.0,
    }
    .into()
}

fn ranges_to_styled_text(text: String, ranges: Vec<(Style, &str)>) -> StyledText {
    let mut highlights: Vec<(Range<usize>, HighlightStyle)> = Vec::with_capacity(ranges.len());
    let mut offset = 0usize;
    for (style, slice) in ranges {
        let len = slice.len();
        if len > 0 && offset + len <= text.len() {
            let color = syntect_to_hsla(style.foreground);
            highlights.push((
                offset..offset + len,
                HighlightStyle {
                    color: Some(color),
                    ..Default::default()
                },
            ));
        }
        offset += len;
    }
    StyledText::new(text).with_highlights(highlights)
}

pub fn highlight_line(path: &str, line: &str) -> StyledText {
    let eng = engine();
    let syntax = syntax_for_path(&eng.ps, path);
    let mut hl = HighlightLines::new(syntax, &eng.theme);
    let clean = line.trim_end_matches('\r');
    let ranges = hl.highlight_line(clean, &eng.ps).unwrap_or_default();
    ranges_to_styled_text(clean.to_string(), ranges)
}

pub fn highlight_file_lines(path: &str, content: &str, max_lines: usize) -> Vec<(u32, StyledText)> {
    let eng = engine();
    let syntax = syntax_for_path(&eng.ps, path);
    let mut hl = HighlightLines::new(syntax, &eng.theme);
    let mut out = Vec::new();
    for (idx, raw) in content.lines().take(max_lines).enumerate() {
        let clean = raw.trim_end_matches('\r');
        let line_with_nl = format!("{clean}\n");
        let ranges = hl
            .highlight_line(&line_with_nl, &eng.ps)
            .unwrap_or_default();
        // Trim trailing newline from last range
        let mut highlights: Vec<(Range<usize>, HighlightStyle)> = Vec::with_capacity(ranges.len());
        let mut offset = 0usize;
        for (style, slice) in ranges {
            let trimmed = slice.trim_end_matches('\n');
            let len = trimmed.len();
            if len > 0 && offset + len <= clean.len() {
                highlights.push((
                    offset..offset + len,
                    HighlightStyle {
                        color: Some(syntect_to_hsla(style.foreground)),
                        ..Default::default()
                    },
                ));
            }
            offset += len;
        }
        let styled = StyledText::new(clean.to_string()).with_highlights(highlights);
        out.push(((idx + 1) as u32, styled));
    }
    out
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ParsedDiffKind {
    Hunk,
    Add,
    Del,
    Context,
}

#[derive(Debug, Clone)]
pub struct ParsedDiffLine {
    pub kind: ParsedDiffKind,
    pub old_line: Option<u32>,
    pub new_line: Option<u32>,
    pub hunk_header: String,
    pub raw_text: String,
}

#[derive(Debug, Clone)]
pub struct ParsedDiffFile {
    pub path: String,
    pub additions: usize,
    pub deletions: usize,
    pub lines: Vec<ParsedDiffLine>,
}

pub fn parse_unified_diff(patch: &str) -> Vec<ParsedDiffFile> {
    let mut files: Vec<ParsedDiffFile> = Vec::new();
    let mut old_line: u32 = 0;
    let mut new_line: u32 = 0;
    let mut hunk_header = String::new();

    for raw in patch.lines() {
        if let Some(rest) = raw.strip_prefix("diff --git ") {
            let path = rest
                .rsplit_once(" b/")
                .map(|(_, p)| p.to_string())
                .unwrap_or_else(|| rest.to_string());
            files.push(ParsedDiffFile {
                path,
                additions: 0,
                deletions: 0,
                lines: Vec::new(),
            });
            continue;
        }
        let Some(cur) = files.last_mut() else {
            continue;
        };
        if let Some(p) = raw.strip_prefix("+++ b/") {
            cur.path = p.to_string();
            continue;
        }
        if raw.starts_with("--- ")
            || raw.starts_with("+++ ")
            || raw.starts_with("index ")
            || raw.starts_with("new file")
            || raw.starts_with("deleted file")
            || raw.starts_with("similarity index")
            || raw.starts_with("rename ")
            || raw.starts_with("\\ No newline")
        {
            continue;
        }
        if raw.starts_with("@@") {
            hunk_header = raw.to_string();
            let (o, n) = parse_hunk_starts(raw);
            old_line = o;
            new_line = n;
            cur.lines.push(ParsedDiffLine {
                kind: ParsedDiffKind::Hunk,
                old_line: None,
                new_line: None,
                hunk_header: hunk_header.clone(),
                raw_text: raw.to_string(),
            });
        } else if let Some(body) = raw.strip_prefix('+') {
            cur.additions += 1;
            cur.lines.push(ParsedDiffLine {
                kind: ParsedDiffKind::Add,
                old_line: None,
                new_line: Some(new_line),
                hunk_header: hunk_header.clone(),
                raw_text: body.to_string(),
            });
            new_line += 1;
        } else if let Some(body) = raw.strip_prefix('-') {
            cur.deletions += 1;
            cur.lines.push(ParsedDiffLine {
                kind: ParsedDiffKind::Del,
                old_line: Some(old_line),
                new_line: None,
                hunk_header: hunk_header.clone(),
                raw_text: body.to_string(),
            });
            old_line += 1;
        } else {
            let body = raw.strip_prefix(' ').unwrap_or(raw);
            cur.lines.push(ParsedDiffLine {
                kind: ParsedDiffKind::Context,
                old_line: Some(old_line),
                new_line: Some(new_line),
                hunk_header: hunk_header.clone(),
                raw_text: body.to_string(),
            });
            old_line += 1;
            new_line += 1;
        }
    }
    files
}

fn parse_hunk_starts(header: &str) -> (u32, u32) {
    // @@ -old_start,old_count +new_start,new_count @@
    let mut old_start = 1u32;
    let mut new_start = 1u32;
    for part in header.split_whitespace() {
        if let Some(rest) = part.strip_prefix('-')
            && let Some(num) = rest.split(',').next()
            && let Ok(v) = num.parse::<u32>()
        {
            old_start = v;
        } else if let Some(rest) = part.strip_prefix('+')
            && let Some(num) = rest.split(',').next()
            && let Ok(v) = num.parse::<u32>()
        {
            new_start = v;
        }
    }
    (old_start, new_start)
}
