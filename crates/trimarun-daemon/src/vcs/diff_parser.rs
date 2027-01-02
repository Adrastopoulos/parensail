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

pub fn extract_changed_paths(patch: &str) -> Vec<String> {
    parse_unified_diff(patch)
        .into_iter()
        .map(|f| f.path)
        .collect()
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
