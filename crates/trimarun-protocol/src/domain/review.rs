use serde::{Deserialize, Serialize};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum DiffCommentSide {
    Old,
    New,
    Context,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct DiffReviewComment {
    pub id: String,
    pub path: String,
    pub line_number: u32,
    pub side: DiffCommentSide,
    pub hunk_header: String,
    pub line_text: String,
    pub comment: String,
}

/// Format a batch of inline diff line comments into a structured agent prompt.
pub fn format_review_comments_prompt(comments: &[DiffReviewComment], note: Option<&str>) -> String {
    let mut out = String::new();
    out.push_str("Please address the following inline diff review comments:\n");
    if let Some(extra) = note.map(str::trim).filter(|s| !s.is_empty()) {
        out.push_str("\nOverall note: ");
        out.push_str(extra);
        out.push('\n');
    }
    for (idx, c) in comments.iter().enumerate() {
        let side = match c.side {
            DiffCommentSide::Old => "old",
            DiffCommentSide::New => "new",
            DiffCommentSide::Context => "ctx",
        };
        out.push_str(&format!(
            "\n{}. `{}:{}` ({})\n",
            idx + 1,
            c.path,
            c.line_number,
            side
        ));
        if !c.hunk_header.trim().is_empty() {
            out.push_str(&format!("   Hunk: `{}`\n", c.hunk_header.trim()));
        }
        if !c.line_text.trim().is_empty() {
            out.push_str(&format!("   Line: `{}`\n", c.line_text.trim()));
        }
        out.push_str(&format!("   Comment: {}\n", c.comment.trim()));
    }
    out
}
