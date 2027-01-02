use gpui::{Hsla, rgb, rgba};
use trimarun_protocol::{HarnessId, QuotaState, ThreadStatus};

/// Refined dark palette tokens with crisp surface elevation and semantic accents.
pub struct Palette;

impl Palette {
    pub fn bg() -> Hsla {
        rgb(0x0b0f17).into()
    }
    pub fn surface() -> Hsla {
        rgb(0x111722).into()
    }
    pub fn surface_elevated() -> Hsla {
        rgb(0x161f2e).into()
    }
    pub fn surface_hover() -> Hsla {
        rgb(0x1c273a).into()
    }
    pub fn border() -> Hsla {
        rgb(0x233044).into()
    }
    pub fn border_strong() -> Hsla {
        rgb(0x334766).into()
    }
    pub fn text() -> Hsla {
        rgb(0xe6edf3).into()
    }
    pub fn text_muted() -> Hsla {
        rgb(0x8b949e).into()
    }
    pub fn accent() -> Hsla {
        rgb(0x58a6ff).into()
    }
    pub fn accent_bg() -> Hsla {
        rgba(0x1f6feb2e).into()
    }
    pub fn success() -> Hsla {
        rgb(0x3fb950).into()
    }
    pub fn success_bg() -> Hsla {
        rgba(0x2ea04328).into()
    }
    pub fn warning() -> Hsla {
        rgb(0xd29922).into()
    }
    pub fn warning_bg() -> Hsla {
        rgba(0xd2992226).into()
    }
    pub fn danger() -> Hsla {
        rgb(0xf85149).into()
    }
    pub fn danger_bg() -> Hsla {
        rgba(0xf8514926).into()
    }
    pub fn symbolic() -> Hsla {
        rgb(0xd2a8ff).into()
    }
    pub fn symbolic_bg() -> Hsla {
        rgba(0x8957e526).into()
    }
    pub fn diff_add_bg() -> Hsla {
        rgba(0x2ea04324).into()
    }
    pub fn diff_del_bg() -> Hsla {
        rgba(0xf8514924).into()
    }
    pub fn diff_hunk_bg() -> Hsla {
        rgba(0x388bfd22).into()
    }

    pub fn harness_color(id: HarnessId) -> Hsla {
        match id {
            HarnessId::Claude => rgb(0xe89a64).into(),
            HarnessId::Codex => rgb(0x3fb950).into(),
            HarnessId::Agy => rgb(0x58a6ff).into(),
        }
    }

    pub fn status_color(status: ThreadStatus) -> Hsla {
        match status {
            ThreadStatus::Running => Self::success(),
            ThreadStatus::WaitingApproval => Self::warning(),
            ThreadStatus::Error => Self::danger(),
            ThreadStatus::Idle => Self::text_muted(),
        }
    }

    pub fn quota_color(state: QuotaState) -> Hsla {
        match state {
            QuotaState::Healthy => Self::success(),
            QuotaState::Throttled => Self::warning(),
            QuotaState::Exhausted => Self::danger(),
        }
    }
}
