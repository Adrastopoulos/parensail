use std::collections::BTreeMap;
use std::sync::{Arc, Mutex};

use reqwest::header::HeaderMap;
use tokio::sync::broadcast;
use trimarun_protocol::{DaemonEvent, QuotaHealth, QuotaState};
use trimarun_symbolic::SymbolicRuntime;

use crate::storage::now_ms;

/// Tracks upstream rate-limit headers (`x-ratelimit-*`, `retry-after`) and HTTP `429` responses,
/// distinguishing transient throttling from subscription/billing exhaustion.
#[derive(Clone)]
pub struct QuotaTracker {
    states: Arc<Mutex<BTreeMap<String, QuotaHealth>>>,
    events: broadcast::Sender<DaemonEvent>,
    symbolic: Option<SymbolicRuntime>,
}

impl QuotaTracker {
    pub fn new(events: broadcast::Sender<DaemonEvent>, symbolic: Option<SymbolicRuntime>) -> Self {
        Self {
            states: Arc::new(Mutex::new(BTreeMap::new())),
            events,
            symbolic,
        }
    }

    pub fn snapshot(&self) -> Vec<QuotaHealth> {
        self.states.lock().unwrap().values().cloned().collect()
    }

    pub fn record_response(
        &self,
        provider: &str,
        status: u16,
        headers: &HeaderMap,
        error_hint: Option<&str>,
    ) -> QuotaHealth {
        let remaining_requests = parse_u64_header(
            headers,
            &[
                "x-ratelimit-remaining-requests",
                "anthropic-ratelimit-requests-remaining",
                "x-ratelimit-remaining",
            ],
        );
        let remaining_tokens = parse_u64_header(
            headers,
            &[
                "x-ratelimit-remaining-tokens",
                "anthropic-ratelimit-tokens-remaining",
            ],
        );
        let retry_after_secs = parse_u64_header(headers, &["retry-after"]);
        let reset_at = first_str_header(
            headers,
            &[
                "x-ratelimit-reset-requests",
                "x-ratelimit-reset-tokens",
                "anthropic-ratelimit-requests-reset",
                "x-ratelimit-reset",
            ],
        );

        let state = classify_quota_state(
            status,
            remaining_requests,
            remaining_tokens,
            retry_after_secs,
            error_hint,
        );

        let detail = match state {
            QuotaState::Healthy => None,
            QuotaState::Throttled => Some(match retry_after_secs {
                Some(s) => format!("Transient rate limit (retry after {s}s)"),
                None => "Transient upstream throttling".to_string(),
            }),
            QuotaState::Exhausted => Some(
                error_hint
                    .filter(|s| !s.trim().is_empty())
                    .unwrap_or("Subscription or credit quota exhausted")
                    .to_string(),
            ),
        };

        let health = QuotaHealth {
            provider: provider.to_string(),
            state,
            remaining_requests,
            remaining_tokens,
            retry_after_secs,
            reset_at,
            last_status: Some(status),
            detail,
            updated_at: now_ms(),
        };

        self.states
            .lock()
            .unwrap()
            .insert(provider.to_string(), health.clone());

        if let Some(ref sym) = self.symbolic {
            for s in ["healthy", "throttled", "exhausted"] {
                let _ = sym.retract_fact("quota-state", vec![provider.to_string(), s.to_string()]);
            }
            let _ = sym.assert_fact(
                "quota-state",
                vec![provider.to_string(), state.as_str().to_string()],
            );
        }

        let _ = self.events.send(DaemonEvent::QuotaUpdated {
            quota: health.clone(),
        });
        health
    }
}

pub fn classify_quota_state(
    status: u16,
    remaining_requests: Option<u64>,
    remaining_tokens: Option<u64>,
    retry_after_secs: Option<u64>,
    error_hint: Option<&str>,
) -> QuotaState {
    let hint_lower = error_hint.unwrap_or("").to_ascii_lowercase();
    let exhaustion_signal = hint_lower.contains("insufficient_quota")
        || hint_lower.contains("billing")
        || hint_lower.contains("credit")
        || hint_lower.contains("quota exceeded")
        || hint_lower.contains("plan limit");

    if status == 402 || (status == 429 && exhaustion_signal) {
        return QuotaState::Exhausted;
    }
    if status == 429 {
        // Very long Retry-After (> 1 hour) or zero remaining with no short retry indicates exhaustion.
        if retry_after_secs.is_some_and(|s| s >= 3600) {
            return QuotaState::Exhausted;
        }
        return QuotaState::Throttled;
    }
    if remaining_requests == Some(0) || remaining_tokens == Some(0) {
        return QuotaState::Throttled;
    }
    QuotaState::Healthy
}

fn parse_u64_header(headers: &HeaderMap, names: &[&str]) -> Option<u64> {
    for name in names {
        if let Some(val) = headers.get(*name).and_then(|v| v.to_str().ok())
            && let Ok(parsed) = val.trim().parse::<u64>()
        {
            return Some(parsed);
        }
    }
    None
}

fn first_str_header(headers: &HeaderMap, names: &[&str]) -> Option<String> {
    for name in names {
        if let Some(val) = headers.get(*name).and_then(|v| v.to_str().ok()) {
            let trimmed = val.trim();
            if !trimmed.is_empty() {
                return Some(trimmed.to_string());
            }
        }
    }
    None
}
