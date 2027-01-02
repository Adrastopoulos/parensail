use std::collections::{BTreeSet, HashMap};

use trimarun_protocol::{
    DatalogRuleSpec, FactTuple, FileOverlapAlert, PolicyDecision, PolicyVerdict,
};

const MAX_FIXPOINT_ITERS: usize = 64;

/// Pure-Rust stratified Datalog-style fact and Horn rule engine.
#[derive(Debug, Clone, Default)]
pub struct DatalogEngine {
    base_facts: BTreeSet<(String, Vec<String>)>,
    rules: Vec<DatalogRuleSpec>,
}

impl DatalogEngine {
    pub fn with_builtin_rules() -> Self {
        let mut engine = Self::default();
        // Cross-worktree file overlap detection:
        // (file-overlap ?thread-a ?thread-b ?path) :-
        //   (thread-file ?thread-a ?path) (thread-file ?thread-b ?path) (!= ?thread-a ?thread-b)
        engine.define_rule(DatalogRuleSpec {
            head: FactTuple {
                relation: "file-overlap".to_string(),
                args: vec![
                    "?thread-a".to_string(),
                    "?thread-b".to_string(),
                    "?path".to_string(),
                ],
            },
            body: vec![
                FactTuple {
                    relation: "thread-file".to_string(),
                    args: vec!["?thread-a".to_string(), "?path".to_string()],
                },
                FactTuple {
                    relation: "thread-file".to_string(),
                    args: vec!["?thread-b".to_string(), "?path".to_string()],
                },
            ],
            negated_body: Vec::new(),
            inequalities: vec![("?thread-a".to_string(), "?thread-b".to_string())],
        });

        // Quota-derived harness health rules
        engine.define_rule(DatalogRuleSpec {
            head: FactTuple {
                relation: "harness-degraded".to_string(),
                args: vec!["?harness".to_string()],
            },
            body: vec![FactTuple {
                relation: "quota-state".to_string(),
                args: vec!["?harness".to_string(), "exhausted".to_string()],
            }],
            negated_body: Vec::new(),
            inequalities: Vec::new(),
        });
        engine.define_rule(DatalogRuleSpec {
            head: FactTuple {
                relation: "harness-throttled".to_string(),
                args: vec!["?harness".to_string()],
            },
            body: vec![FactTuple {
                relation: "quota-state".to_string(),
                args: vec!["?harness".to_string(), "throttled".to_string()],
            }],
            negated_body: Vec::new(),
            inequalities: Vec::new(),
        });
        engine
    }

    pub fn assert_fact(&mut self, relation: impl Into<String>, args: Vec<String>) -> bool {
        self.base_facts.insert((relation.into(), args))
    }

    pub fn retract_fact(&mut self, relation: &str, args: &[String]) -> bool {
        self.base_facts
            .remove(&(relation.to_string(), args.to_vec()))
    }

    pub fn replace_relation_prefix(
        &mut self,
        relation: &str,
        first_arg: &str,
        new_rows: Vec<Vec<String>>,
    ) {
        self.base_facts.retain(|(rel, args)| {
            !(rel == relation && args.first().map(String::as_str) == Some(first_arg))
        });
        for row in new_rows {
            self.base_facts.insert((relation.to_string(), row));
        }
    }

    pub fn define_rule(&mut self, rule: DatalogRuleSpec) {
        if !self.rules.contains(&rule) {
            self.rules.push(rule);
        }
    }

    pub fn base_facts(&self) -> Vec<FactTuple> {
        self.base_facts
            .iter()
            .map(|(relation, args)| FactTuple {
                relation: relation.clone(),
                args: args.clone(),
            })
            .collect()
    }

    pub fn rules(&self) -> Vec<DatalogRuleSpec> {
        self.rules.clone()
    }

    pub fn derive_all(&self) -> Vec<FactTuple> {
        let mut all = self.base_facts.clone();
        for _ in 0..MAX_FIXPOINT_ITERS {
            let mut added = false;
            let snapshot: Vec<(String, Vec<String>)> = all.iter().cloned().collect();
            for rule in &self.rules {
                let mut env_list: Vec<HashMap<String, String>> = vec![HashMap::new()];
                for clause in &rule.body {
                    let mut next_envs = Vec::new();
                    for env in &env_list {
                        for (rel, args) in &snapshot {
                            if rel != &clause.relation || args.len() != clause.args.len() {
                                continue;
                            }
                            if let Some(bound) = unify_clause(&clause.args, args, env) {
                                next_envs.push(bound);
                            }
                        }
                    }
                    env_list = next_envs;
                    if env_list.is_empty() {
                        break;
                    }
                }
                for env in env_list {
                    if !check_inequalities(&rule.inequalities, &env) {
                        continue;
                    }
                    if violates_negation(&rule.negated_body, &all, &env) {
                        continue;
                    }
                    if let Some(head_args) = substitute(&rule.head.args, &env)
                        && all.insert((rule.head.relation.clone(), head_args))
                    {
                        added = true;
                    }
                }
            }
            if !added {
                break;
            }
        }
        all.into_iter()
            .map(|(relation, args)| FactTuple { relation, args })
            .collect()
    }

    pub fn query(&self, relation: Option<&str>, pattern: &[String]) -> Vec<FactTuple> {
        self.derive_all()
            .into_iter()
            .filter(|f| {
                if let Some(rel) = relation
                    && f.relation != rel
                {
                    return false;
                }
                if pattern.is_empty() {
                    return true;
                }
                if f.args.len() != pattern.len() {
                    return false;
                }
                pattern
                    .iter()
                    .zip(f.args.iter())
                    .all(|(pat, val)| is_wildcard(pat) || pat == val)
            })
            .collect()
    }

    pub fn file_overlaps(&self) -> Vec<FileOverlapAlert> {
        let mut seen = BTreeSet::new();
        let mut alerts = Vec::new();
        for fact in self.query(Some("file-overlap"), &[]) {
            if fact.args.len() == 3 {
                let (a, b, path) = (&fact.args[0], &fact.args[1], &fact.args[2]);
                let pair = if a <= b {
                    (a.clone(), b.clone(), path.clone())
                } else {
                    (b.clone(), a.clone(), path.clone())
                };
                if seen.insert(pair.clone()) {
                    alerts.push(FileOverlapAlert {
                        thread_a: pair.0,
                        thread_b: pair.1,
                        path: pair.2,
                    });
                }
            }
        }
        alerts
    }

    /// Evaluates `(auto-deny ?harness ?tool ?arg)` and `(auto-approve ?harness ?tool ?arg)`.
    /// Deny rules always take precedence over allow rules.
    pub fn evaluate_permission(&self, harness: &str, tool: &str, arg: &str) -> PolicyDecision {
        let derived = self.derive_all();
        for fact in &derived {
            if fact.relation == "auto-deny" && matches_policy_tuple(&fact.args, harness, tool, arg)
            {
                return PolicyDecision {
                    verdict: PolicyVerdict::Deny,
                    reason: format!(
                        "Denied by symbolic fact (auto-deny {})",
                        fact.args.join(" ")
                    ),
                    matched_rule: Some(format!("(auto-deny {})", fact.args.join(" "))),
                };
            }
        }
        for fact in &derived {
            if fact.relation == "auto-approve"
                && matches_policy_tuple(&fact.args, harness, tool, arg)
            {
                return PolicyDecision {
                    verdict: PolicyVerdict::Allow,
                    reason: format!(
                        "Approved by symbolic fact (auto-approve {})",
                        fact.args.join(" ")
                    ),
                    matched_rule: Some(format!("(auto-approve {})", fact.args.join(" "))),
                };
            }
        }
        PolicyDecision {
            verdict: PolicyVerdict::Prompt,
            reason: "No symbolic permission rule matched; prompting user".to_string(),
            matched_rule: None,
        }
    }
}

fn is_var(term: &str) -> bool {
    term.starts_with('?') && term.len() > 1
}

fn is_wildcard(term: &str) -> bool {
    term == "_" || term == "*" || is_var(term)
}

fn unify_clause(
    pattern: &[String],
    concrete: &[String],
    env: &HashMap<String, String>,
) -> Option<HashMap<String, String>> {
    let mut next = env.clone();
    for (pat, val) in pattern.iter().zip(concrete.iter()) {
        if is_var(pat) {
            if let Some(existing) = next.get(pat) {
                if existing != val {
                    return None;
                }
            } else {
                next.insert(pat.clone(), val.clone());
            }
        } else if pat != "_" && pat != "*" && pat != val {
            return None;
        }
    }
    Some(next)
}

fn resolve_term<'a>(term: &'a str, env: &'a HashMap<String, String>) -> Option<&'a str> {
    if is_var(term) {
        env.get(term).map(String::as_str)
    } else {
        Some(term)
    }
}

fn check_inequalities(ineqs: &[(String, String)], env: &HashMap<String, String>) -> bool {
    ineqs.iter().all(
        |(lhs, rhs)| match (resolve_term(lhs, env), resolve_term(rhs, env)) {
            (Some(a), Some(b)) => a != b,
            _ => false,
        },
    )
}

fn violates_negation(
    negated: &[FactTuple],
    all: &BTreeSet<(String, Vec<String>)>,
    env: &HashMap<String, String>,
) -> bool {
    negated.iter().any(|clause| {
        if let Some(args) = substitute(&clause.args, env) {
            all.contains(&(clause.relation.clone(), args))
        } else {
            false
        }
    })
}

fn substitute(terms: &[String], env: &HashMap<String, String>) -> Option<Vec<String>> {
    let mut out = Vec::with_capacity(terms.len());
    for t in terms {
        out.push(resolve_term(t, env)?.to_string());
    }
    Some(out)
}

fn matches_policy_tuple(args: &[String], harness: &str, tool: &str, arg: &str) -> bool {
    if args.len() != 3 {
        return false;
    }
    policy_atom_matches(&args[0], harness)
        && policy_atom_matches(&args[1], tool)
        && policy_arg_matches(&args[2], arg)
}

fn policy_atom_matches(pattern: &str, value: &str) -> bool {
    pattern == "*" || pattern == "_" || pattern.eq_ignore_ascii_case(value)
}

fn policy_arg_matches(pattern: &str, value: &str) -> bool {
    if pattern == "*" || pattern == "_" {
        return true;
    }
    if let Some(prefix) = pattern.strip_suffix('*') {
        return value.starts_with(prefix);
    }
    value == pattern || value.contains(pattern)
}
