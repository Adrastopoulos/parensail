use std::sync::{Arc, Mutex};

use anyhow::{Result, anyhow};
use steel::rvals::SteelVal;
use steel::steel_vm::engine::Engine;
use steel::steel_vm::register_fn::RegisterFn;
use trimarun_protocol::{DatalogRuleSpec, FactTuple};

use crate::datalog::DatalogEngine;
use crate::registry::SymbolicRegistry;

/// Shared mutable state bridged between Steel VM primitives and Rust runtime.
#[derive(Default)]
pub struct BridgeState {
    pub registry: SymbolicRegistry,
    pub datalog: DatalogEngine,
    pub stdout: Vec<String>,
}

const SCHEME_PRELUDE: &str = r#"
(define __trimarun_cmds (hash))
(define __trimarun_hooks (hash))
(define __trimarun_tools (hash))

(define (define-command name doc handler)
  (set! __trimarun_cmds (hash-insert __trimarun_cmds name handler))
  (%register-command name doc)
  name)

(define (define-hook event name handler)
  (define key (string-append event "::" name))
  (set! __trimarun_hooks (hash-insert __trimarun_hooks key handler))
  (%register-hook event name)
  name)

(define (define-tool name description schema-json handler)
  (set! __trimarun_tools (hash-insert __trimarun_tools name handler))
  (%register-tool name description schema-json)
  name)

(define (assert-fact! rel . args)
  (%assert-fact rel args))

(define (retract-fact! rel . args)
  (%retract-fact rel args))

(define (query-facts rel . pattern)
  (%query-facts rel pattern))

(define (define-rule head . body)
  (%define-rule head body))

(define (file-overlaps)
  (%file-overlaps))

(define (trimarun-assert cond msg)
  (if cond #t (error msg)))

(define (__trimarun_invoke_command name arg)
  (define handler (hash-get __trimarun_cmds name))
  (handler arg))

(define (__trimarun_invoke_hook key ctx)
  (define handler (hash-get __trimarun_hooks key))
  (handler ctx))

(define (__trimarun_invoke_tool name args-json)
  (define handler (hash-get __trimarun_tools name))
  (handler args-json))
"#;

pub fn build_steel_engine(state: Arc<Mutex<BridgeState>>) -> Result<Engine> {
    let mut vm = Engine::new();

    {
        let st = state.clone();
        vm.register_fn("%register-command", move |name: String, doc: String| {
            st.lock().unwrap().registry.register_command(name, doc);
            true
        });
    }
    {
        let st = state.clone();
        vm.register_fn("%register-hook", move |event: String, name: String| {
            st.lock().unwrap().registry.register_hook(event, name);
            true
        });
    }
    {
        let st = state.clone();
        vm.register_fn(
            "%register-tool",
            move |name: String, description: String, schema_json: String| {
                st.lock()
                    .unwrap()
                    .registry
                    .register_tool(name, description, schema_json);
                true
            },
        );
    }
    {
        let st = state.clone();
        vm.register_fn("%assert-fact", move |rel: SteelVal, args: SteelVal| {
            let rel_s = atom_to_string(&rel);
            let arg_list = list_to_strings(&args);
            st.lock().unwrap().datalog.assert_fact(rel_s, arg_list)
        });
    }
    {
        let st = state.clone();
        vm.register_fn("%retract-fact", move |rel: SteelVal, args: SteelVal| {
            let rel_s = atom_to_string(&rel);
            let arg_list = list_to_strings(&args);
            st.lock().unwrap().datalog.retract_fact(&rel_s, &arg_list)
        });
    }
    {
        let st = state.clone();
        vm.register_fn("%query-facts", move |rel: SteelVal, pattern: SteelVal| {
            let rel_s = atom_to_string(&rel);
            let pat_list = list_to_strings(&pattern);
            let rel_opt = if rel_s == "*" || rel_s == "_" || rel_s.is_empty() {
                None
            } else {
                Some(rel_s.as_str())
            };
            let matches = st.lock().unwrap().datalog.query(rel_opt, &pat_list);
            let rows: Vec<Vec<String>> = matches
                .into_iter()
                .map(|f| {
                    let mut row = Vec::with_capacity(f.args.len() + 1);
                    row.push(f.relation);
                    row.extend(f.args);
                    row
                })
                .collect();
            rows
        });
    }
    {
        let st = state.clone();
        vm.register_fn("%define-rule", move |head: SteelVal, body: SteelVal| {
            let head_parts = list_to_strings(&head);
            let Some((head_rel, head_args)) = head_parts.split_first() else {
                return false;
            };
            let mut pos_body = Vec::new();
            let mut neg_body = Vec::new();
            let mut ineqs = Vec::new();

            if let SteelVal::ListV(clauses) = body {
                for clause in clauses.iter() {
                    let parts = list_to_strings(clause);
                    let Some((first, rest)) = parts.split_first() else {
                        continue;
                    };
                    if first == "!=" && rest.len() == 2 {
                        ineqs.push((rest[0].clone(), rest[1].clone()));
                    } else if first == "not" {
                        if let SteelVal::ListV(sub) = clause
                            && let Some(inner) = sub.get(1)
                        {
                            let inner_parts = list_to_strings(inner);
                            if let Some((nrel, nargs)) = inner_parts.split_first() {
                                neg_body.push(FactTuple {
                                    relation: nrel.clone(),
                                    args: nargs.to_vec(),
                                });
                            }
                        }
                    } else {
                        pos_body.push(FactTuple {
                            relation: first.clone(),
                            args: rest.to_vec(),
                        });
                    }
                }
            }

            st.lock().unwrap().datalog.define_rule(DatalogRuleSpec {
                head: FactTuple {
                    relation: head_rel.clone(),
                    args: head_args.to_vec(),
                },
                body: pos_body,
                negated_body: neg_body,
                inequalities: ineqs,
            });
            true
        });
    }
    {
        let st = state.clone();
        vm.register_fn("%file-overlaps", move || {
            st.lock()
                .unwrap()
                .datalog
                .file_overlaps()
                .into_iter()
                .map(|o| vec![o.thread_a, o.thread_b, o.path])
                .collect::<Vec<Vec<String>>>()
        });
    }
    {
        let st = state;
        vm.register_fn("trimarun-log", move |msg: String| {
            st.lock().unwrap().stdout.push(msg);
            true
        });
    }

    vm.run(SCHEME_PRELUDE)
        .map_err(|e| anyhow!("failed to initialize Trimarun Scheme prelude: {e}"))?;
    Ok(vm)
}

pub fn atom_to_string(val: &SteelVal) -> String {
    match val {
        SteelVal::StringV(s) => s.to_string(),
        SteelVal::SymbolV(s) => s.to_string(),
        SteelVal::IntV(i) => i.to_string(),
        SteelVal::NumV(f) => f.to_string(),
        SteelVal::BoolV(b) => b.to_string(),
        other => format!("{other}"),
    }
}

pub fn list_to_strings(val: &SteelVal) -> Vec<String> {
    match val {
        SteelVal::ListV(list) => list.iter().map(atom_to_string).collect(),
        SteelVal::Void => Vec::new(),
        other => vec![atom_to_string(other)],
    }
}

pub fn format_steel_results(vals: &[SteelVal]) -> String {
    vals.last()
        .map(|v| match v {
            SteelVal::StringV(s) => s.to_string(),
            SteelVal::Void => "ok".to_string(),
            other => format!("{other}"),
        })
        .unwrap_or_else(|| "ok".to_string())
}
