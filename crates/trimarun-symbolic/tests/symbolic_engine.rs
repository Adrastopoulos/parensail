use anyhow::Result;
use trimarun_protocol::PolicyVerdict;
use trimarun_symbolic::SymbolicRuntime;

#[test]
fn steel_live_commands_hooks_tools_and_datalog_overlap() -> Result<()> {
    let rt = SymbolicRuntime::new()?;

    // Register live Scheme command, hook, and MCP tool in a single verified transaction
    let res = rt.eval(
        r#"
        (define-command "greet" "Greets a target" (lambda (arg) (string-append "hello " arg)))
        (define-hook "before-turn" "audit" (lambda (ctx) (string-append "audited:" ctx)))
        (define-tool "echo-tool" "Echoes tool input" "{\"type\":\"object\"}"
          (lambda (args) (string-append "tool-out:" args)))
        (assert-fact! "auto-approve" "claude" "Read" "*")
        (assert-fact! "auto-deny" "claude" "Bash" "rm -rf*")
        (trimarun-assert #t "smoke check")
        "loaded"
        "#
        .to_string(),
        false,
        None,
    )?;
    assert_eq!(res.generation, 1);
    assert_eq!(res.value, "loaded");

    assert_eq!(rt.run_command("greet", "trimarun")?, "hello trimarun");
    assert_eq!(rt.run_hook("before-turn", "t1")?, vec!["audited:t1"]);
    assert_eq!(
        rt.invoke_tool("echo-tool", "{\"x\":1}")?,
        "tool-out:{\"x\":1}"
    );

    // Datalog permission evaluation
    let allow = rt.evaluate_permission("claude", "Read", "src/lib.rs")?;
    assert_eq!(allow.verdict, PolicyVerdict::Allow);

    let deny = rt.evaluate_permission("claude", "Bash", "rm -rf /tmp/foo")?;
    assert_eq!(deny.verdict, PolicyVerdict::Deny);

    let prompt = rt.evaluate_permission("codex", "Bash", "cargo test")?;
    assert_eq!(prompt.verdict, PolicyVerdict::Prompt);

    // Cross-worktree file overlap derivation via built-in Datalog rule
    rt.replace_thread_files("thread-a", vec!["src/main.rs".into(), "Cargo.toml".into()])?;
    let overlaps =
        rt.replace_thread_files("thread-b", vec!["src/main.rs".into(), "README.md".into()])?;
    assert_eq!(overlaps.len(), 1);
    assert_eq!(overlaps[0].thread_a, "thread-a");
    assert_eq!(overlaps[0].thread_b, "thread-b");
    assert_eq!(overlaps[0].path, "src/main.rs");

    // Verify custom Scheme Datalog rule
    rt.eval(
        r#"
        (define-rule '(risky-thread ?t) '(thread-file ?t "Cargo.toml"))
        "#
        .to_string(),
        false,
        None,
    )?;
    let risky = rt.query_facts(Some("risky-thread".to_string()), vec![])?;
    assert_eq!(risky.len(), 1);
    assert_eq!(risky[0].args, vec!["thread-a"]);

    Ok(())
}

#[test]
fn transactional_stage_exercise_commit_and_automatic_fault_rollback() -> Result<()> {
    let rt = SymbolicRuntime::new()?;

    // Commit generation 1 with a healthy command + hook
    rt.eval(
        r#"
        (define-command "status-tag" "Returns tag" (lambda (_arg) "v1-healthy"))
        (define-hook "before-turn" "guard" (lambda (_ctx) "ok-v1"))
        "#
        .to_string(),
        false,
        None,
    )?;
    assert_eq!(rt.snapshot()?.generation, 1);

    // Stage a patch whose exercise assertion FAILS -> must roll back and leave gen 1 untouched
    let failed_stage = rt.eval(
        r#"(define-command "status-tag" "Broken" (lambda (_arg) "v2-broken"))"#.to_string(),
        true,
        Some(r#"(trimarun-assert #f "self check failed")"#.to_string()),
    );
    assert!(failed_stage.is_err());
    assert_eq!(rt.snapshot()?.generation, 1);
    assert!(!rt.snapshot()?.has_staged);
    assert_eq!(rt.run_command("status-tag", "")?, "v1-healthy");

    // Stage and commit generation 2 with a hook that faults at runtime during a turn
    let staged = rt.eval(
        r#"
        (define-command "status-tag" "V2" (lambda (_arg) "v2-faulty"))
        (define-hook "before-turn" "guard" (lambda (_ctx) (error "boom during turn")))
        "#
        .to_string(),
        true,
        None,
    )?;
    assert!(staged.staged);
    assert_eq!(rt.commit()?, 2);
    assert_eq!(rt.run_command("status-tag", "")?, "v2-faulty");

    // Running the before-turn hook faults -> automatically rolls back to verified generation 1!
    let hook_res = rt.run_hook("before-turn", "{}");
    assert!(hook_res.is_err());
    let snap = rt.snapshot()?;
    assert_eq!(snap.generation, 1);
    assert!(snap.last_fault.is_some());
    assert_eq!(rt.run_command("status-tag", "")?, "v1-healthy");
    assert_eq!(rt.run_hook("before-turn", "{}")?, vec!["ok-v1"]);

    Ok(())
}
