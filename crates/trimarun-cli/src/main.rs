mod cli;
mod commands;
mod daemon_boot;
mod tui;

use anyhow::Result;
use clap::Parser;
use tracing_subscriber::EnvFilter;
use trimarun_daemon::config::TrimarunConfig;

use crate::cli::{Cli, Commands};
use crate::daemon_boot::{connect_or_start, run_daemon_foreground};

#[tokio::main]
async fn main() -> Result<()> {
    tracing_subscriber::fmt()
        .with_env_filter(
            EnvFilter::try_from_default_env().unwrap_or_else(|_| EnvFilter::new("warn")),
        )
        .with_writer(std::io::stderr)
        .init();

    let cli = Cli::parse();
    let cfg = TrimarunConfig::load(cli.config.as_deref())?;

    if let Some(Commands::Daemon {
        mobile,
        mobile_port,
        mobile_bind,
    }) = cli.command
    {
        return run_daemon_foreground(cfg, mobile, mobile_port, mobile_bind).await;
    }

    let client = connect_or_start(&cfg, cli.tcp.as_deref()).await?;

    match cli.command {
        None if cli.tui => commands::tui::run(&client, None).await,
        None | Some(Commands::Desktop) => commands::desktop::run(&cfg, &client).await,
        Some(Commands::Tui { path }) => commands::tui::run(&client, path).await,
        Some(Commands::Status) => commands::status::run(&client).await,
        Some(Commands::Threads) => commands::status::run_threads(&client).await,
        Some(Commands::Pair { rotate, port, bind }) => {
            commands::pair::run(&client, rotate, port, bind).await
        }
        Some(Commands::New {
            path,
            harness,
            model,
            effort,
            mode,
            worktree,
            branch,
        }) => {
            commands::new::run(
                &client, path, harness, model, effort, mode, worktree, branch,
            )
            .await
        }
        Some(Commands::Ask {
            thread_id,
            prompt,
            steer,
            queue,
        }) => commands::ask::run(&client, thread_id, prompt, steer, queue).await,
        Some(Commands::Btw {
            thread_id,
            question,
            harness,
        }) => commands::btw::run(&client, thread_id, question, harness).await,
        Some(Commands::Switch {
            thread_id,
            harness,
            model,
        }) => commands::switch::run(&client, thread_id, harness, model).await,
        Some(Commands::Stop { thread_id }) => commands::stop::run(&client, thread_id).await,
        Some(Commands::Diff {
            thread_id,
            path,
            scope,
        }) => commands::diff::run(&client, thread_id, path, scope).await,
        Some(Commands::Commit {
            thread_id,
            message,
            attribution,
            allow_protected,
        }) => {
            commands::commit::run(&client, thread_id, message, attribution, allow_protected).await
        }
        Some(Commands::Worktree { action }) => commands::worktree::run(&client, action).await,
        Some(Commands::Pr {
            thread_id,
            create,
            title,
            body,
            draft,
        }) => commands::pr::run(&client, thread_id, create, title, body, draft).await,
        Some(Commands::Eval {
            code,
            stage,
            exercise,
            commit,
            rollback,
        }) => commands::eval::run(&client, code, stage, exercise, commit, rollback).await,
        Some(Commands::Run { name, arg }) => commands::eval::run_command(&client, name, arg).await,
        Some(Commands::Facts { action }) => commands::facts::run(&client, action).await,
        Some(Commands::Plugin { action }) => commands::plugin::run(&client, action).await,
        Some(Commands::Mcp { action }) => commands::mcp::run(&client, action).await,
        Some(Commands::Daemon { .. }) => unreachable!(),
    }
}
