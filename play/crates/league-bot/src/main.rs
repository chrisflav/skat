//! `league-bot --bot v4|net --name NAME [--weights FILE] [--author TEXT] [--debug-logits]`
//!
//! Speaks the leaderboard protocol on stdin/stdout (one JSON object per line); logs go to
//! stderr.

use league_bot::{net::Net, Bot, Brain, Reply};
use std::io::{BufRead, Write};

fn main() {
    let args: Vec<String> = std::env::args().skip(1).collect();
    let arg = |flag: &str| {
        args.iter()
            .position(|a| a == flag)
            .and_then(|i| args.get(i + 1))
            .cloned()
    };
    let brain = match arg("--bot").as_deref() {
        Some("v4") => Brain::RulesV4,
        Some("net") => {
            let path = arg("--weights").unwrap_or_else(|| die("--bot net needs --weights FILE"));
            Brain::Net(Box::new(Net::load(&path).unwrap_or_else(|e| die(&e))))
        }
        _ => die("usage: league-bot --bot v4|net --name NAME [--weights FILE] [--author TEXT]"),
    };
    let bot = Bot {
        name: arg("--name").unwrap_or_else(|| die("--name is required")),
        author: arg("--author"),
        brain,
        debug_logits: args.iter().any(|a| a == "--debug-logits"),
    };
    let stdin = std::io::stdin();
    let mut out = std::io::stdout().lock();
    for line in stdin.lock().lines() {
        let Ok(line) = line else { break };
        match bot.handle(&line) {
            Reply::Answer(answer) => {
                let _ = writeln!(out, "{answer}");
                let _ = out.flush();
            }
            Reply::Silent => {}
            Reply::Bye => break,
        }
    }
}

fn die(msg: &str) -> ! {
    eprintln!("league-bot: {msg}");
    std::process::exit(2)
}
