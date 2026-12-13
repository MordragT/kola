//! Command-line entry point for the Kola language.
//!
//! The CLI selects a compiler stage for the given entry file.
//! [`kola_driver::Driver`] runs the required passes and prints the result.

use camino::Utf8PathBuf;
use kola_span::io::RealFileSystem;
use std::io;

use kola_driver::{Driver, Workspace};

#[derive(Debug, clap::Parser)]
#[command(author, version, about, long_about = None)]
pub struct Cli {
    #[command(subcommand)]
    command: Cmd,
}

#[derive(clap::Subcommand, Debug)]
pub enum Cmd {
    Lex {
        #[arg(required = true)]
        paths: Vec<Utf8PathBuf>,
    },
    Parse {
        #[arg(required = true)]
        paths: Vec<Utf8PathBuf>,
    },
    Bind {
        #[arg(required = true)]
        paths: Vec<Utf8PathBuf>,
    },
    Link {
        path: Utf8PathBuf,
    },
    TypeCheck {
        path: Utf8PathBuf,
    },
    Compile {
        path: Utf8PathBuf,
    },
    Run {
        path: Utf8PathBuf,
    },
    Test {
        path: Utf8PathBuf,
    },
    Doc {
        path: Utf8PathBuf,
    },
}

fn main() -> io::Result<()> {
    // env_logger::init();

    // let filter = log::LevelFilter::Trace;
    let filter = log::LevelFilter::Debug;
    // let filter = log::LevelFilter::Info;
    env_logger::builder().filter_level(filter).init();

    let cli: Cli = clap::Parser::parse();

    let mut driver = Driver::default();
    let mut workspace = Workspace::new(RealFileSystem);

    match cli.command {
        Cmd::Lex { paths } => driver.lex(&mut workspace, paths)?,
        Cmd::Parse { paths } => {
            driver.parse(&mut workspace, paths)?;
        }
        Cmd::Bind { paths } => {
            driver.bind(&mut workspace, paths)?;
        }
        Cmd::Link { path } => {
            driver.link(&mut workspace, path)?;
        }
        Cmd::TypeCheck { path } => {
            driver.type_check(&mut workspace, path)?;
        }
        Cmd::Compile { path } => {
            driver.compile(&mut workspace, path)?;
        }
        Cmd::Run { path } => {
            driver.run(workspace, path)?;
        }
        Cmd::Test { path } => {
            todo!()
        }
        Cmd::Doc { path } => {
            todo!()
        }
    }

    Ok(())
}
