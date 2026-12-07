//! Command-line entry point for the Kola language.
//!
//! The CLI selects a compiler stage for the given entry file.
//! [`kola_driver::Driver`] runs the required passes and prints the result.

use camino::Utf8PathBuf;
use kola_span::io::RealFileSystem;
use std::io;

use kola_driver::Driver;

#[derive(Debug, clap::Parser)]
#[command(author, version, about, long_about = None)]
pub struct Cli {
    #[command(subcommand)]
    command: Cmd,
}

#[derive(clap::Subcommand, Debug)]
pub enum Cmd {
    Parse { path: Utf8PathBuf },
    Bind { path: Utf8PathBuf },
    Link { path: Utf8PathBuf },
    TypeCheck { path: Utf8PathBuf },
    Compile { path: Utf8PathBuf },
    Run { path: Utf8PathBuf },
    Test { path: Utf8PathBuf },
    Doc { path: Utf8PathBuf },
}

fn main() -> io::Result<()> {
    // env_logger::init();

    // let filter = log::LevelFilter::Trace;
    let filter = log::LevelFilter::Debug;
    // let filter = log::LevelFilter::Info;
    env_logger::builder().filter_level(filter).init();

    let cli: Cli = clap::Parser::parse();

    let mut driver = Driver::new(RealFileSystem);

    match cli.command {
        Cmd::Parse { path } => {
            driver.parse(path)?;
        }
        Cmd::Bind { path } => {
            driver.bind(path)?;
        }
        Cmd::Link { path } => {
            driver.link(path)?;
        }
        Cmd::TypeCheck { path } => {
            driver.type_check(path)?;
        }
        Cmd::Compile { path } => {
            driver.compile(path)?;
        }
        Cmd::Run { path } => {
            driver.run(path)?;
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
