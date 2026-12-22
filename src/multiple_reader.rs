use clap::ArgMatches;
use ebi_objects::anyhow::{anyhow, Context, Result};
use std::{
    fs::File,
    io::{self, BufRead, BufReader, Cursor, Read, Seek},
    path::PathBuf,
};

#[derive(Debug)]
pub enum MultipleReader {
    String(String),
    File(File),
    Bytes(Vec<u8>),
}

impl MultipleReader {
    pub fn from_stdin() -> Result<Self> {
        let stdin = io::stdin();
        let mut reader = stdin.lock();
        if cfg!(windows) {
            //windows does not support reading bytes from STDIN, so read it as text
            let mut buf = String::new();
            reader.read_to_string(&mut buf).context("Could not read text from STDIN (on Windows, reading bytes from STDIN is not supported.")?;
            log::info!("read from stdin in text mode with length {}", buf.len());
            Ok(Self::String(buf))
        } else {
            let mut buf = Vec::new();
            reader.read_to_end(&mut buf)?;
            log::info!("read from stdin in binary mode with length {}", buf.len());
            Ok(Self::Bytes(buf))
        }
    }

    pub fn from_file(file: File) -> Self {
        Self::File(file)
    }

    pub fn try_new(path: &PathBuf) -> Result<Self> {
        if path.as_os_str() == "-" {
            MultipleReader::from_stdin()
        } else {
            let file = File::open(path)
                .with_context(|| format!("Could not read file `{}`.", path.display()))?;
            Ok(MultipleReader::from_file(file))
        }
    }

    pub fn try_new_from_cli(cli_matches: &ArgMatches, cli_id: &str) -> Result<MultipleReader> {
        if let Some(from_file) = cli_matches.try_get_one::<PathBuf>(cli_id)? {
            if from_file.as_os_str() == "-" {
                MultipleReader::from_stdin()
            } else {
                let file = File::open(from_file)
                    .with_context(|| format!("Could not read file `{}`.", from_file.display()))?;
                Ok(MultipleReader::from_file(file))
            }
        } else {
            Err(anyhow!(
                "No argument given, or it could not be parsed as a path."
            ))
        }
    }

    pub fn get(&mut self) -> Result<Box<dyn BufRead + '_>> {
        match self {
            MultipleReader::String(s) => Ok(Box::new(Cursor::new(s))),
            MultipleReader::File(file) => {
                file.seek(io::SeekFrom::Start(0))?;
                Ok(Box::new(BufReader::new(file)))
            }
            MultipleReader::Bytes(b) => Ok(Box::new(Cursor::new(b))),
        }
    }
}
