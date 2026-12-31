use crate::ebi_framework::{ebi_input::EbiInputSource, EbiFileHandler};
use clap::ArgMatches;
use ebi_objects::{
    anyhow::{anyhow, Context, Result},
    traits::importable::ImporterParameterValues,
};
use std::{
    fs::File,
    io::{self, BufRead, BufReader, Cursor, Read, Seek},
    path::{Path, PathBuf},
};

/// Read a file, string or byte array multiple times.
#[derive(Debug)]
pub enum MultipleReader {
    /// A string.
    String(String, MultipleReaderSource),

    /// A file.
    File(File, MultipleReaderSource),

    /// A byte array.
    Bytes(Vec<u8>, MultipleReaderSource),
}

impl MultipleReader {
    /// Create a reader from STDIN.
    pub fn from_stdin() -> Result<Self> {
        let stdin = io::stdin();
        let mut reader = stdin.lock();
        if cfg!(windows) {
            //windows does not support reading bytes from STDIN, so read it as text
            let mut buf = String::new();
            reader.read_to_string(&mut buf).context("Could not read text from STDIN (on Windows, reading bytes from STDIN is not supported.")?;
            log::info!("read from stdin in text mode with length {}", buf.len());
            Ok(Self::String(buf, MultipleReaderSource::Stdin))
        } else {
            let mut buf = Vec::new();
            reader.read_to_end(&mut buf)?;
            log::info!("read from stdin in binary mode with length {}", buf.len());
            Ok(Self::Bytes(buf, MultipleReaderSource::Stdin))
        }
    }

    /// Create a reader from a file.
    pub fn from_file(file: File, path: &Path) -> Self {
        Self::File(file, MultipleReaderSource::File(path.to_path_buf()))
    }

    /// Create a reader from a path.
    pub fn try_new(path: &PathBuf) -> Result<Self> {
        if path.as_os_str() == "-" {
            MultipleReader::from_stdin()
        } else {
            let file = File::open(path)
                .with_context(|| format!("Could not read file `{}`.", path.display()))?;
            Ok(MultipleReader::from_file(file, path))
        }
    }

    /// Create a reader from CLI.
    pub fn try_new_from_cli(cli_matches: &ArgMatches, cli_id: &str) -> Result<MultipleReader> {
        if let Some(from_file) = cli_matches.try_get_one::<PathBuf>(cli_id)? {
            if from_file.as_os_str() == "-" {
                MultipleReader::from_stdin()
            } else {
                let file = File::open(from_file)
                    .with_context(|| format!("Could not read file `{}`.", from_file.display()))?;
                Ok(MultipleReader::from_file(file, from_file))
            }
        } else {
            Err(anyhow!(
                "No argument given, or it could not be parsed as a path."
            ))
        }
    }

    /// Returns a reader that can be used to parse things.
    pub fn get(&mut self) -> Result<Box<dyn BufRead + '_>> {
        match self {
            MultipleReader::String(s, _) => Ok(Box::new(Cursor::new(s))),
            MultipleReader::File(file, _) => {
                file.seek(io::SeekFrom::Start(0))?;
                Ok(Box::new(BufReader::new(file)))
            }
            MultipleReader::Bytes(b, _) => Ok(Box::new(Cursor::new(b))),
        }
    }

    /// Creates a source struct.
    pub fn source(
        &self,
        file_handler: &'static EbiFileHandler,
        importer_parameter_values: ImporterParameterValues,
    ) -> EbiInputSource {
        let reader_source = match self {
            MultipleReader::String(_, source)
            | MultipleReader::File(_, source)
            | MultipleReader::Bytes(_, source) => source.clone(),
        };

        match reader_source {
            MultipleReaderSource::File(path) => EbiInputSource::File {
                file_handler,
                path,
                importer_parameter_values,
            },
            MultipleReaderSource::Stdin => EbiInputSource::STDIN {
                file_handler,
                importer_parameter_values,
            },
            MultipleReaderSource::Other => EbiInputSource::Other,
        }
    }
}

#[derive(Debug, Clone)]
pub enum MultipleReaderSource {
    File(PathBuf),
    Stdin,
    Other,
}
