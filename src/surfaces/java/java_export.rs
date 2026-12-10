use crate::ebi_framework::{EbiCommand, EbiOutput};
use core::result::Result;
use jni::objects::JString;
use std::path::PathBuf;

pub trait ExportableToJava {
    /// Exports an Ebi Output as its Java equivalent.
    fn export_to_java<'caller>(
        self,
        output_format: String,
        env: &mut jni::Env<'caller>,
    ) -> Result<JString<'caller>, jni::errors::Error>;
}

impl ExportableToJava for EbiOutput {
    fn export_to_java<'caller>(
        self,
        output_format: String,
        env: &mut jni::Env<'caller>,
    ) -> Result<JString<'caller>, jni::errors::Error> {
        let mut p = PathBuf::new();
        p.set_file_name("file");
        p.set_extension(output_format);
        let exporter = EbiCommand::select_exporter(&self.get_type(), Some(&p), None).unwrap();
        match self.export_to_string(&exporter) {
            Ok(s) => JString::from_str(env, s),
            Err(err) => {
                env.throw(format!("Ebi error: {}", err.to_string().as_str()))?;
                Ok(JString::null())
            }
        }
    }
}
