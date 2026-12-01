#[cfg(feature = "test_generation")]
use crate::ebi_framework::ebi_file_handler::EbiFileHandler;
#[cfg(feature = "test_generation")]
use ebi_objects::anyhow::{anyhow, Result};
#[cfg(feature = "test_generation")]
use std::path::PathBuf;

#[cfg(feature = "test_generation")]
fn file_handler_list() -> Result<(PathBuf, syn::ItemConst)> {
    let file = "src/ebi_framework/ebi_file_handler.rs";
    let contents = std::fs::read_to_string(file)?;
    let syn_file = syn::parse_file(&contents)?;
    for item in &syn_file.items {
        if let syn::Item::Const(const_item) = item
            && const_item.ident.to_string() == "EBI_FILE_HANDLERS"
        {
            if let syn::Type::Reference(reference) = &*const_item.ty {
                if let syn::Type::Slice(slice) = &*reference.elem {
                    if let syn::Type::Path(path) = &*slice.elem {
                        if let Some(j) = path.path.get_ident() {
                            if j.to_string() == "EbiFileHandler" {
                                return Ok((PathBuf::from(file), const_item.clone()));
                            }
                        }
                    }
                }
            }
        }
    }
    return Err(anyhow!("source file not found"));
}

/// Takes a file handler and returns the full Rust-path to it.
#[cfg(feature = "test_generation")]
pub(crate) fn search_file_handler_in_source_files(file_handler: &EbiFileHandler) -> Result<String> {
    let file_handler_directory = std::fs::read_dir("src/ebi_file_handlers")?;
    for file_handle in file_handler_directory {
        let file = file_handle?;

        if file.metadata()?.is_file() {
            let contents = std::fs::read_to_string(file.path())?;
            let file_contents = syn::parse_file(&contents)?;
            for item in &file_contents.items {
                if let syn::Item::Const(const_item) = item {
                    if let syn::Type::Path(x) = &*const_item.ty {
                        if let Some(j) = x.path.get_ident() {
                            if j.to_string() == "EbiFileHandler" {
                                //find the name
                                if let syn::Expr::Struct(x) = &*const_item.expr {
                                    for field in &x.fields {
                                        if let syn::Member::Named(field_name) = &field.member {
                                            if field_name.to_string() == "name" {
                                                if let syn::Expr::Lit(lit) = &field.expr {
                                                    if let syn::Lit::Str(str) = &lit.lit {
                                                        if str.value() == file_handler.name {
                                                            let mut file_name = file
                                                                .path()
                                                                .file_name()
                                                                .unwrap()
                                                                .to_str()
                                                                .unwrap()
                                                                .to_owned();
                                                            file_name.pop();
                                                            file_name.pop();
                                                            file_name.pop();
                                                            return Ok(format!(
                                                                "crate::ebi_file_handlers::{}",
                                                                const_item.ident
                                                            ));
                                                        }
                                                    }
                                                }
                                            }
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
            }
        }
    }
    Err(anyhow!("File handler file not found."))
}

#[cfg(all(test, feature = "test_generation"))]
mod test {
    use crate::{
        ebi_file_handlers::EBI_FINITE_LANGUAGE,
        tests::find_source::{file_handler_list, search_file_handler_in_source_files},
    };

    #[test]
    fn find_file_handlers() {
        println!("{:?}", file_handler_list().unwrap().0);
    }

    #[test]
    fn find_file_handler() {
        println!(
            "{:?}",
            search_file_handler_in_source_files(&EBI_FINITE_LANGUAGE).unwrap()
        );
    }
}
