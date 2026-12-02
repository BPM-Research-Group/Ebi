#[cfg(any(feature = "surface_generation", feature = "test_generation"))]
use crate::ebi_framework::ebi_command::EbiCommand;
#[cfg(feature = "test_generation")]
use crate::ebi_framework::ebi_file_handler::EbiFileHandler;
#[cfg(any(feature = "surface_generation", feature = "test_generation"))]
use ebi_objects::anyhow::{anyhow, Result};
#[cfg(any(feature = "surface_generation", feature = "test_generation"))]
use std::path::PathBuf;

// #[cfg(feature = "test_generation")]
// fn file_handler_list() -> Result<(PathBuf, syn::ItemConst)> {
//     let file = "src/ebi_framework/ebi_file_handler.rs";
//     let contents = std::fs::read_to_string(file)?;
//     let syn_file = syn::parse_file(&contents)?;
//     for item in &syn_file.items {
//         if let syn::Item::Const(const_item) = item
//             && const_item.ident.to_string() == "EBI_FILE_HANDLERS"
//         {
//             if let syn::Type::Reference(reference) = &*const_item.ty {
//                 if let syn::Type::Slice(slice) = &*reference.elem {
//                     if let syn::Type::Path(path) = &*slice.elem {
//                         if let Some(j) = path.path.get_ident() {
//                             if j.to_string() == "EbiFileHandler" {
//                                 return Ok((PathBuf::from(file), const_item.clone()));
//                             }
//                         }
//                     }
//                 }
//             }
//         }
//     }
//     return Err(anyhow!("source file not found"));
// }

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

#[cfg(any(feature = "surface_generation", feature = "test_generation"))]
pub(crate) fn search_command_in_source_files(path: &Vec<&EbiCommand>) -> Result<String> {
    //start the search from the EBI_COMMANDS const
    let mut path = path.clone();
    path.remove(0);
    let (mut last_file, mut command_declaration) = root_command()?;

    //walk over the path of commands to find the file and const name that belongs to the lowest/actual command
    for child_command in path {
        (last_file, command_declaration) = search_child(&command_declaration, child_command)?;
    }

    let mut file_name = last_file.file_name().unwrap().to_str().unwrap().to_owned();
    file_name.pop();
    file_name.pop();
    file_name.pop();
    Ok(format!(
        "crate::ebi_commands::{}::{}",
        file_name, command_declaration.ident
    ))
}

#[cfg(any(feature = "surface_generation", feature = "test_generation"))]
fn root_command() -> Result<(PathBuf, syn::ItemConst)> {
    let file = "src/ebi_framework/ebi_command.rs";
    let contents = std::fs::read_to_string(file)?;
    let syn_file = syn::parse_file(&contents)?;
    for item in &syn_file.items {
        if let syn::Item::Const(const_item) = item {
            if let syn::Type::Path(x) = &*const_item.ty {
                if let Some(j) = x.path.get_ident() {
                    if j.to_string() == "EbiCommand"
                        && const_item.ident.to_string() == "EBI_COMMANDS"
                    {
                        return Ok((PathBuf::from(file), const_item.clone()));
                    }
                }
            }
        }
    }
    return Err(anyhow!("source file not found"));
}

#[cfg(any(feature = "surface_generation", feature = "test_generation"))]
fn search_child(
    parent_declaration: &syn::ItemConst,
    child_command: &EbiCommand,
) -> Result<(PathBuf, syn::ItemConst)> {
    let children_const_names = extract_children_names(parent_declaration)?;

    let child_short_name = child_command.short_name();

    let paths = std::fs::read_dir("src/ebi_commands")?;
    for entry in paths {
        let entry = entry?;
        let meta = entry.metadata()?;

        if meta.is_file() {
            let contents = std::fs::read_to_string(entry.path())?;
            let file = syn::parse_file(&contents)?;
            for item in &file.items {
                if let syn::Item::Const(const_item) = item {
                    if children_const_names.contains(&const_item.ident.to_string()) {
                        if let syn::Type::Path(x) = &*const_item.ty {
                            if let Some(j) = x.path.get_ident() {
                                if j.to_string() == "EbiCommand" {
                                    //find the short name
                                    if let syn::Expr::Struct(x) = &*const_item.expr {
                                        for field in &x.fields {
                                            if let syn::Member::Named(field_name) = &field.member {
                                                if field_name.to_string() == "name_short" {
                                                    if let syn::Expr::Lit(lit) = &field.expr {
                                                        if let syn::Lit::Str(str) = &lit.lit {
                                                            if str.value() == child_short_name {
                                                                // println!(
                                                                //     "\tfound EbiCommand {} with short name {}",
                                                                //     const_item.ident,
                                                                //     child_short_name
                                                                // );
                                                                return Ok((
                                                                    entry.path(),
                                                                    const_item.clone(),
                                                                ));
                                                            }
                                                        }
                                                    }
                                                }
                                            } else {
                                                return Err(anyhow!("unexpected field"));
                                            }
                                        }
                                    } else {
                                        return Err(anyhow!("unexpected expr"));
                                    }
                                }
                            }
                        }
                    }
                }
            }
        }
    }

    return Err(anyhow!("todo file not found {}", child_command));
}

#[cfg(any(feature = "surface_generation", feature = "test_generation"))]
fn extract_children_names(const_item: &syn::ItemConst) -> Result<Vec<String>> {
    if let syn::Expr::Struct(x) = &*const_item.expr {
        for field in &x.fields {
            if let syn::Member::Named(field_name) = &field.member {
                if field_name.to_string() == "children" {
                    if let syn::Expr::Reference(refe) = &field.expr {
                        if let syn::Expr::Array(arr) = &*refe.expr {
                            let mut result = vec![];
                            for child in &arr.elems {
                                if let syn::Expr::Reference(child_ref) = child {
                                    if let syn::Expr::Path(command_name) = &*child_ref.expr {
                                        result.push(
                                            command_name
                                                .path
                                                .segments
                                                .last()
                                                .unwrap()
                                                .ident
                                                .to_string(),
                                        );
                                    } else {
                                        return Err(anyhow!("unexpected child found"));
                                    }
                                } else {
                                    return Err(anyhow!("unexpected child found"));
                                }
                            }
                            return Ok(result);
                        } else {
                            return Err(anyhow!("unexpected child found"));
                        }
                    } else {
                        return Err(anyhow!("unexpected child found"));
                    }
                }
            }
        }
    }
    Err(anyhow!("cannot extract children"))
}

#[cfg(all(test, feature = "test_generation"))]
mod test {
    use crate::{
        ebi_file_handlers::EBI_FINITE_LANGUAGE,
        tests::find_source::search_file_handler_in_source_files,
    };

    #[test]
    fn find_file_handler() {
        println!(
            "{:?}",
            search_file_handler_in_source_files(&EBI_FINITE_LANGUAGE).unwrap()
        );
    }
}
