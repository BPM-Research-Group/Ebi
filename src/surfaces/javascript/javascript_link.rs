#[cfg(any(feature = "surface_generation", feature = "test_generation"))]
pub fn javascript_function_name(path: &Vec<&crate::ebi_framework::EbiCommand>) -> String {
    let raw_name = crate::ebi_framework::EbiCommand::path_to_string(path);
    raw_name
        .strip_prefix("Ebi ")
        .unwrap_or(&raw_name)
        .to_lowercase()
        .chars()
        .map(|c| if c == ' ' || c == '-' { '_' } else { c })
        .collect()
}
