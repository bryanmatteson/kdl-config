//! KDL formatting helpers for updating top-level blocks.

use crate::{KdlDocument, KdlNodeExt};

/// Formatter utilities for KDL documents.
pub struct KdlFormatter;

impl KdlFormatter {
    /// Replace a top-level block by name.
    ///
    /// If `body` is `None` or empty, the block is removed.
    /// Otherwise, a new block is formatted with the provided body and inserted.
    pub fn replace_block(content: &str, block_name: &str, body: Option<&str>) -> String {
        let new_block = body
            .map(str::trim)
            .filter(|b| !b.is_empty())
            .map(|b| Self::format_block(block_name, b))
            .unwrap_or_default();

        if let Some((start, end)) = Self::find_block(content, block_name) {
            let mut result = String::with_capacity(content.len() + new_block.len());
            result.push_str(&content[..start]);
            if !new_block.is_empty() {
                result.push_str(&new_block);
            }
            result.push_str(&content[end..]);
            result
        } else if !new_block.is_empty() {
            let mut result = content.to_string();
            if !result.ends_with('\n') {
                result.push('\n');
            }
            result.push('\n');
            result.push_str(&new_block);
            result
        } else {
            content.to_string()
        }
    }

    /// Format a block with the provided body, indenting lines by four spaces.
    pub fn format_block(block_name: &str, body: &str) -> String {
        let mut lines = Vec::new();
        let rendered_name = crate::new_kdl_node(block_name).name().to_string();
        lines.push(format!("{rendered_name} {{"));

        for line in body.lines() {
            if line.trim().is_empty() {
                lines.push(String::new());
            } else {
                lines.push(format!("    {line}"));
            }
        }

        lines.push("}".to_string());
        lines.join("\n")
    }

    /// Find a top-level block in KDL content.
    ///
    /// Returns (start, end) byte offsets of the entire block including the node name.
    pub fn find_block(content: &str, block_name: &str) -> Option<(usize, usize)> {
        let document = content.parse::<KdlDocument>().ok()?;
        let node = document
            .nodes()
            .iter()
            .find(|node| node.base_name() == block_name && node.children().is_some())?;
        let span = node.span();
        let node_start = span.offset();
        let mut block_start = content[..node_start]
            .rfind('\n')
            .map_or(0, |newline| newline + 1);
        if !content[block_start..node_start]
            .chars()
            .all(char::is_whitespace)
        {
            block_start = node_start;
        }
        let mut block_end = node_start + span.len();
        if content[block_end..].starts_with('\n') {
            block_end += 1;
        }
        Some((block_start, block_end))
    }
}

#[cfg(test)]
mod tests {
    use super::KdlFormatter;

    #[test]
    fn replace_existing_block() {
        let input = "config {\n    name \"demo\"\n}\n";
        let output = KdlFormatter::replace_block(input, "config", Some("name \"new\""));
        assert!(output.contains("config {\n    name \"new\"\n}"));
    }

    #[test]
    fn append_block_when_missing() {
        let input = "root {}\n";
        let output = KdlFormatter::replace_block(input, "config", Some("name \"demo\""));
        assert!(output.contains("config {\n    name \"demo\"\n}"));
    }

    #[test]
    fn brace_matching_skips_escaped_quotes() {
        let input = "config {\n    name \"he said \\\"hi\\\"\"\n}\n";
        let output = KdlFormatter::replace_block(input, "config", Some("name \"replaced\""));
        assert!(output.contains("config {\n    name \"replaced\"\n}"));
    }

    #[test]
    fn brace_matching_skips_raw_strings() {
        let input = "config {\n    name r#\"{not a block}\"#\n}\n";
        let output = KdlFormatter::replace_block(input, "config", Some("name \"raw\""));
        assert!(output.contains("config {\n    name \"raw\"\n}"));
    }

    #[test]
    fn brace_matching_skips_comments() {
        let input =
            "config {\n    // { comment brace }\n    name \"demo\"\n    /* { block } */\n}\n";
        let output = KdlFormatter::replace_block(input, "config", Some("name \"replaced\""));
        assert!(output.contains("config {\n    name \"replaced\"\n}"));
    }

    #[test]
    fn remove_block() {
        let input = "config {\n    name \"demo\"\n}\nother {}\n";
        let output = KdlFormatter::replace_block(input, "config", None);
        assert!(!output.contains("config {"));
        assert!(output.contains("other {}"));
    }

    #[test]
    fn nested_blocks_are_not_treated_as_top_level() {
        let input = "root {\n    config {\n        name \"nested\"\n    }\n}\n";
        assert_eq!(KdlFormatter::find_block(input, "config"), None);
        let output = KdlFormatter::replace_block(input, "config", Some("name \"top-level\""));
        assert!(output.contains("name \"nested\""));
        assert!(output.ends_with("config {\n    name \"top-level\"\n}"));
    }
}
