//! Render source from a typed, effective tree or a flattened devicetree blob.

use std::fmt::Write as _;

use rustc_hash::FxHashMap;

use crate::mir::{Mir, MirDefinition, MirDefinitionValue, MirPropertyData, MirValue};

mod dtb;
pub use dtb::from_dtb;

#[cfg(test)]
mod tests;

impl Mir {
    /// Render the live definitions as DTS, retaining typed values and symbolic references.
    ///
    /// Unlike the diagnostic MIR listing, this merges node extensions and omits
    /// overwritten and deleted properties. It does not reproduce comments or macros.
    #[must_use]
    pub fn to_dts(&self) -> String {
        let mut out = String::from("/dts-v1/;\n");
        if self.sets_overlay() {
            out.push_str("/plugin/;\n");
        }

        if self.unresolved_extensions.is_empty() || self.contains_node("/") {
            write_tree(&mut out, "/", &self.definitions);
        }
        for extension in &self.unresolved_extensions {
            write_tree(&mut out, &extension.target.to_string(), &extension.body);
        }
        out
    }
}

#[derive(Default)]
struct Node<'a> {
    labels: Vec<&'a str>,
    omit_if_no_ref: bool,
    properties: Vec<(&'a str, &'a MirPropertyData)>,
    children: Vec<&'a str>,
}

fn write_tree(out: &mut String, root: &str, definitions: &[MirDefinition]) {
    // The live iterator is newest first. Keep sibling order but emit all
    // properties ahead of subnodes, even when a later extension added one.
    let mut nodes = FxHashMap::default();
    nodes.insert("/", Node::default());
    let live: Vec<_> = Mir::live_definitions(definitions, "/").collect();
    for def in live.into_iter().rev() {
        let path = def.path.as_str();
        let Some((prefix, name)) = path.rsplit_once('/') else {
            continue;
        };
        let parent = if prefix.is_empty() { "/" } else { prefix };
        match &def.value {
            MirDefinitionValue::Node(data) => {
                if !nodes.contains_key(path) {
                    nodes.entry(parent).or_default().children.push(path);
                }
                let node = nodes.entry(path).or_default();
                node.omit_if_no_ref |= data.omit_if_no_ref;
                for label in &data.labels {
                    if !node.labels.contains(&label.as_str()) {
                        node.labels.push(label);
                    }
                }
            }
            MirDefinitionValue::Property(data) => {
                nodes
                    .entry(parent)
                    .or_default()
                    .properties
                    .push((name, data));
            }
            _ => {}
        }
    }

    let mut stack = vec![(Some("/"), 0)];
    out.push('\n');
    while let Some((path, depth)) = stack.pop() {
        indent(out, depth);
        let Some(path) = path else {
            out.push_str("};\n");
            continue;
        };
        let node = &nodes[path];
        if node.omit_if_no_ref {
            out.push_str("/omit-if-no-ref/ ");
        }
        for label in &node.labels {
            out.push_str(label);
            out.push_str(": ");
        }
        out.push_str(if path == "/" {
            root
        } else {
            path.rsplit('/').next().unwrap_or(path)
        });
        out.push_str(" {\n");
        for (name, property) in &node.properties {
            write_property(out, depth + 1, name, &property.values);
        }

        stack.push((None, depth));
        stack.extend(
            node.children
                .iter()
                .rev()
                .map(|child| (Some(*child), depth + 1)),
        );
    }
}

fn indent(out: &mut String, depth: usize) {
    // Whitespace is cosmetic. Bound its cost for deeply nested blobs.
    out.extend(std::iter::repeat_n('\t', depth.min(32)));
}

fn write_property(out: &mut String, depth: usize, name: &str, values: &[MirValue]) {
    indent(out, depth);
    out.push_str(name);
    for (i, value) in values.iter().enumerate() {
        out.push_str(if i == 0 { " = " } else { ", " });
        if let MirValue::String(text) = value {
            write_string(out, text);
        } else {
            let _ = write!(out, "{value}");
        }
    }
    out.push_str(";\n");
}

// Rust's Debug escapes for control characters are not DTS escapes.
fn write_string(out: &mut String, text: &str) {
    out.push('"');
    let mut after_hex = false;
    for c in text.chars() {
        if c.is_ascii_control() || (after_hex && c.is_ascii_hexdigit()) {
            let _ = write!(out, "\\x{:02x}", u32::from(c));
            after_hex = true;
        } else {
            if matches!(c, '"' | '\\') {
                out.push('\\');
            }
            out.push(c);
            after_hex = false;
        }
    }
    out.push('"');
}
