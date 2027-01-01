use std::{
    fmt::Write as _,
    io::{self, ErrorKind, Read},
};

use super::{indent, write_property};
use crate::mir::{MirCellList, MirValue};

const MAGIC: u32 = 0xd00d_feed;
const BEGIN_NODE: u32 = 1;
const END_NODE: u32 = 2;
const PROP: u32 = 3;
const NOP: u32 = 4;
const END: u32 = 9;

fn invalid(message: &'static str) -> io::Error {
    io::Error::new(ErrorKind::InvalidData, message)
}

fn word(bytes: &mut &[u8]) -> io::Result<u32> {
    let mut data = [0; 4];
    bytes.read_exact(&mut data)?;
    Ok(u32::from_be_bytes(data))
}

fn block(blob: &[u8], start: usize, size: usize) -> io::Result<&[u8]> {
    blob.get(start..)
        .and_then(|rest| rest.get(..size))
        .ok_or_else(|| invalid("DTB block outside blob"))
}

/// Decompile a version 16 or 17 flattened devicetree, without invoking dtc.
///
/// DTBs store untyped property bytes. Preserve their contents using printable
/// string lists, big-endian cells or byte strings, in that order. Labels, macros
/// and the original cell widths cannot in general be recovered.
///
/// # Errors
/// Returns an error for unsupported headers, out-of-bounds blocks, malformed
/// names, truncated tokens or an unbalanced tree.
pub fn from_dtb(blob: &[u8]) -> io::Result<String> {
    let mut header = blob;
    if word(&mut header)? != MAGIC {
        return Err(invalid("not a flattened devicetree"));
    }
    let blob = block(blob, 0, word(&mut header)? as usize)?;
    let structure = word(&mut header)? as usize;
    let strings = word(&mut header)? as usize;
    let reservations = word(&mut header)? as usize;
    let version = word(&mut header)?;
    let last_compatible = word(&mut header)?;
    if version < 16 || last_compatible > version || last_compatible > 17 {
        return Err(invalid("unsupported DTB version"));
    }
    let _boot_cpu = word(&mut header)?;
    let strings_len = word(&mut header)? as usize;
    let structure_len = if version == 16 {
        strings.saturating_sub(structure)
    } else {
        word(&mut header)? as usize
    };

    if reservations < 40
        || !reservations.is_multiple_of(8)
        || !structure.is_multiple_of(4)
        || structure > strings
        || structure_len > strings - structure
    {
        return Err(invalid("invalid DTB block layout"));
    }
    let mut map = blob
        .get(reservations..structure)
        .ok_or_else(|| invalid("invalid DTB reservation map"))?;
    let names = block(blob, strings, strings_len)?;
    let tokens = block(blob, structure, structure_len)?;
    let mut out = String::from("/dts-v1/;\n");
    loop {
        let mut address = [0; 8];
        let mut size = [0; 8];
        map.read_exact(&mut address)?;
        map.read_exact(&mut size)?;
        let (address, size) = (u64::from_be_bytes(address), u64::from_be_bytes(size));
        if address == 0 && size == 0 {
            break;
        }
        let _ = writeln!(out, "/memreserve/ 0x{address:x} 0x{size:x};");
    }
    out.push('\n');

    write_structure(tokens, names, &mut out)?;
    Ok(out)
}

fn write_structure(mut tokens: &[u8], names: &[u8], out: &mut String) -> io::Result<()> {
    let structure_len = tokens.len();
    let mut depth = 0;
    let mut seen_root = false;
    let mut after_child = false;
    loop {
        match word(&mut tokens)? {
            BEGIN_NODE => {
                let name = name_at(tokens)?;
                tokens = &tokens[(name.len() + 1)..];
                indent(out, depth);
                if depth == 0 {
                    if seen_root || !name.is_empty() {
                        return Err(invalid("invalid DTB root"));
                    }
                    seen_root = true;
                    out.push('/');
                } else if name.is_empty() {
                    return Err(invalid("empty DTB node name"));
                } else {
                    out.push_str(name);
                }
                out.push_str(" {\n");
                depth += 1;
                after_child = false;
            }
            PROP if depth > 0 && !after_child => {
                let len = word(&mut tokens)? as usize;
                let offset = word(&mut tokens)? as usize;
                let name = name_at(
                    names
                        .get(offset..)
                        .ok_or_else(|| invalid("invalid property name offset"))?,
                )?;
                if name.is_empty() {
                    return Err(invalid("empty DTB property name"));
                }
                let (data, rest) = tokens
                    .split_at_checked(len)
                    .ok_or_else(|| invalid("truncated DTB property"))?;
                tokens = rest;
                write_property(out, depth, name, &values(data));
            }
            END_NODE if depth > 0 => {
                depth -= 1;
                indent(out, depth);
                out.push_str("};\n");
                after_child = true;
            }
            NOP => {}
            END if seen_root && depth == 0 && tokens.iter().all(|&b| b == 0) => return Ok(()),
            _ => return Err(invalid("unexpected DTB structure token")),
        }
        // Both variable-length tokens are padded to the next four-byte boundary.
        let consumed = structure_len - tokens.len();
        tokens = tokens
            .get(consumed.next_multiple_of(4) - consumed..)
            .ok_or_else(|| invalid("truncated DTB padding"))?;
    }
}

fn name_at(bytes: &[u8]) -> io::Result<&str> {
    let end = bytes
        .iter()
        .position(|&b| b == 0)
        .ok_or_else(|| invalid("unterminated DTB name"))?;
    let name = &bytes[..end];
    if !name
        .iter()
        .all(|b| b.is_ascii_alphanumeric() || b",._+*#?@-".contains(b))
    {
        return Err(invalid("invalid DTB name"));
    }
    std::str::from_utf8(name).map_err(|_| invalid("invalid DTB name"))
}

fn values(data: &[u8]) -> Vec<MirValue> {
    if data.is_empty() {
        return Vec::new();
    }
    if let Some(text) = data.strip_suffix(&[0])
        && let Ok(text) = std::str::from_utf8(text)
        && text
            .split('\0')
            .all(|s| !s.is_empty() && !s.chars().any(char::is_control))
    {
        return text
            .split('\0')
            .map(|s| MirValue::String(s.to_owned()))
            .collect();
    }
    let (cells, tail) = data.as_chunks::<4>();
    if tail.is_empty() {
        let cells = cells
            .iter()
            .map(|&cell| u32::from_be_bytes(cell).into())
            .collect();
        vec![MirValue::CellList(MirCellList::Bits32(cells))]
    } else {
        vec![MirValue::Bytestring(data.to_owned())]
    }
}
