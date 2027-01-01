use crate::{
    db::{BaseDatabase, BaseDb},
    lowering::lower_root_file,
    settings::PreprocessSettings,
};

use super::{Mir, from_dtb};

fn lower(text: &str) -> Mir {
    let db = BaseDatabase::default();
    PreprocessSettings::new(&db, vec![], vec![]);
    let path = std::env::current_dir().unwrap().join("input.dts");
    let file = db
        .get_files()
        .add_virtual(&db, path.try_into().unwrap(), text.to_owned());
    let result = lower_root_file(&db, file).unwrap();
    let diagnostics = result.diagnostics(&db);
    assert!(diagnostics.is_empty(), "{diagnostics:#?}");
    result.mir(&db).clone()
}

#[test]
fn render_live_properties_before_children() {
    let mir = lower(
        r#"/dts-v1/;
/ {
    target: bus {
        flag;
        old = <1>;
        gone;
        first {};
        second {};
    };
    aliases { a = &target; };
};
&target {
    /delete-property/ gone;
    old = /bits/ 16 <2 3>, [ff 00], "hello", <&target 4>;
    extra = /bits/ 64 <4294967296>;
    /delete-node/ first;
};"#,
    );
    let dts = mir.to_dts();
    assert_eq!(
        dts,
        "/dts-v1/;\n\n/ {\n\
        \ttarget: bus {\n\
        \t\tflag;\n\
        \t\told = /bits/ 16 <2 3>, [ff00], \"hello\", <&target 4>;\n\
        \t\textra = /bits/ 64 <4294967296>;\n\
        \t\tsecond {\n\t\t};\n\
        \t};\n\
        \taliases {\n\t\ta = &target;\n\t};\n\
        };\n"
    );
    assert_eq!(lower(&dts).to_dts(), dts);
}

#[test]
fn preserve_overlay_fragments_and_escaped_strings() {
    let input = r#"/dts-v1/;
/plugin/;
&external { text = "quote: \" slash: \\ line:\nabc"; };
&{/other} { /omit-if-no-ref/ child {}; };"#;
    let dts = lower(input).to_dts();
    assert!(dts.starts_with("/dts-v1/;\n/plugin/;\n\n&external {"));
    assert!(dts.contains("&{/other} {\n\t/omit-if-no-ref/ child {"));
    assert_eq!(lower(&dts).to_dts(), dts);
}

// A reservation, a string list, a byte array with padding, and a child
// containing two cells and a boolean. No external compiler is needed.
fn sample(version: u32) -> Vec<u8> {
    let names = b"compatible\0bytes\0cells\0enabled\0";
    let mut tokens = vec![1u32, 0]; // Begin the root, including its empty name.
    tokens.extend([3, 8, 0, 0x6162_6300, 0x6465_6600]); // compatible
    tokens.push(4); // NOP
    tokens.extend([3, 3, 11, 0xdead_6600]); // bytes
    tokens.extend([1, 0x6275_7300]); // bus
    tokens.extend([3, 8, 17, 42, u32::MAX]); // cells
    tokens.extend([3, 0, 23]); // enabled
    tokens.extend([2, 2, 9]); // End bus, root and structure.

    let size = u32::try_from(tokens.len() * 4).unwrap();
    let names_len = u32::try_from(names.len()).unwrap();
    let mut words = vec![0xd00d_feed, 72 + size + names_len, 72, 72 + size, 40];
    words.extend([
        version,
        16,
        0,
        names_len,
        if version == 16 { 0 } else { size },
    ]);
    words.extend([1, 0x1000, 0, 0x40, 0, 0, 0, 0]);
    words.extend(tokens);
    let mut blob: Vec<_> = words.into_iter().flat_map(u32::to_be_bytes).collect();
    blob.extend_from_slice(names);
    blob
}

#[test]
fn decompile_both_header_layouts() {
    for version in [16, 17] {
        let dts = from_dtb(&sample(version)).unwrap();
        assert_eq!(
            dts,
            "/dts-v1/;\n/memreserve/ 0x100001000 0x40;\n\n/ {\n\
            \tcompatible = \"abc\", \"def\";\n\
            \tbytes = [dead66];\n\
            \tbus {\n\t\tcells = <42 4294967295>;\n\t\tenabled;\n\t};\n\
            };\n"
        );
    }
}

#[test]
fn reject_incomplete_blobs_and_invalid_offsets() {
    let blob = sample(17);
    for end in 0..blob.len() {
        assert!(from_dtb(&blob[..end]).is_err());
    }
    // Misaligned structure, truncated map, unsupported version, bad name
    // offset, a property outside the root, and a missing end-node token.
    for (offset, word) in [
        (8, 73),
        (16, 64),
        (20, 15),
        (88, u32::MAX),
        (72, 3),
        (164, 9),
    ] {
        let mut invalid = blob.clone();
        invalid[offset..offset + 4].copy_from_slice(&word.to_be_bytes());
        assert!(from_dtb(&invalid).is_err(), "word at offset {offset}");
    }
}
