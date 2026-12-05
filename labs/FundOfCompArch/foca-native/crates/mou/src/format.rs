//! `.mou` file format (UTF-8 text table, 64 microcommands).
//!
//! Layout recovered from `Деление.mou`, `LoadAll`/`SaveAll` (0x47EC94 /
//! 0x47FB3C) and the field table used by `Model`:
//!
//! ```text
//! МК |I8-6|I5-3|I2-0|    D     |  A |  B  | C0  OE   SC1-0
//! NN: 111  111  111   11111111  1111 1111   1   1    1   1
//! 00: 011  100  011   00000000  0000 1000   0   1    0   0
//! ...
//! <comments up to the last non-empty one>
//! 0x01
//! <16 register values, one per line>
//! <16 modified bits, one per line: 0/1>
//! ```
//!
//! Comments and the register block are exactly what the original writer emits
//! (`sub_473AFC` and the tail of `SaveAll`). The original reads the table
//! header without validating it, so the native app can emit a UTF-8 header
//! while keeping the file loadable by `mou.exe`.

use std::fmt;
use std::path::{Path, PathBuf};

use anyhow::{Context, Result, bail};

pub const ROWS: usize = 64;
pub const REGS: usize = 16;

pub const DEFAULT_HEADER: &str = "МК |I8-6|I5-3|I2-0|    D     |  A |  B  | C0  OE   SC1-0";
pub const DEFAULT_LEGEND: &str = "NN: 111  111  111   11111111  1111 1111   1   1    1   1";

/// One operational microcommand.
///
/// Field order matches the original `sub_473500` indices: `I8-6` is field 2,
/// `I5-3` field 3, `I2-0` field 4, `D` field 5, `A` field 6, `B` field 7,
/// `C0` field 8, `OE` field 9 and `SC1-0` fields 10/11.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct MouCommand {
    /// `I8-I6`: shifter mode (0..7).
    pub shift: u8,
    /// `I5-I3`: ALU operation (0..7).
    pub alu: u8,
    /// `I2-I0`: operand-source selector (0..7).
    pub src: u8,
    /// `D`: 8-bit input data.
    pub d: u8,
    /// `A`: first register address (0..15).
    pub a: u8,
    /// `B`: second register / write destination (0..15).
    pub b: u8,
    /// `C0`: carry input.
    pub c0: bool,
    /// `^OE`: output enable, active low.
    pub oe: bool,
    /// `SC1-SC0`: shift variant (0..3).
    pub sc: u8,
}

impl MouCommand {
    pub fn src_text(self) -> &'static str {
        SOURCE_NAMES[(self.src & 7) as usize]
    }

    pub fn alu_text(self) -> &'static str {
        ALU_NAMES[(self.alu & 7) as usize]
    }

    pub fn shift_text(self) -> &'static str {
        SHIFT_NAMES[(self.shift & 7) as usize]
    }

    pub fn sc_text(self) -> &'static str {
        SC_NAMES[(self.sc & 3) as usize]
    }
}

impl fmt::Display for MouCommand {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "{}: {} / {} / {}",
            self.src_text(),
            self.alu_text(),
            self.shift_text(),
            self.sc_text()
        )
    }
}

/// Names of the `I2-I0` operand-source selectors, recovered from the switch in
/// `Model` (0x480E88).
pub const SOURCE_NAMES: [&str; 8] = [
    "R[A], Q",
    "R[A], R[B]",
    "Q",
    "0, R[B]",
    "0, R[A]",
    "D, R[A]",
    "D, Q",
    "D, 0",
];

/// Names of the `I5-I3` ALU operations.
pub const ALU_NAMES: [&str; 8] = [
    "сложение с переносом",
    "вычитание",
    "обратное вычитание",
    "ИЛИ",
    "И",
    "И-НЕ",
    "исключающее ИЛИ",
    "исключающее ИЛИ-НЕ",
];

/// Names of the `I8-I6` shifter modes.
pub const SHIFT_NAMES: [&str; 8] = [
    "без сдвига",
    "запись в Q",
    "запись в R[B]",
    "запись в R[B]",
    "сдвиг вправо",
    "сдвиг вправо",
    "сдвиг влево",
    "сдвиг влево",
];

/// Names of the `SC1-SC0` shift variants.
pub const SC_NAMES: [&str; 4] = ["логический", "через перенос", "регистр Q", "арифметический"];

#[derive(Clone, Debug)]
pub struct MouProgram {
    pub commands: [Option<MouCommand>; ROWS],
    /// Initial values of R0..R15.
    pub registers: [u8; REGS],
    /// The original stores the `Modified` bit of every register edit; it marks
    /// which registers were initialised by the user.
    pub reg_enabled: [bool; REGS],
    /// One comment per microcommand, like the original `Edit1` array.
    pub comments: Vec<String>,
    pub header: String,
    pub legend: String,
    pub path: Option<PathBuf>,
    /// Original file renamed to `..._legacy.mou` during one-time migration.
    pub legacy_backup: Option<PathBuf>,
    pub dirty: bool,
}

impl Default for MouProgram {
    fn default() -> Self {
        Self {
            commands: [None; ROWS],
            registers: [0; REGS],
            reg_enabled: [false; REGS],
            comments: vec![String::new(); ROWS],
            header: DEFAULT_HEADER.to_string(),
            legend: DEFAULT_LEGEND.to_string(),
            path: None,
            legacy_backup: None,
            dirty: false,
        }
    }
}

impl MouProgram {
    pub fn parse(data: &[u8]) -> Result<Self> {
        let text = std::str::from_utf8(data).context("file is not valid UTF-8")?;
        Self::parse_text(text)
    }

    fn parse_text(text: &str) -> Result<Self> {
        let mut lines = text.lines();
        let header = lines
            .next()
            .unwrap_or(DEFAULT_HEADER)
            .trim_end_matches('\r')
            .to_string();
        let legend = lines
            .next()
            .unwrap_or(DEFAULT_LEGEND)
            .trim_end_matches('\r')
            .to_string();
        let mut program = MouProgram {
            header,
            legend,
            ..Default::default()
        };

        for _ in 0..ROWS {
            let Some(raw) = lines.next() else { break };
            let line = raw.trim_end_matches('\r');
            if let Ok(Some((addr, command))) = parse_row(line) {
                if addr >= ROWS {
                    bail!("address {addr:02o} outside 0..{:02o}", ROWS - 1);
                }
                program.commands[addr] = Some(command);
            }
        }

        // Comments: rows 0..=last non-empty, terminated by a line with 0x01.
        for (addr, raw) in lines.by_ref().enumerate() {
            if addr >= ROWS {
                break;
            }
            let line = raw.trim_end_matches('\r');
            if line == "\u{1}" {
                break;
            }
            program.comments[addr] = line.to_string();
        }

        // 16 register values (binary; empty/`.` means zero).
        for slot in program.registers.iter_mut() {
            let Some(raw) = lines.next() else { break };
            let line = raw.trim_end_matches('\r').trim();
            *slot = parse_bits(line, 8)?;
        }

        // 16 modified/enabled bits.
        for slot in program.reg_enabled.iter_mut() {
            let Some(raw) = lines.next() else { break };
            *slot = raw.trim_end_matches('\r').trim() == "1";
        }
        Ok(program)
    }

    pub fn comment(&self, addr: usize) -> &str {
        self.comments.get(addr).map(String::as_str).unwrap_or("")
    }

    pub fn comment_mut(&mut self, addr: usize) -> &mut String {
        &mut self.comments[addr]
    }

    pub fn load(path: impl AsRef<Path>) -> Result<Self> {
        let path = path.as_ref();
        let data = std::fs::read(path).with_context(|| format!("read {}", path.display()))?;
        if std::str::from_utf8(&data).is_ok() {
            let mut program =
                Self::parse(&data).with_context(|| format!("parse {}", path.display()))?;
            program.path = Some(path.to_path_buf());
            program.dirty = false;
            return Ok(program);
        }

        // Legacy Windows-1251 file: decode for migration, never encode back.
        let text = decode_cp1251(&data);
        let mut program =
            Self::parse_text(&text).with_context(|| format!("parse legacy {}", path.display()))?;
        if program.count() == 0 && !text.contains("I8-6") {
            bail!("{} is not a .mou table (invalid UTF-8)", path.display());
        }
        let backup = unique_legacy_path(path);
        std::fs::rename(path, &backup)
            .with_context(|| format!("rename legacy file to {}", backup.display()))?;
        if let Err(err) = std::fs::write(path, text.as_bytes()) {
            let _ = std::fs::rename(&backup, path);
            return Err(err).with_context(|| format!("rewrite {} as UTF-8", path.display()));
        }
        program.path = Some(path.to_path_buf());
        program.legacy_backup = Some(backup);
        program.dirty = false;
        Ok(program)
    }

    pub fn migration_note(&self) -> Option<String> {
        self.legacy_backup.as_ref().map(|backup| {
            format!(
                "legacy перекодирован в UTF-8; исходник сохранён как {}",
                backup.display()
            )
        })
    }

    pub fn to_bytes(&self) -> Vec<u8> {
        let mut text = String::new();
        text.push_str(DEFAULT_HEADER);
        text.push_str("\r\n");
        text.push_str(DEFAULT_LEGEND);
        text.push_str("\r\n");
        for (addr, command) in self.commands.iter().enumerate() {
            match command {
                Some(c) => text.push_str(&format_row(addr, *c)),
                None => text.push_str(&format!(
                    "{addr:02o}: ...  ...  ...   ........  .... ....   .   .    .   ."
                )),
            }
            text.push_str("\r\n");
        }

        // Comments up to the last non-empty one, then the 0x01 terminator.
        let last = self.comments.iter().rposition(|c| !c.is_empty());
        if let Some(last) = last {
            for line in &self.comments[..=last] {
                text.push_str(line);
                text.push_str("\r\n");
            }
        }
        text.push('\u{1}');
        text.push_str("\r\n");

        // Register values: the original writes the edit text. Disabled
        // registers stay empty, enabled ones are 8-bit binary. A non-zero
        // value is always written so no data is lost.
        for i in 0..REGS {
            if self.reg_enabled[i] || self.registers[i] != 0 {
                text.push_str(&format!("{:08b}", self.registers[i]));
            }
            text.push_str("\r\n");
        }
        // Modified/enabled bits.
        for i in 0..REGS {
            let enabled = self.reg_enabled[i] || self.registers[i] != 0;
            text.push(if enabled { '1' } else { '0' });
            text.push_str("\r\n");
        }
        text.into_bytes()
    }

    pub fn save(&mut self, path: impl AsRef<Path>) -> Result<()> {
        let path = path.as_ref();
        std::fs::write(path, self.to_bytes())
            .with_context(|| format!("write {}", path.display()))?;
        self.path = Some(path.to_path_buf());
        self.dirty = false;
        Ok(())
    }

    pub fn count(&self) -> usize {
        self.commands.iter().filter(|c| c.is_some()).count()
    }
}

fn parse_row(line: &str) -> Result<Option<(usize, MouCommand)>> {
    let trimmed = line.trim_start();
    let bytes = trimmed.as_bytes();
    if bytes.len() < 3
        || !bytes[0].is_ascii_digit()
        || !bytes[1].is_ascii_digit()
        || bytes[2] != b':'
    {
        bail!("not a row");
    }
    let addr = usize::from_str_radix(&trimmed[0..2], 8)?;
    let rest = &trimmed[3..];
    let tokens: Vec<&str> = rest.split_whitespace().collect();
    if tokens.iter().all(|t| t.chars().all(|c| c == '.')) {
        return Ok(None);
    }

    let token =
        |idx: usize| -> u8 { parse_bits(tokens.get(idx).copied().unwrap_or(""), 8).unwrap_or(0) };
    let bit = |idx: usize| -> bool { tokens.get(idx).map(|t| t.trim() == "1").unwrap_or(false) };

    let command = MouCommand {
        shift: token(0) & 7,
        alu: token(1) & 7,
        src: token(2) & 7,
        d: token(3),
        a: token(4) & 0xF,
        b: token(5) & 0xF,
        c0: bit(6),
        oe: bit(7),
        sc: (u8::from(bit(8)) << 1) | u8::from(bit(9)),
    };
    Ok(Some((addr, command)))
}

pub fn parse_bits(token: &str, width: usize) -> Result<u8> {
    let token = token.trim();
    if token.is_empty() || token.chars().all(|c| c == '.') {
        return Ok(0);
    }
    // The original treats every non-`1` character as a zero bit; accept the
    // same lenient form so dotted/partially-filled files still load.
    let mut value = 0u16;
    for ch in token.chars() {
        value = (value << 1) | u16::from(ch == '1');
    }
    let digits = token.chars().count();
    if digits > width {
        // Keep the low `width` bits like a fixed-width register slice.
        let mask = (1u16 << width) - 1;
        value &= mask;
    }
    Ok(value as u8)
}

pub fn format_row(addr: usize, c: MouCommand) -> String {
    format!(
        "{addr:02o}: {shift:03b}  {alu:03b}  {src:03b}   {d:08b}  {a:04b} {b:04b}   {c0}   {oe}    {sc1}   {sc0}",
        shift = c.shift,
        alu = c.alu,
        src = c.src,
        d = c.d,
        a = c.a,
        b = c.b,
        c0 = c.c0 as u8,
        oe = c.oe as u8,
        sc1 = (c.sc >> 1) & 1,
        sc0 = c.sc & 1,
    )
}

fn unique_legacy_path(path: &Path) -> PathBuf {
    let parent = path.parent().unwrap_or_else(|| Path::new("."));
    let stem = path
        .file_stem()
        .map(|s| s.to_string_lossy().into_owned())
        .unwrap_or_else(|| "program".to_string());
    let ext = path.extension().map(|s| s.to_string_lossy().into_owned());
    let mut candidate = match &ext {
        Some(ext) => parent.join(format!("{stem}_legacy.{ext}")),
        None => parent.join(format!("{stem}_legacy")),
    };
    let mut n = 2;
    while candidate.exists() {
        candidate = match &ext {
            Some(ext) => parent.join(format!("{stem}_legacy_{n}.{ext}")),
            None => parent.join(format!("{stem}_legacy_{n}")),
        };
        n += 1;
    }
    candidate
}

/// Decode-only CP1251 mapping for one-time migration of old files.
/// The native app never writes this encoding.
fn decode_cp1251(data: &[u8]) -> String {
    data.iter().map(|&b| cp1251_char(b)).collect()
}

fn cp1251_char(b: u8) -> char {
    match b {
        0x00..=0x7F => b as char,
        0x80 => 'Ђ',
        0x81 => 'Ѓ',
        0x82 => '‚',
        0x83 => 'ѓ',
        0x84 => '„',
        0x85 => '…',
        0x86 => '†',
        0x87 => '‡',
        0x88 => '€',
        0x89 => '‰',
        0x8A => 'Љ',
        0x8B => '‹',
        0x8C => 'Њ',
        0x8D => 'Ќ',
        0x8E => 'Ћ',
        0x8F => 'Џ',
        0x90 => 'ђ',
        0x91 => '‘',
        0x92 => '’',
        0x93 => '“',
        0x94 => '”',
        0x95 => '•',
        0x96 => '–',
        0x97 => '—',
        0x98 => '�',
        0x99 => '™',
        0x9A => 'љ',
        0x9B => '›',
        0x9C => 'њ',
        0x9D => 'ќ',
        0x9E => 'ћ',
        0x9F => 'џ',
        0xA0 => '\u{00A0}',
        0xA1 => 'Ў',
        0xA2 => 'ў',
        0xA3 => 'Ј',
        0xA4 => '¤',
        0xA5 => 'Ґ',
        0xA6 => '¦',
        0xA7 => '§',
        0xA8 => 'Ё',
        0xA9 => '©',
        0xAA => 'Є',
        0xAB => '«',
        0xAC => '¬',
        0xAD => '\u{00AD}',
        0xAE => '®',
        0xAF => 'Ї',
        0xB0 => '°',
        0xB1 => '±',
        0xB2 => 'І',
        0xB3 => 'і',
        0xB4 => 'ґ',
        0xB5 => 'µ',
        0xB6 => '¶',
        0xB7 => '·',
        0xB8 => 'ё',
        0xB9 => '№',
        0xBA => 'є',
        0xBB => '»',
        0xBC => 'ј',
        0xBD => 'Ѕ',
        0xBE => 'ѕ',
        0xBF => 'ї',
        0xC0..=0xFF => char::from_u32(0x0410 + (b as u32 - 0xC0)).unwrap_or('?'),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn sample_copy() -> (tempfile::TempDir, PathBuf) {
        let dir = tempfile::tempdir().expect("tempdir");
        let path = dir.path().join("legacy.mou");
        let data = std::fs::read("tests/fixtures/legacy.mou").expect("fixture");
        std::fs::write(&path, data).expect("write fixture");
        (dir, path)
    }

    #[test]
    fn parse_sample_fields() {
        let data = std::fs::read("tests/fixtures/sample.mou").expect("fixture");
        let program = MouProgram::parse(&data).expect("parse");
        assert_eq!(program.count(), 7);
        let c = program.commands[0].expect("row 0");
        assert_eq!(c.shift, 0b011);
        assert_eq!(c.alu, 0b100);
        assert_eq!(c.src, 0b011);
        assert_eq!(c.d, 0);
        assert_eq!(c.a, 0);
        assert_eq!(c.b, 0b1000);
        assert!(!c.c0);
        assert!(c.oe);
        assert_eq!(c.sc, 0);
        assert_eq!(program.comment(0), "R8:=0  (Z:=0)");
        assert_eq!(program.comment(6), "R9:=11111111");
    }

    #[test]
    fn parse_sample_registers_and_flags() {
        let data = std::fs::read("tests/fixtures/sample.mou").expect("fixture");
        let program = MouProgram::parse(&data).expect("parse");
        assert_eq!(program.registers, [0; 16]);
        assert_eq!(program.reg_enabled, [false; 16]);
    }

    #[test]
    fn roundtrip_sample() {
        let data = std::fs::read("tests/fixtures/sample.mou").expect("fixture");
        let first = MouProgram::parse(&data).expect("parse");
        let again = MouProgram::parse(&first.to_bytes()).expect("reparse");
        assert_eq!(first.commands, again.commands);
        assert_eq!(first.registers, again.registers);
        assert_eq!(first.reg_enabled, again.reg_enabled);
        assert_eq!(first.comments, again.comments);
    }

    #[test]
    fn registers_roundtrip() {
        let mut program = MouProgram::default();
        program.commands[0] = Some(MouCommand {
            shift: 4,
            alu: 0,
            src: 1,
            d: 0xA5,
            a: 3,
            b: 9,
            c0: true,
            oe: false,
            sc: 2,
        });
        program.registers[0] = 0xFF;
        program.registers[15] = 0x01;
        program.reg_enabled[0] = true;
        program.reg_enabled[15] = true;
        let bytes = program.to_bytes();
        let again = MouProgram::parse(&bytes).expect("reparse");
        assert_eq!(again.commands[0], program.commands[0]);
        assert_eq!(again.registers[0], 0xFF);
        assert_eq!(again.registers[15], 0x01);
        assert!(again.reg_enabled[0]);
        assert!(again.reg_enabled[15]);
        assert!(!again.reg_enabled[1]);
    }

    #[test]
    fn row_spacing_matches_sample() {
        let c = MouCommand {
            shift: 0b011,
            alu: 0b100,
            src: 0b011,
            d: 0,
            a: 0,
            b: 0b1000,
            c0: false,
            oe: true,
            sc: 0,
        };
        assert_eq!(
            format_row(0, c),
            "00: 011  100  011   00000000  0000 1000   0   1    0   0"
        );
    }

    #[test]
    fn parse_sample_migrates_legacy_to_utf8() {
        let (_dir, path) = sample_copy();
        let program = MouProgram::load(&path).expect("load legacy");
        assert_eq!(program.count(), 7);
        assert!(program.legacy_backup.is_some());
        let data = std::fs::read(&path).expect("read migrated");
        let text = String::from_utf8(data).expect("utf-8");
        assert!(text.contains("R8:=0"));
        assert!(!text.contains('\u{FFFD}'));
    }
}
