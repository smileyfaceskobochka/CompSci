//! `.mpr` file format (UTF-8 text, 256 microcommands + RAM/PNA/PA).
//!
//! Layout recovered from `SaveAll` (0x47C7FC) and the three sample files:
//!
//! ```text
//! <header>
//! <MK legend>
//! <256 microprogram rows, 00..FF hex>
//! ОЗУ
//! <RAM legend>
//! <256 RAM rows: 16-bit value | 20-char label>
//! ПНА
//! <PNA legend>
//! <256 PNA rows: 8-bit value>
//! ПА
//! <PA legend>
//! <256 PA rows: 8-bit value>
//! <comments up to the last non-empty one>
//! 0x01
//! <16 register values, 16-bit binary>
//! <16 modified bits>
//! ```
//!
//! `SaveAll` writes the section headers `ОЗУ`, `ПНА`, `ПА` between the four
//! memo tables. The sample files predate the last seven control fields and
//! have 17-field rows; the parser accepts both forms and the writer emits the
//! full 24-field row that matches the 2006 header.

use std::fmt;
use std::path::{Path, PathBuf};

use anyhow::{Context, Result, bail};

pub const COMMANDS: usize = 256;
pub const REGS: usize = 16;
pub const LABEL_LEN: usize = 20;

pub const DEFAULT_HEADER: &str = "МК |МИ  A B  C0 OE  SC| CS  W  EA |D11-0 МИ A  U  CCE  C0 RLD OE | MS  LD  OE |CZ  OEV  LM  OEM";
pub const DEFAULT_LEGEND: &str =
    "NN: 777 F F  1   1  11| 1   1   1 | FFF  F  11 1   1   1   1   1 | 1   1   1 | 1   1   1   1";
pub const RAM_HEADER: &str = "ОЗУ";
pub const RAM_LEGEND: &str = "NN: 1111111111111111 |$$$$$$$$$$$$$$$$$$$$";
pub const PNA_HEADER: &str = "ПНА";
pub const PNA_LEGEND: &str = "NN: 11111111";
pub const PA_HEADER: &str = "ПА";
pub const PA_LEGEND: &str = "NN: 11111111";

/// OU part names, same tables as `foca-mou`.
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

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct MprCommand {
    /// OU control word `МИ` (3 octal digits): `{I8-6}{I5-3}{I2-0}`.
    pub mi: u16,
    pub a: u8,
    pub b: u8,
    pub c0: bool,
    pub oe: bool,
    pub sc: u8,
    pub cs: bool,
    pub w: bool,
    pub ea: bool,
    /// UU `D11-D0`, 12 bits.
    pub d: u16,
    /// UU microinstruction code.
    pub uu_mi: u8,
    pub uu_a: u8,
    pub u: bool,
    pub cce: bool,
    pub uu_c0: bool,
    pub rld: bool,
    pub uu_oe: bool,
    pub ms: bool,
    pub ld: bool,
    pub oe3: bool,
    pub cz: bool,
    pub oev: bool,
    pub lm: bool,
    pub oem: bool,
}

impl MprCommand {
    pub fn shift(&self) -> u8 {
        ((self.mi >> 6) & 7) as u8
    }

    pub fn alu(&self) -> u8 {
        ((self.mi >> 3) & 7) as u8
    }

    pub fn src(&self) -> u8 {
        (self.mi & 7) as u8
    }

    pub fn source_text(&self) -> &'static str {
        SOURCE_NAMES[self.src() as usize]
    }

    pub fn alu_text(&self) -> &'static str {
        ALU_NAMES[self.alu() as usize]
    }

    pub fn shift_text(&self) -> &'static str {
        SHIFT_NAMES[self.shift() as usize]
    }
}

impl fmt::Display for MprCommand {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "МИ={:03o} {} / {} / {}",
            self.mi,
            self.source_text(),
            self.alu_text(),
            self.shift_text()
        )
    }
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct RamCell {
    pub value: u16,
    pub label: String,
}

#[derive(Clone, Debug)]
pub struct MprProgram {
    pub commands: [Option<MprCommand>; COMMANDS],
    pub ram: [RamCell; COMMANDS],
    pub pna: [u8; COMMANDS],
    pub pa: [u8; COMMANDS],
    /// One comment per microcommand.
    pub comments: Vec<String>,
    pub registers: [u16; REGS],
    pub reg_enabled: [bool; REGS],
    pub path: Option<PathBuf>,
    pub legacy_backup: Option<PathBuf>,
    pub dirty: bool,
}

impl Default for MprProgram {
    fn default() -> Self {
        Self {
            commands: [None; COMMANDS],
            ram: std::array::from_fn(|_| RamCell::default()),
            pna: [0; COMMANDS],
            pa: [0; COMMANDS],
            comments: vec![String::new(); COMMANDS],
            registers: [0; REGS],
            reg_enabled: [false; REGS],
            path: None,
            legacy_backup: None,
            dirty: false,
        }
    }
}

impl MprProgram {
    pub fn parse(data: &[u8]) -> Result<Self> {
        let text = std::str::from_utf8(data).context("file is not valid UTF-8")?;
        Self::parse_text(text)
    }

    fn parse_text(text: &str) -> Result<Self> {
        let raw: Vec<&str> = text.lines().map(|l| l.trim_end_matches('\r')).collect();
        let mut program = MprProgram::default();
        let mut pos = 0usize;

        // Header + MK legend.
        if raw.is_empty() {
            return Ok(program);
        }
        pos += 1;
        if pos < raw.len() && raw[pos].starts_with("NN:") {
            pos += 1;
        }
        for _ in 0..COMMANDS {
            let Some(line) = raw.get(pos) else { break };
            pos += 1;
            if let Ok(Some((addr, command))) = parse_command_row(line) {
                program.commands[addr] = Some(command);
            }
        }

        // ОЗУ
        pos = find_header(&raw, pos, RAM_HEADER).unwrap_or(pos);
        if pos < raw.len() {
            pos += 1; // skip "ОЗУ"
        }
        if pos < raw.len() && raw[pos].starts_with("NN:") {
            pos += 1;
        }
        for _ in 0..COMMANDS {
            let Some(line) = raw.get(pos) else { break };
            pos += 1;
            if let Some((addr, cell)) = parse_ram_row(line) {
                program.ram[addr] = cell;
            }
        }

        // ПНА
        pos = find_header(&raw, pos, PNA_HEADER).unwrap_or(pos);
        if pos < raw.len() {
            pos += 1;
        }
        if pos < raw.len() && raw[pos].starts_with("NN:") {
            pos += 1;
        }
        for _ in 0..COMMANDS {
            let Some(line) = raw.get(pos) else { break };
            pos += 1;
            if let Some((addr, value)) = parse_byte_row(line) {
                program.pna[addr] = value;
            }
        }

        // ПА
        pos = find_header(&raw, pos, PA_HEADER).unwrap_or(pos);
        if pos < raw.len() {
            pos += 1;
        }
        if pos < raw.len() && raw[pos].starts_with("NN:") {
            pos += 1;
        }
        for _ in 0..COMMANDS {
            let Some(line) = raw.get(pos) else { break };
            pos += 1;
            if let Some((addr, value)) = parse_byte_row(line) {
                program.pa[addr] = value;
            }
        }

        // Comments until 0x01.
        for (addr, line) in raw.iter().skip(pos).enumerate() {
            if addr >= COMMANDS {
                break;
            }
            if *line == "\u{1}" {
                pos += addr + 1;
                break;
            }
            program.comments[addr] = (*line).to_string();
        }
        if let Some(idx) = raw.iter().skip(pos).position(|l| *l == "\u{1}") {
            pos += idx + 1;
        }

        for slot in program.registers.iter_mut() {
            let Some(line) = raw.get(pos) else { break };
            pos += 1;
            *slot = parse_bits_lenient(line.trim(), 16) as u16;
        }
        for slot in program.reg_enabled.iter_mut() {
            let Some(line) = raw.get(pos) else { break };
            pos += 1;
            *slot = line.trim() == "1";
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

        let text = decode_cp1251(&data);
        let mut program =
            Self::parse_text(&text).with_context(|| format!("parse legacy {}", path.display()))?;
        if program.count() == 0 && !text.contains("D11-0") {
            bail!("{} is not a .mpr file (invalid UTF-8)", path.display());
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
                None => text.push_str(&format_empty_row(addr)),
            }
            text.push_str("\r\n");
        }

        text.push_str(RAM_HEADER);
        text.push_str("\r\n");
        text.push_str(RAM_LEGEND);
        text.push_str("\r\n");
        for (addr, cell) in self.ram.iter().enumerate() {
            text.push_str(&format!(
                "{addr:02X}: {:016b} |{:<width$}",
                cell.value,
                cell.label,
                width = LABEL_LEN
            ));
            text.push_str("\r\n");
        }

        text.push_str(PNA_HEADER);
        text.push_str("\r\n");
        text.push_str(PNA_LEGEND);
        text.push_str("\r\n");
        for (addr, value) in self.pna.iter().enumerate() {
            text.push_str(&format!("{addr:02X}: {value:08b}"));
            text.push_str("\r\n");
        }

        text.push_str(PA_HEADER);
        text.push_str("\r\n");
        text.push_str(PA_LEGEND);
        text.push_str("\r\n");
        for (addr, value) in self.pa.iter().enumerate() {
            text.push_str(&format!("{addr:02X}: {value:08b}"));
            text.push_str("\r\n");
        }

        let last = self.comments.iter().rposition(|c| !c.is_empty());
        if let Some(last) = last {
            for line in &self.comments[..=last] {
                text.push_str(line);
                text.push_str("\r\n");
            }
        }
        text.push('\u{1}');
        text.push_str("\r\n");

        for i in 0..REGS {
            if self.reg_enabled[i] || self.registers[i] != 0 {
                text.push_str(&format!("{:016b}", self.registers[i]));
            }
            text.push_str("\r\n");
        }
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

fn find_header(raw: &[&str], from: usize, header: &str) -> Option<usize> {
    raw.iter()
        .enumerate()
        .skip(from)
        .find(|(_, line)| line.trim() == header)
        .map(|(idx, _)| idx)
}

fn parse_command_row(line: &str) -> Result<Option<(usize, MprCommand)>> {
    let trimmed = line.trim_start();
    let bytes = trimmed.as_bytes();
    if bytes.len() < 3 || !bytes[2].eq_ignore_ascii_case(&b':') {
        bail!("not a row");
    }
    let addr = usize::from_str_radix(&trimmed[0..2], 16)?;
    if addr >= COMMANDS {
        bail!("address {addr:02X} outside 00..FF");
    }
    let rest = &trimmed[3..];
    let cleaned = rest.replace(['|', '*'], " ");
    let tokens: Vec<&str> = cleaned.split_whitespace().collect();
    if tokens.iter().all(|t| t.chars().all(|c| c == '.')) {
        return Ok(None);
    }
    let tok = |i: usize| tokens.get(i).copied().unwrap_or("");
    let bit = |i: usize| tok(i).trim() == "1";
    let number = |i: usize, radix: u32| -> u16 {
        let t = tok(i).trim();
        if t.is_empty() || t.chars().all(|c| c == '.') {
            0
        } else {
            u16::from_str_radix(t, radix).unwrap_or(0)
        }
    };
    let command = MprCommand {
        mi: number(0, 8) & 0o777,
        a: number(1, 16) as u8 & 0xF,
        b: number(2, 16) as u8 & 0xF,
        c0: bit(3),
        oe: bit(4),
        sc: number(5, 2) as u8 & 3,
        cs: bit(6),
        w: bit(7),
        ea: bit(8),
        d: number(9, 16) & 0x0FFF,
        uu_mi: number(10, 16) as u8 & 0xF,
        uu_a: number(11, 2) as u8 & 3,
        u: bit(12),
        cce: bit(13),
        uu_c0: bit(14),
        rld: bit(15),
        uu_oe: bit(16),
        ms: bit(17),
        ld: bit(18),
        oe3: bit(19),
        cz: bit(20),
        oev: bit(21),
        lm: bit(22),
        oem: bit(23),
    };
    Ok(Some((addr, command)))
}

fn parse_ram_row(line: &str) -> Option<(usize, RamCell)> {
    let trimmed = line.trim_start();
    if trimmed.len() < 3 || trimmed.as_bytes()[2] != b':' {
        return None;
    }
    let addr = usize::from_str_radix(&trimmed[0..2], 16).ok()?;
    if addr >= COMMANDS {
        return None;
    }
    let rest = &trimmed[3..];
    let (value_part, label_part) = rest.split_once('|').unwrap_or((rest, ""));
    let value = parse_bits_lenient(value_part.trim(), 16) as u16;
    let label = label_part.trim_end().to_string();
    Some((addr, RamCell { value, label }))
}

fn parse_byte_row(line: &str) -> Option<(usize, u8)> {
    let trimmed = line.trim_start();
    if trimmed.len() < 3 || trimmed.as_bytes()[2] != b':' {
        return None;
    }
    let addr = usize::from_str_radix(&trimmed[0..2], 16).ok()?;
    if addr >= COMMANDS {
        return None;
    }
    let value = parse_bits_lenient(trimmed[3..].trim(), 8) as u8;
    Some((addr, value))
}

pub fn parse_bits_lenient(token: &str, width: usize) -> u32 {
    if token.is_empty() || token.chars().all(|c| c == '.') {
        return 0;
    }
    let mut value = 0u32;
    for ch in token.chars() {
        value = (value << 1) | u32::from(ch == '1');
    }
    if token.chars().count() > width {
        value &= (1u32 << width) - 1;
    }
    value
}

pub fn format_row(addr: usize, c: MprCommand) -> String {
    format!(
        "{addr:02X}: {mi:03o} {a:X} {b:X}  {c0}   {oe}  {sc:02b}| {cs}   {w}   {ea} | {d:03X}  {uu_mi:X}  {uu_a:02b} {u}   {cce}   {uu_c0}   {rld}   {uu_oe} | {ms}   {ld}   {oe3} | {cz}   {oev}   {lm}   {oem}",
        mi = c.mi,
        a = c.a,
        b = c.b,
        c0 = c.c0 as u8,
        oe = c.oe as u8,
        sc = c.sc,
        cs = c.cs as u8,
        w = c.w as u8,
        ea = c.ea as u8,
        d = c.d,
        uu_mi = c.uu_mi,
        uu_a = c.uu_a,
        u = c.u as u8,
        cce = c.cce as u8,
        uu_c0 = c.uu_c0 as u8,
        rld = c.rld as u8,
        uu_oe = c.uu_oe as u8,
        ms = c.ms as u8,
        ld = c.ld as u8,
        oe3 = c.oe3 as u8,
        cz = c.cz as u8,
        oev = c.oev as u8,
        lm = c.lm as u8,
        oem = c.oem as u8,
    )
}

pub fn format_empty_row(addr: usize) -> String {
    format!(
        "{addr:02X}: ... . .  .   .  ..| .   .   . | ...  .  .. .   .   .   .   . | .   .   . | .   .   .   ."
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

/// Decode-only CP1251 mapping for one-time migration; never used to write.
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

    #[test]
    fn parse_sample_sections() {
        let data = std::fs::read("tests/fixtures/sample.mpr").expect("fixture");
        let program = MprProgram::parse(&data).expect("parse");
        assert_eq!(program.count(), 17);
        let c = program.commands[0].expect("row 00");
        assert_eq!(c.mi, 0o343);
        assert_eq!(c.shift(), 0b011);
        assert_eq!(c.alu(), 0b100);
        assert_eq!(c.src(), 0b011);
        assert_eq!(c.a, 0);
        assert_eq!(c.b, 0xF);
        assert!(!c.c0);
        assert!(c.oe);
        assert_eq!(c.d, 0);
        assert_eq!(c.uu_mi, 0xE);
        assert_eq!(program.ram[0].value, 0x0100);
        assert_eq!(program.ram[0].label, "КОП.................");
        assert_eq!(program.pna[1], 0b0000_1100);
        assert_eq!(program.comment(0), "RF:=0");
        assert_eq!(program.comment(17), "R9:=11...1");
    }

    #[test]
    fn roundtrip_sample() {
        let data = std::fs::read("tests/fixtures/sample.mpr").expect("fixture");
        let first = MprProgram::parse(&data).expect("parse");
        let again = MprProgram::parse(&first.to_bytes()).expect("reparse");
        assert_eq!(first.commands, again.commands);
        assert_eq!(first.ram, again.ram);
        assert_eq!(first.pna, again.pna);
        assert_eq!(first.pa, again.pa);
        assert_eq!(first.comments, again.comments);
        assert_eq!(first.registers, again.registers);
        assert_eq!(first.reg_enabled, again.reg_enabled);
    }

    #[test]
    fn row_matches_full_header_format() {
        let c = MprCommand {
            mi: 0o343,
            a: 0,
            b: 0xF,
            c0: false,
            oe: true,
            sc: 0,
            cs: true,
            w: true,
            ea: true,
            d: 0,
            uu_mi: 0xE,
            uu_a: 0,
            u: false,
            cce: false,
            uu_c0: true,
            rld: true,
            uu_oe: false,
            ms: true,
            ld: true,
            oe3: false,
            cz: false,
            oev: false,
            lm: true,
            oem: false,
        };
        assert_eq!(
            format_row(0, c),
            "00: 343 0 F  0   1  00| 1   1   1 | 000  E  00 0   0   1   1   0 | 1   1   0 | 0   0   1   0"
        );
    }

    #[test]
    fn ram_and_byte_rows_roundtrip() {
        let mut p = MprProgram::default();
        p.ram[3] = RamCell {
            value: 0xABCD,
            label: "X".to_string(),
        };
        p.pna[4] = 0x5A;
        p.pa[5] = 0xA5;
        let again = MprProgram::parse(&p.to_bytes()).expect("reparse");
        assert_eq!(again.ram[3].value, 0xABCD);
        assert_eq!(again.ram[3].label, "X");
        assert_eq!(again.pna[4], 0x5A);
        assert_eq!(again.pa[5], 0xA5);
    }

    #[test]
    fn parse_sample_migrates_legacy_to_utf8() {
        let dir = tempfile::tempdir().expect("tempdir");
        let path = dir.path().join("legacy.mpr");
        let data = std::fs::read("tests/fixtures/legacy.mpr").expect("fixture");
        std::fs::write(&path, data).expect("write");
        let program = MprProgram::load(&path).expect("load");
        assert_eq!(program.count(), 17);
        assert!(program.legacy_backup.is_some());
        let text = String::from_utf8(std::fs::read(&path).expect("read")).expect("utf8");
        assert!(text.contains("RF:=0"));
    }
}
