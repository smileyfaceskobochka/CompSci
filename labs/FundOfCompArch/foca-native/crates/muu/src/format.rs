//! `.muu` file format (UTF-8 text table, 64 microcommands).
//!
//! Header layout from the original `muu.exe` and `Деление-УУ.muu`:
//!
//! ```text
//! MK |  D11-D0 |I3-I0 |A10   U CCE  C0  RLD  OE |Z F3 OVR  C4
//! NN:   7777     1111   11   1  1   1    1    1 |1  1   1  1
//! 00:   0000     1110   00   0  0   1    1    0 |0  0   0  0
//! ...

use std::fmt;

use anyhow::{Context, Result, bail};

pub const ROWS: usize = 64;
pub const STACK_LIMIT: usize = 5;

pub const DEFAULT_HEADER: &str = "MK |  D11-D0 |I3-I0 |A10   U CCE  C0  RLD  OE |Z F3 OVR  C4";
pub const DEFAULT_LEGEND: &str = "NN:   7777     1111   11   1  1   1    1    1 |1  1   1  1";

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Flags {
    pub z: bool,
    pub f3: bool,
    pub ovr: bool,
    pub c4: bool,
}

impl Flags {
    pub fn get(self, index: u8) -> bool {
        match index & 3 {
            0 => self.z,
            1 => self.f3,
            2 => self.ovr,
            _ => self.c4,
        }
    }

    pub fn name(index: u8) -> &'static str {
        match index & 3 {
            0 => "Z",
            1 => "F3",
            2 => "OVR",
            _ => "C4",
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct MuuCommand {
    /// 12-bit data/address field, stored as octal in the file.
    pub d: u16,
    /// Microinstruction code I3..I0.
    pub i: u8,
    /// Condition selector A1 A0 (00=Z, 01=F3, 10=OVR, 11=C4).
    pub a: u8,
    /// Expected condition polarity: condition is true when flag == u.
    pub u: bool,
    /// In the original table CCE=0 for conditional instructions; CCE=1
    /// makes the instruction unconditional.
    pub cce: bool,
    /// Counter increment / service signal shown by the original UI.
    pub c0: bool,
    /// Register/counter load signal shown by the original UI.
    pub rld: bool,
    /// Output enable, active low in the original signal `^OE`.
    pub oe: bool,
    /// Input condition values displayed in the "Признаки" columns.
    pub flags: Flags,
}

impl Default for MuuCommand {
    fn default() -> Self {
        Self {
            d: 0,
            i: 14, // CONT
            a: 0,
            u: false,
            cce: false,
            c0: true,
            rld: true,
            oe: false,
            flags: Flags::default(),
        }
    }
}

impl MuuCommand {
    pub fn mnemonic(self) -> &'static str {
        mnemonic(self.i)
    }

    pub fn condition(self) -> &'static str {
        Flags::name(self.a)
    }

    pub fn is_conditional(self) -> bool {
        !self.cce && matches!(self.i, 1 | 3 | 5 | 6 | 7 | 10 | 11 | 13 | 15)
    }

    /// `true` when the selected flag equals the expected polarity.
    pub fn condition_met(self, flags: Flags) -> bool {
        self.cce || flags.get(self.a) == self.u
    }
}

impl fmt::Display for MuuCommand {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "{:04o} {} {} {} {} {} {} {} | {} {} {} {}",
            self.d,
            format_args!("{:04b}", self.i),
            format_args!("{:02b}", self.a),
            self.u as u8,
            self.cce as u8,
            self.c0 as u8,
            self.rld as u8,
            self.oe as u8,
            self.flags.z as u8,
            self.flags.f3 as u8,
            self.flags.ovr as u8,
            self.flags.c4 as u8,
        )
    }
}

pub fn mnemonic(code: u8) -> &'static str {
    match code & 0xF {
        0 => "JZ",
        1 => "CJS",
        2 => "JMAP",
        3 => "CJP",
        4 => "PUSH",
        5 => "JSRP",
        6 => "CJV",
        7 => "JRP",
        8 => "RFCT",
        9 => "RPCT",
        10 => "CRTN",
        11 => "CJPP",
        12 => "LDCT",
        13 => "LOOP",
        14 => "CONT",
        15 => "TWB",
        _ => unreachable!(),
    }
}

pub fn mnemonic_description(code: u8) -> &'static str {
    match code & 0xF {
        0 => "переход к нулевому адресу, очистка стека",
        1 => "условный переход к подмикропрограмме",
        2 => "переход по адресу из ПНА",
        3 => "условный переход по адресу из РМК",
        4 => "загрузка стека и условная загрузка РА/СЦ",
        5 => "переход к одной из двух подмикропрограмм",
        6 => "условный переход по векторному адресу",
        7 => "переход по адресу из РА/СЦ или РМК",
        8 => "повтор цикла, если РА/СЦ != 0",
        9 => "повтор адреса из РМК, пока РА/СЦ != 0",
        10 => "условный возврат из подмикропрограммы",
        11 => "условный переход по РМК и выталкивание из стека",
        12 => "загрузка счётчика и продолжение",
        13 => "контроль конца цикла",
        14 => "продолжить",
        15 => "ветвление на три направления",
        _ => unreachable!(),
    }
}

#[derive(Clone, Debug)]
pub struct MuuProgram {
    pub commands: [Option<MuuCommand>; ROWS],
    pub header: String,
    pub legend: String,
    /// One comment per microcommand, exactly like the original `TMKMemo`
    /// comment array (`sub_472664`/`sub_4726BC`).
    pub comments: Vec<String>,
    pub path: Option<std::path::PathBuf>,
    /// Original file renamed to `..._legacy.muu` during one-time migration.
    pub legacy_backup: Option<std::path::PathBuf>,
    pub dirty: bool,
}

impl Default for MuuProgram {
    fn default() -> Self {
        Self {
            commands: [None; ROWS],
            header: DEFAULT_HEADER.to_string(),
            legend: DEFAULT_LEGEND.to_string(),
            comments: vec![String::new(); ROWS],
            path: None,
            legacy_backup: None,
            dirty: false,
        }
    }
}

impl MuuProgram {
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
        let mut program = MuuProgram {
            header,
            legend,
            ..Default::default()
        };

        // The original table is fixed at 64 rows (`TMKMemo` reads exactly that
        // many lines), and only then starts the per-microcommand comment block.
        for _ in 0..ROWS {
            let Some(raw) = lines.next() else { break };
            let line = raw.trim_end_matches('\r');
            // Blank or dotted rows are legal: they mean "not assigned".
            if let Ok(Some((parsed, command))) = parse_row(line) {
                if parsed >= ROWS {
                    bail!("address {parsed:02o} outside 0..{:02o}", ROWS - 1);
                }
                program.commands[parsed] = Some(command);
            }
        }

        // Comments follow the table, one line per microcommand. The original
        // `sub_47270C` writes them up to the last non-empty one and terminates
        // the block with a line containing the single byte 0x01.
        for (addr, raw) in lines.enumerate() {
            if addr >= ROWS {
                break;
            }
            let line = raw.trim_end_matches('\r');
            if line == "\u{1}" {
                break;
            }
            program.comments[addr] = line.to_string();
        }
        Ok(program)
    }

    pub fn comment(&self, addr: usize) -> &str {
        self.comments.get(addr).map(String::as_str).unwrap_or("")
    }

    pub fn comment_mut(&mut self, addr: usize) -> &mut String {
        &mut self.comments[addr]
    }

    pub fn load(path: impl AsRef<std::path::Path>) -> Result<Self> {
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
        if program.count() == 0 && !text.contains("D11-D0") {
            bail!("{} is not a .muu table (invalid UTF-8)", path.display());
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
        // The table itself is ASCII. Keep the header ASCII too: the native app
        // never emits Windows-1251, and the original loader does not use the
        // caption for parsing.
        text.push_str(DEFAULT_HEADER);
        text.push_str("\r\n");
        text.push_str(DEFAULT_LEGEND);
        text.push_str("\r\n");
        for (addr, command) in self.commands.iter().enumerate() {
            match command {
                Some(c) => text.push_str(&format_row(addr, *c)),
                None => text.push_str(&format!(
                    "{addr:02o}:   ....     ....   ..   .  .   .    .    . |.  .   .  ."
                )),
            }
            text.push_str("\r\n");
        }
        // Comment block: every comment from row 0 through the last non-empty
        // one, then the 0x01 terminator. This is exactly what `sub_47270C`
        // writes, including the empty lines before a late comment.
        let last = self.comments.iter().rposition(|c| !c.is_empty());
        match last {
            Some(last) => {
                for line in &self.comments[..=last] {
                    text.push_str(line);
                    text.push_str("\r\n");
                }
            }
            None => text.push_str("\r\n"),
        }
        text.push('\u{1}');
        text.push_str("\r\n");
        text.into_bytes()
    }

    pub fn save(&mut self, path: impl AsRef<std::path::Path>) -> Result<()> {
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

fn parse_row(line: &str) -> Result<Option<(usize, MuuCommand)>> {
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
    let (left, right) = rest.split_once('|').context("missing |")?;
    let lt: Vec<&str> = left.split_whitespace().collect();
    let rt: Vec<&str> = right.split_whitespace().collect();
    if lt.is_empty() {
        return Ok(None);
    }
    if lt.iter().all(|t| t.chars().all(|c| c == '.')) {
        return Ok(None);
    }
    let d = parse_octal(lt.first().copied().unwrap_or("."), 4)?;
    let i = parse_bits(lt.get(1).copied().unwrap_or("."), 4)?;
    let a = parse_bits(lt.get(2).copied().unwrap_or("."), 2)?;
    let bit = |idx: usize| -> bool { lt.get(idx).map(|t| t.trim() == "1").unwrap_or(false) };
    let flag_bit = |idx: usize| -> bool { rt.get(idx).map(|t| t.trim() == "1").unwrap_or(false) };
    Ok(Some((
        addr,
        MuuCommand {
            d,
            i,
            a,
            u: bit(3),
            cce: bit(4),
            c0: bit(5),
            rld: bit(6),
            oe: bit(7),
            flags: Flags {
                z: flag_bit(0),
                f3: flag_bit(1),
                ovr: flag_bit(2),
                c4: flag_bit(3),
            },
        },
    )))
}

fn parse_octal(token: &str, width: usize) -> Result<u16> {
    let token = token.trim();
    if token.chars().all(|c| c == '.') {
        return Ok(0);
    }
    let token = token.trim_start_matches('0');
    let token = if token.is_empty() { "0" } else { token };
    if token.len() > width {
        bail!("octal token too long: {token}");
    }
    Ok(u16::from_str_radix(token, 8)?)
}

fn parse_bits(token: &str, width: usize) -> Result<u8> {
    let token = token.trim();
    if token.chars().all(|c| c == '.') {
        return Ok(0);
    }
    let token = token.trim_start_matches('0');
    let token = if token.is_empty() { "0" } else { token };
    if token.len() > width || !token.chars().all(|c| c == '0' || c == '1') {
        bail!("binary token too wide: {token}");
    }
    Ok(u8::from_str_radix(token, 2)?)
}

pub fn format_row(addr: usize, c: MuuCommand) -> String {
    format!(
        "{addr:02o}:   {d:04o}     {i:04b}   {a:02b}   {u}  {cce}   {c0}    {rld}    {oe} |{z}  {f3}   {ovr}  {c4}",
        d = c.d,
        i = c.i,
        a = c.a,
        u = c.u as u8,
        cce = c.cce as u8,
        c0 = c.c0 as u8,
        rld = c.rld as u8,
        oe = c.oe as u8,
        z = c.flags.z as u8,
        f3 = c.flags.f3 as u8,
        ovr = c.flags.ovr as u8,
        c4 = c.flags.c4 as u8,
    )
}

fn unique_legacy_path(path: &std::path::Path) -> std::path::PathBuf {
    let parent = path.parent().unwrap_or_else(|| std::path::Path::new("."));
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
        0xC0..=0xDF => char::from_u32(0x0410 + (b - 0xC0) as u32).unwrap(),
        0xE0..=0xFF => char::from_u32(0x0430 + (b - 0xE0) as u32).unwrap(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn sample_copy() -> (tempfile::TempDir, std::path::PathBuf) {
        let src =
            std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/legacy.muu");
        let dir = tempfile::tempdir().expect("tempdir");
        let dst = dir.path().join("Деление-УУ.muu");
        std::fs::copy(&src, &dst).expect("copy sample");
        (dir, dst)
    }

    #[test]
    fn parse_sample_migrates_legacy_to_utf8() {
        let (_dir, path) = sample_copy();
        let program = MuuProgram::load(&path).expect("load sample");
        assert_eq!(program.commands[0].unwrap().i, 14);
        assert_eq!(program.commands[0].unwrap().d, 0o0000);
        assert_eq!(program.commands[3].unwrap().i, 3);
        assert_eq!(program.commands[3].unwrap().d, 0o0006);
        assert_eq!(program.commands[3].unwrap().a, 0);
        assert!(program.commands[3].unwrap().u);
        assert_eq!(program.comment(3), "Если Z=1, то переход к МК 06.");
        assert!(program.comment(0).is_empty());
        assert!(program.comment(1).is_empty());
        assert!(program.comment(2).is_empty());
        let backup = program.legacy_backup.as_ref().expect("legacy backup");
        assert!(backup.exists());
        let data = std::fs::read(&path).expect("read migrated");
        assert!(std::str::from_utf8(&data).is_ok(), "file is not UTF-8");
    }

    #[test]
    fn roundtrip_commands() {
        let (_dir, path) = sample_copy();
        let program = MuuProgram::load(path).expect("load sample");
        let bytes = program.to_bytes();
        let again = MuuProgram::parse(&bytes).expect("parse resaved");
        for i in 0..ROWS {
            assert_eq!(program.commands[i], again.commands[i], "row {i:02o}");
        }
        assert_eq!(program.comments, again.comments);
    }

    #[test]
    fn comments_keep_their_row() {
        let mut program = MuuProgram::default();
        program.comments[0].clear();
        program.comments[5] = "пятая".to_string();
        program.comments[63] = "последняя".to_string();
        let bytes = program.to_bytes();
        let again = MuuProgram::parse(&bytes).expect("parse resaved");
        assert!(again.comment(0).is_empty());
        assert_eq!(again.comment(5), "пятая");
        assert_eq!(again.comment(63), "последняя");
        // Rows 6..62 stay empty even though they are written as blank lines.
        assert!(again.comment(6).is_empty());
        assert!(again.comment(62).is_empty());
        assert!(bytes.windows(3).any(|w| w == b"\r\n\x01"));
    }
}
