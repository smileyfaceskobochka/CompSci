//! Deterministic model of the operational unit (`mou.exe`).
//!
//! The arithmetic, source selection, shifter and write-back rules are a direct
//! transcription of `Model` (0x480E88). Field indices come from the
//! `sub_473500` calls inside `Model`; see `format.rs` for the textual layout.

use std::collections::BTreeSet;

use crate::format::{MouCommand, MouProgram, REGS, ROWS};

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct MouFlags {
    /// `C8`: carry out / borrow.
    pub c8: bool,
    /// `OVR`: signed overflow.
    pub ovr: bool,
    /// `F7`: sign bit of the result.
    pub f7: bool,
    /// `Z`: result is zero.
    pub z: bool,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct ShiftSignals {
    /// `None` means the original displays `Z` (undefined) for this bit.
    pub pr0: Option<bool>,
    pub pr7: Option<bool>,
    pub pq0: Option<bool>,
    pub pq7: Option<bool>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Snapshot {
    pub regs: [u8; REGS],
    pub q: u8,
    pub bus_d: u8,
    pub bus_y: u8,
    /// Bus Y is `ZZZZZZZZ` because `^OE` is high.
    pub y_z: bool,
    pub flags: MouFlags,
    pub shift: ShiftSignals,
    /// `false` before the first execution: buses/flags are shown as dots.
    pub valid: bool,
}

impl Default for Snapshot {
    fn default() -> Self {
        Self {
            regs: [0; REGS],
            q: 0,
            bus_d: 0,
            bus_y: 0,
            y_z: false,
            flags: MouFlags::default(),
            shift: ShiftSignals::default(),
            valid: false,
        }
    }
}

#[derive(Clone, Debug)]
pub struct TraceEntry {
    pub step: u64,
    pub line: usize,
    pub command: Option<MouCommand>,
    pub next_line: usize,
    pub before: Snapshot,
    pub after: Snapshot,
}

#[derive(Clone, Debug)]
pub struct MouMachine {
    pub program: MouProgram,
    pub line: usize,
    pub regs: [u8; REGS],
    pub q: u8,
    pub bus_d: u8,
    pub bus_y: u8,
    pub y_z: bool,
    pub flags: MouFlags,
    pub shift: ShiftSignals,
    pub before: Snapshot,
    pub after: Snapshot,
    pub step: u64,
    pub trace: Vec<TraceEntry>,
    pub breakpoints: BTreeSet<usize>,
}

impl Default for MouMachine {
    fn default() -> Self {
        Self::from_program(MouProgram::default())
    }
}

impl MouMachine {
    pub fn from_program(program: MouProgram) -> Self {
        let regs = program.registers;
        let mut machine = Self {
            program,
            line: 0,
            regs,
            q: 0,
            bus_d: 0,
            bus_y: 0,
            y_z: false,
            flags: MouFlags::default(),
            shift: ShiftSignals::default(),
            before: Snapshot::default(),
            after: Snapshot::default(),
            step: 0,
            trace: Vec::new(),
            breakpoints: BTreeSet::new(),
        };
        machine.refresh_snapshots();
        machine
    }

    pub fn load(program: MouProgram) -> Self {
        Self::from_program(program)
    }

    pub fn current(&self) -> Option<MouCommand> {
        self.program.commands[self.line]
    }

    pub fn refresh_snapshots(&mut self) {
        self.before = self.snapshot();
        self.after = self.snapshot();
    }

    pub fn snapshot(&self) -> Snapshot {
        Snapshot {
            regs: self.regs,
            q: self.q,
            bus_d: self.bus_d,
            bus_y: self.bus_y,
            y_z: self.y_z,
            flags: self.flags,
            shift: self.shift,
            valid: self.step > 0,
        }
    }

    /// Execute the current microcommand and advance to the next one.
    pub fn step(&mut self) {
        let line = self.line;
        let command = self.program.commands[line];
        self.before = self.snapshot();
        if let Some(command) = command {
            self.execute(command);
        }
        self.step += 1;
        self.line = (line + 1) % ROWS;
        self.after = self.snapshot();
        self.push_trace(line, command);
    }

    /// Execute the current microcommand without moving to the next one.
    pub fn step_without_transition(&mut self) {
        let line = self.line;
        let command = self.program.commands[line];
        self.before = self.snapshot();
        if let Some(command) = command {
            self.execute(command);
        }
        self.step += 1;
        self.after = self.snapshot();
        self.push_trace(line, command);
    }

    fn push_trace(&mut self, line: usize, command: Option<MouCommand>) {
        self.trace.push(TraceEntry {
            step: self.step,
            line,
            command,
            next_line: self.line,
            before: self.before,
            after: self.after,
        });
        if self.trace.len() > 2000 {
            self.trace.drain(..500);
        }
    }

    pub fn reset(&mut self) {
        self.line = 0;
        self.regs = self.program.registers;
        self.q = 0;
        self.bus_d = 0;
        self.bus_y = 0;
        self.y_z = false;
        self.flags = MouFlags::default();
        self.shift = ShiftSignals::default();
        self.step = 0;
        self.trace.clear();
        self.refresh_snapshots();
    }

    fn execute(&mut self, cmd: MouCommand) {
        let a = (cmd.a & 0xF) as usize;
        let b = (cmd.b & 0xF) as usize;
        let r_a = self.regs[a];
        let r_b = self.regs[b];
        let q_in = self.q;
        let d = cmd.d;

        // `I2-I0`: the pair is packed as {high, low}, exactly like `v108`.
        let (hi, lo) = match cmd.src & 7 {
            0 => (r_a, q_in),
            1 => (r_a, r_b),
            2 => (0, q_in),
            3 => (0, r_b),
            4 => (0, r_a),
            5 => (d, r_a),
            6 => (d, q_in),
            _ => (d, 0),
        };
        self.bus_d = d;

        let mut carry = false;
        let mut overflow = false;
        let result = match cmd.alu & 7 {
            0 => {
                let c = u8::from(cmd.c0);
                let sum_hi = hi.wrapping_add(c);
                carry = hi.checked_add(c).is_none() || lo.checked_add(sum_hi).is_none();
                overflow = signed_overflow_add(hi, c) | signed_overflow_add(lo, sum_hi);
                lo.wrapping_add(sum_hi)
            }
            1 => {
                let borrow = u8::from(!cmd.c0);
                let sub = hi.wrapping_add(borrow);
                carry = lo < sub;
                overflow = signed_overflow_sub(lo, sub);
                lo.wrapping_sub(sub)
            }
            2 => {
                let borrow = u8::from(!cmd.c0);
                let sub = lo.wrapping_add(borrow);
                carry = hi < sub;
                overflow = signed_overflow_sub(hi, sub);
                hi.wrapping_sub(sub)
            }
            3 => lo | hi,
            4 => lo & hi,
            5 => lo & !hi,
            6 => lo ^ hi,
            _ => !(lo ^ hi),
        };

        self.flags.c8 = carry;
        self.flags.ovr = overflow;
        self.flags.f7 = (result >> 7) & 1 == 1;
        self.flags.z = result == 0;

        // Bus Y is sampled *before* the shifter, exactly like `Model`.
        if cmd.oe {
            self.y_z = true;
            self.bus_y = 0;
        } else {
            self.y_z = false;
            self.bus_y = if (cmd.shift & 7) == 2 {
                self.regs[a]
            } else {
                result
            };
        }

        let (shifted, shifted_q, signals) = run_shifter(result, q_in, cmd, carry);
        self.shift = signals;

        match cmd.shift & 7 {
            0 => self.q = shifted,
            1 => {}
            2 | 3 => {
                self.regs[b] = shifted;
                self.program.reg_enabled[b] = true;
            }
            4 | 6 => {
                self.regs[b] = shifted;
                self.program.reg_enabled[b] = true;
                self.q = shifted_q;
            }
            5 | 7 => {
                self.regs[b] = shifted;
                self.program.reg_enabled[b] = true;
            }
            _ => {}
        }
    }
}

fn signed_overflow_add(a: u8, b: u8) -> bool {
    let sum = a as i8 as i16 + b as i8 as i16;
    !(-128..=127).contains(&sum)
}

fn signed_overflow_sub(a: u8, b: u8) -> bool {
    let diff = a as i8 as i16 - b as i8 as i16;
    !(-128..=127).contains(&diff)
}

fn run_shifter(result: u8, q_in: u8, cmd: MouCommand, carry_in: bool) -> (u8, u8, ShiftSignals) {
    let mode = cmd.shift & 7;
    let sc = cmd.sc & 3;
    let mut res = result;
    let mut q = q_in;
    let mut signals = ShiftSignals::default();

    if mode < 4 {
        // The original leaves all four shift bits as `Z` in these modes.
        return (res, q, signals);
    }

    if mode == 4 || mode == 5 {
        signals.pq0 = Some(q & 1 == 1);
        signals.pr0 = Some(res & 1 == 1);
        match sc {
            0 => {
                res >>= 1;
                q >>= 1;
            }
            1 => {
                let next_carry = res & 1 == 1;
                res = (res >> 1) | (u8::from(carry_in) << 7);
                q = (q >> 1) | (u8::from(next_carry) << 7);
            }
            2 => {
                let pair = (((res as u16) << 8) | q as u16).rotate_right(1);
                res = (pair >> 8) as u8;
                q = pair as u8;
            }
            _ => {
                let pair = (((res as u16) << 8) | q as u16) as i16;
                let pair = (pair >> 1) as u16;
                res = (pair >> 8) as u8;
                q = pair as u8;
            }
        }
        signals.pq7 = Some(q & 0x80 != 0);
        signals.pr7 = Some(res & 0x80 != 0);
    } else {
        signals.pq7 = Some(q & 0x80 != 0);
        signals.pr7 = Some(res & 0x80 != 0);
        match sc {
            0 => {
                res <<= 1;
                q <<= 1;
            }
            1 => {
                let next_carry = res & 0x80 != 0;
                res = (res << 1) | u8::from(carry_in);
                q = (q << 1) | u8::from(next_carry);
            }
            2 => {
                let pair = (((res as u16) << 8) | q as u16).rotate_left(1);
                res = (pair >> 8) as u8;
                q = pair as u8;
            }
            _ => {
                let mut pair = ((res as u16) << 8) | q as u16;
                pair <<= 1;
                res = (pair >> 8) as u8;
                q = pair as u8;
            }
        }
        signals.pq0 = Some(q & 1 == 1);
        signals.pr0 = Some(res & 1 == 1);
    }
    (res, q, signals)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn command() -> MouCommand {
        MouCommand {
            shift: 2,
            alu: 0,
            src: 3,
            d: 0,
            a: 0,
            b: 8,
            c0: false,
            oe: true,
            sc: 0,
        }
    }

    fn machine(programs: &[(usize, MouCommand)]) -> MouMachine {
        let mut program = MouProgram::default();
        for (addr, cmd) in programs {
            program.commands[*addr] = Some(*cmd);
        }
        MouMachine::from_program(program)
    }

    #[test]
    fn row0_writes_zero_and_sets_z() {
        // 00: R8 := 0 (src 3 = {0, R[B]}, ALU 4 = AND, shift 3 = R[B]).
        let cmd = MouCommand {
            shift: 3,
            alu: 4,
            src: 3,
            d: 0,
            a: 0,
            b: 8,
            c0: false,
            oe: true,
            sc: 0,
        };
        let mut m = machine(&[(0, cmd)]);
        m.step();
        assert_eq!(m.regs[8], 0);
        assert!(m.flags.z);
        assert!(!m.flags.c8);
        assert_eq!(m.line, 1);
    }

    #[test]
    fn add_with_carry_and_overflow() {
        let cmd = MouCommand {
            shift: 2,
            alu: 0,
            src: 1,
            d: 0,
            a: 0,
            b: 1,
            c0: true,
            oe: false,
            sc: 0,
        };
        let mut m = machine(&[(0, cmd)]);
        m.regs[0] = 0x7F;
        m.regs[1] = 0x01;
        m.step();
        // 0x01 + 0x7F + 1 = 0x81, signed overflow.
        assert_eq!(m.regs[1], 0x81);
        assert!(m.flags.ovr);
        assert!(m.flags.f7);
        assert!(!m.flags.z);
    }

    #[test]
    fn subtract_borrow_sets_c8() {
        let cmd = MouCommand {
            shift: 3,
            alu: 1,
            src: 1,
            d: 0,
            a: 0,
            b: 1,
            c0: false,
            oe: true,
            sc: 0,
        };
        let mut m = machine(&[(0, cmd)]);
        m.regs[0] = 0x02;
        m.regs[1] = 0x05;
        m.step();
        // low - high - borrow = 0x05 - 0x02 - 1 = 2.
        assert_eq!(m.regs[1], 2);
        assert!(!m.flags.c8);
    }

    #[test]
    fn oe_high_disables_bus_y() {
        let cmd = MouCommand {
            shift: 2,
            alu: 3,
            src: 3,
            d: 0xAA,
            a: 0,
            b: 0,
            c0: false,
            oe: true,
            sc: 0,
        };
        let mut m = machine(&[(0, cmd)]);
        m.step();
        assert!(m.y_z);
    }

    #[test]
    fn logical_shift_right_moves_q_into_pr_bits() {
        let cmd = MouCommand {
            shift: 4,
            alu: 3,
            src: 4,
            d: 0,
            a: 0,
            b: 0,
            c0: false,
            oe: false,
            sc: 0,
        };
        let mut m = machine(&[(0, cmd)]);
        m.regs[0] = 0b1010_0100;
        m.q = 0b0000_0011;
        m.step();
        // R[A] is the low operand, 0 the high operand; OR keeps it.
        assert_eq!(m.q, 0b0000_0001);
        assert_eq!(m.shift.pq0, Some(true));
    }

    #[test]
    fn src_names_cover_all_selectors() {
        for i in 0..8 {
            assert!(
                !MouCommand {
                    src: i,
                    ..command()
                }
                .src_text()
                .is_empty()
            );
        }
    }

    #[test]
    fn reset_restores_initial_registers() {
        let mut program = MouProgram::default();
        program.registers[3] = 0x42;
        let mut m = MouMachine::from_program(program);
        m.regs[3] = 0x99;
        m.step();
        m.reset();
        assert_eq!(m.regs[3], 0x42);
        assert_eq!(m.line, 0);
        assert!(m.trace.is_empty());
    }

    #[test]
    fn sample_division_sequence() {
        let data = std::fs::read("tests/fixtures/sample.mou").expect("fixture");
        let program = MouProgram::parse(&data).expect("parse");
        let mut m = MouMachine::from_program(program);

        m.step(); // 00: R8 := 0
        assert_eq!(m.regs[8], 0);
        assert!(m.flags.z);

        m.step(); // 01: R9 := 0
        assert_eq!(m.regs[9], 0);

        m.step(); // 02: R0 := 7
        assert_eq!(m.regs[0], 7);

        m.step(); // 03: Q := 6
        assert_eq!(m.q, 6);

        m.step(); // 04: R0 := R0 - Q = 1
        assert_eq!(m.regs[0], 1);
        assert!(!m.flags.z);

        m.step(); // 05: R8 := R8 + 1
        assert_eq!(m.regs[8], 1);

        m.step(); // 06: R9 := 11111111
        assert_eq!(m.regs[9], 0xFF);
        assert!(m.flags.f7);
        assert_eq!(m.line, 7);
    }
}
