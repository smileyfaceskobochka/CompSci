//! Deterministic model of the VGU device-control unit (`muu.exe`).
//!
//! The model follows the microinstruction table from `help.chm` (pages 615/455)
//! and the field layout of `Деление-УУ.muu`.

use std::collections::BTreeSet;

use crate::format::{Flags, MuuCommand, MuuProgram, ROWS, STACK_LIMIT};

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Snapshot {
    pub pc: u16,
    pub stack: Vec<u16>,
    pub ra_sc: u16,
    pub y: u16,
    pub flags: Flags,
    pub c0: bool,
    pub rld: bool,
    pub oe: bool,
    pub command: Option<MuuCommand>,
    pub step: u64,
}

#[derive(Clone, Debug)]
pub struct TraceEntry {
    pub step: u64,
    pub pc: u16,
    pub command: Option<MuuCommand>,
    pub next_pc: u16,
    pub ra_sc: u16,
    pub stack: Vec<u16>,
    pub y: u16,
}

#[derive(Clone, Debug)]
pub struct MuuMachine {
    pub program: MuuProgram,
    pub pc: u16,
    pub stack: Vec<u16>,
    pub ra_sc: u16,
    pub flags: Flags,
    pub y: u16,
    pub halted: bool,
    pub step_count: u64,
    pub last_error: Option<String>,
    pub trace: Vec<TraceEntry>,
    pub breakpoints: BTreeSet<u16>,
    pub before: Snapshot,
    pub after: Snapshot,
}

impl Default for MuuMachine {
    fn default() -> Self {
        Self::new(MuuProgram::default())
    }
}

impl MuuMachine {
    pub fn new(program: MuuProgram) -> Self {
        let mut machine = Self {
            program,
            pc: 0,
            stack: Vec::new(),
            ra_sc: 0,
            flags: Flags::default(),
            y: 0,
            halted: false,
            step_count: 0,
            last_error: None,
            trace: Vec::new(),
            breakpoints: BTreeSet::new(),
            before: Snapshot::default(),
            after: Snapshot::default(),
        };
        machine.snapshot_before();
        machine
    }

    pub fn load(program: MuuProgram) -> Self {
        Self::new(program)
    }

    pub fn reset(&mut self) {
        self.pc = 0;
        self.stack.clear();
        self.ra_sc = 0;
        self.y = 0;
        self.halted = false;
        self.step_count = 0;
        self.last_error = None;
        self.trace.clear();
        self.snapshot_before();
        self.after = self.before.clone();
    }

    pub fn current(&self) -> Option<MuuCommand> {
        self.program
            .commands
            .get(self.pc as usize)
            .copied()
            .flatten()
    }

    pub fn snapshot_before(&mut self) {
        self.before = Snapshot {
            pc: self.pc,
            stack: self.stack.clone(),
            ra_sc: self.ra_sc,
            y: self.y,
            flags: self.flags,
            c0: self.current().map(|c| c.c0).unwrap_or(false),
            rld: self.current().map(|c| c.rld).unwrap_or(false),
            oe: self.current().map(|c| c.oe).unwrap_or(false),
            command: self.current(),
            step: self.step_count,
        };
    }

    fn take_snapshot(&self) -> Snapshot {
        Snapshot {
            pc: self.pc,
            stack: self.stack.clone(),
            ra_sc: self.ra_sc,
            y: self.y,
            flags: self.flags,
            c0: self.current().map(|c| c.c0).unwrap_or(false),
            rld: self.current().map(|c| c.rld).unwrap_or(false),
            oe: self.current().map(|c| c.oe).unwrap_or(false),
            command: self.current(),
            step: self.step_count,
        }
    }

    fn push(&mut self, value: u16) {
        if self.stack.len() >= STACK_LIMIT {
            self.stack.remove(0);
        }
        self.stack.push(value & 0x0FFF);
    }

    fn pop(&mut self) -> Option<u16> {
        self.stack.pop()
    }

    pub fn step(&mut self) -> Result<StepOutcome, String> {
        self.snapshot_before();
        let outcome = self.step_inner(true)?;
        self.after = self.take_snapshot();
        Ok(outcome)
    }

    /// Execute the current microcommand without automatic transition to the
    /// next one (the original toolbar button «без перехода к следующей»).
    pub fn step_without_transition(&mut self) -> Result<StepOutcome, String> {
        self.snapshot_before();
        let keep_pc = self.pc;
        let outcome = self.step_inner(false)?;
        self.pc = keep_pc;
        self.y = keep_pc;
        self.after = self.take_snapshot();
        Ok(outcome)
    }

    fn step_inner(&mut self, allow_transition: bool) -> Result<StepOutcome, String> {
        if self.halted {
            return Err("выполнение остановлено".into());
        }
        let pc = self.pc;
        if pc as usize >= ROWS {
            self.halted = true;
            return Err(format!("адрес {pc:03X} вне памяти микропрограмм"));
        }
        let command = self
            .current()
            .ok_or_else(|| format!("микрокоманда {pc:02o} не задана"))?;
        let condition = command.condition_met(self.flags);
        let old_pc = self.pc;
        let old_stack = self.stack.clone();
        let old_ra = self.ra_sc;
        let mut next = old_pc.wrapping_add(1) & 0x0FFF;
        let halted = false;

        match command.i & 0xF {
            0 => {
                // JZ
                self.stack.clear();
                next = 0;
            }
            1 => {
                // CJS
                self.push(old_pc.wrapping_add(1));
                if condition {
                    next = command.d & 0x0FFF;
                }
            }
            2 => {
                // JMAP: standalone UU has no PNA table, D is the mapped address.
                next = command.d & 0x0FFF;
            }
            3 => {
                // CJP
                if condition {
                    next = command.d & 0x0FFF;
                }
            }
            4 => {
                // PUSH
                self.push(old_pc.wrapping_add(1));
                if condition {
                    self.ra_sc = command.d & 0x0FFF;
                }
            }
            5 => {
                // JSRP
                self.push(old_pc.wrapping_add(1));
                next = if condition {
                    command.d & 0x0FFF
                } else {
                    self.ra_sc
                };
            }
            6 => {
                // CJV: standalone UU has no PA table, D is the vector address.
                if condition {
                    next = command.d & 0x0FFF;
                }
            }
            7 => {
                // JRP
                next = if condition {
                    command.d & 0x0FFF
                } else {
                    self.ra_sc
                };
            }
            8 => {
                // RFCT
                if self.ra_sc != 0 {
                    next = self.pop().unwrap_or_else(|| old_pc.wrapping_add(1));
                    self.ra_sc = self.ra_sc.wrapping_sub(1) & 0x0FFF;
                } else {
                    self.pop();
                }
            }
            9 => {
                // RPCT
                if self.ra_sc != 0 {
                    next = command.d & 0x0FFF;
                    self.ra_sc = self.ra_sc.wrapping_sub(1) & 0x0FFF;
                }
            }
            10 => {
                // CRTN
                if condition {
                    next = self.pop().unwrap_or_else(|| old_pc.wrapping_add(1));
                }
            }
            11 => {
                // CJPP
                if condition {
                    next = command.d & 0x0FFF;
                    self.pop();
                }
            }
            12 => {
                // LDCT
                self.ra_sc = command.d & 0x0FFF;
            }
            13 => {
                // LOOP
                if condition {
                    self.pop();
                } else {
                    next = self.pop().unwrap_or_else(|| old_pc.wrapping_add(1));
                }
            }
            14 => {
                // CONT
            }
            15 => {
                // TWB
                if self.ra_sc != 0 {
                    if condition {
                        self.pop();
                        self.ra_sc = self.ra_sc.wrapping_sub(1) & 0x0FFF;
                    } else {
                        next = self.pop().unwrap_or_else(|| old_pc.wrapping_add(1));
                        self.ra_sc = self.ra_sc.wrapping_sub(1) & 0x0FFF;
                    }
                } else {
                    next = if condition {
                        old_pc.wrapping_add(1)
                    } else {
                        command.d & 0x0FFF
                    };
                    self.pop();
                }
            }
            _ => unreachable!(),
        }

        // C0=0 keeps the same microcommand (the original SMK holds its address).
        if !command.c0 {
            next = old_pc;
        }

        if next as usize >= ROWS {
            self.halted = true;
            self.last_error = Some(format!(
                "переход на адрес {next:03X} вне памяти микропрограмм"
            ));
        } else {
            self.last_error = None;
        }
        if halted {
            self.halted = true;
        }

        // ^OE is active low: OE=0 drives the address on Y.
        self.y = if command.oe { 0 } else { next & 0x0FFF };
        if allow_transition {
            self.pc = next & 0x0FFF;
        }
        self.step_count += 1;
        self.trace.push(TraceEntry {
            step: self.step_count,
            pc: old_pc,
            command: Some(command),
            next_pc: next & 0x0FFF,
            ra_sc: self.ra_sc,
            stack: self.stack.clone(),
            y: self.y,
        });
        if self.trace.len() > 4096 {
            self.trace.remove(0);
        }
        Ok(StepOutcome {
            pc: old_pc,
            command,
            condition,
            next_pc: next & 0x0FFF,
            ra_before: old_ra,
            ra_after: self.ra_sc,
            stack_before: old_stack,
            stack_after: self.stack.clone(),
            y: self.y,
        })
    }

    /// Run until a breakpoint, an error, or `max_steps`.
    pub fn run_until_break(&mut self, max_steps: usize) -> Result<usize, String> {
        let mut count = 0;
        while count < max_steps {
            if self.breakpoints.contains(&self.pc) && count > 0 {
                break;
            }
            self.step()?;
            count += 1;
            if self.halted {
                break;
            }
        }
        Ok(count)
    }
}

#[derive(Clone, Debug)]
pub struct StepOutcome {
    pub pc: u16,
    pub command: MuuCommand,
    pub condition: bool,
    pub next_pc: u16,
    pub ra_before: u16,
    pub ra_after: u16,
    pub stack_before: Vec<u16>,
    pub stack_after: Vec<u16>,
    pub y: u16,
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::format::MuuCommand;

    fn cmd(d: u16, i: u8, a: u8, u: bool) -> MuuCommand {
        MuuCommand {
            d,
            i,
            a,
            u,
            cce: false,
            c0: true,
            rld: true,
            oe: false,
            flags: Flags::default(),
        }
    }

    #[test]
    fn cont_advances() {
        let mut p = MuuProgram::default();
        p.commands[0] = Some(cmd(0, 14, 0, false));
        p.commands[1] = Some(cmd(0, 14, 0, false));
        let mut m = MuuMachine::new(p);
        m.step().unwrap();
        assert_eq!(m.pc, 1);
    }

    #[test]
    fn cjp_true_takes_d() {
        let mut p = MuuProgram::default();
        p.commands[0] = Some(cmd(0o10, 3, 0, true));
        p.commands[1] = Some(cmd(0, 14, 0, false));
        p.commands[0o10] = Some(cmd(0, 14, 0, false));
        let mut m = MuuMachine::new(p);
        m.flags.z = true;
        m.step().unwrap();
        assert_eq!(m.pc, 0o10);
    }

    #[test]
    fn cjp_false_falls_through() {
        let mut p = MuuProgram::default();
        p.commands[0] = Some(cmd(0o10, 3, 0, true));
        p.commands[1] = Some(cmd(0, 14, 0, false));
        let mut m = MuuMachine::new(p);
        m.flags.z = false;
        m.step().unwrap();
        assert_eq!(m.pc, 1);
    }

    #[test]
    fn ldct_loads_ra_sc() {
        let mut p = MuuProgram::default();
        p.commands[0] = Some(cmd(0o123, 12, 0, false));
        let mut m = MuuMachine::new(p);
        m.step().unwrap();
        assert_eq!(m.ra_sc, 0o123);
        assert_eq!(m.pc, 1);
    }

    #[test]
    fn rfct_loops_and_decrements() {
        let mut p = MuuProgram::default();
        p.commands[0] = Some(cmd(0, 4, 0, true)); // PUSH, load RA/SC=0 (no)
        p.commands[1] = Some(cmd(0o200, 12, 0, false)); // LDCT 128? not used
        p.commands[2] = Some(cmd(0, 14, 0, false));
        p.commands[3] = Some(cmd(0, 8, 0, false)); // RFCT
        let mut m = MuuMachine::new(p);
        m.ra_sc = 2;
        m.stack.push(2);
        m.pc = 3;
        m.step().unwrap();
        assert_eq!(m.ra_sc, 1);
        assert_eq!(m.pc, 2);
    }

    #[test]
    fn sample_z1_path() {
        let src =
            std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/fixtures/legacy.muu");
        let dir = tempfile::tempdir().expect("tempdir");
        let path = dir.path().join("Деление-УУ.muu");
        std::fs::copy(&src, &path).expect("copy sample");
        let program = MuuProgram::load(path).expect("load sample");
        let mut m = MuuMachine::new(program);
        m.flags.z = true;
        for expected in [1u16, 2, 3, 6, 7, 0] {
            m.step().unwrap();
            assert_eq!(m.pc, expected);
        }
        assert!(m.stack.is_empty());
    }

    #[test]
    fn cjs_pushes_and_jumps() {
        let mut p = MuuProgram::default();
        p.commands[0] = Some(cmd(0o10, 1, 0, true));
        p.commands[0o10] = Some(cmd(0, 14, 0, false));
        let mut m = MuuMachine::new(p);
        m.flags.z = true;
        m.step().unwrap();
        assert_eq!(m.pc, 0o10);
        assert_eq!(m.stack, vec![1]);
    }

    #[test]
    fn cjs_false_still_pushes() {
        let mut p = MuuProgram::default();
        p.commands[0] = Some(cmd(0o10, 1, 0, true));
        let mut m = MuuMachine::new(p);
        m.flags.z = false;
        m.step().unwrap();
        assert_eq!(m.pc, 1);
        assert_eq!(m.stack, vec![1]);
    }

    #[test]
    fn jmap_uses_d() {
        let mut p = MuuProgram::default();
        p.commands[0] = Some(cmd(0o12, 2, 0, false));
        let mut m = MuuMachine::new(p);
        m.step().unwrap();
        assert_eq!(m.pc, 0o12);
    }

    #[test]
    fn push_loads_ra_when_true() {
        let mut p = MuuProgram::default();
        p.commands[0] = Some(cmd(0o34, 4, 0, true));
        let mut m = MuuMachine::new(p);
        m.flags.z = true;
        m.step().unwrap();
        assert_eq!(m.ra_sc, 0o34);
        assert_eq!(m.pc, 1);
        assert_eq!(m.stack, vec![1]);
    }

    #[test]
    fn jsrp_false_uses_ra() {
        let mut p = MuuProgram::default();
        p.commands[0] = Some(cmd(0o30, 5, 0, true));
        let mut m = MuuMachine::new(p);
        m.ra_sc = 0o20;
        m.flags.z = false;
        m.step().unwrap();
        assert_eq!(m.pc, 0o20);
        assert_eq!(m.stack, vec![1]);
    }

    #[test]
    fn cjv_true_uses_d() {
        let mut p = MuuProgram::default();
        p.commands[0] = Some(cmd(0o14, 6, 0, true));
        let mut m = MuuMachine::new(p);
        m.flags.z = true;
        m.step().unwrap();
        assert_eq!(m.pc, 0o14);
    }

    #[test]
    fn jrp_false_uses_ra() {
        let mut p = MuuProgram::default();
        p.commands[0] = Some(cmd(0o14, 7, 0, true));
        let mut m = MuuMachine::new(p);
        m.ra_sc = 0o22;
        m.flags.z = false;
        m.step().unwrap();
        assert_eq!(m.pc, 0o22);
    }

    #[test]
    fn rpct_repeats_and_decrements() {
        let mut p = MuuProgram::default();
        p.commands[0] = Some(cmd(0o10, 9, 0, false));
        let mut m = MuuMachine::new(p);
        m.ra_sc = 2;
        m.step().unwrap();
        assert_eq!(m.pc, 0o10);
        assert_eq!(m.ra_sc, 1);
    }

    #[test]
    fn crtn_pops_when_true() {
        let mut p = MuuProgram::default();
        p.commands[0] = Some(cmd(0, 10, 0, true));
        let mut m = MuuMachine::new(p);
        m.flags.z = true;
        m.stack.push(0o5);
        m.step().unwrap();
        assert_eq!(m.pc, 0o5);
        assert!(m.stack.is_empty());
    }

    #[test]
    fn cjpp_jumps_and_pops_when_true() {
        let mut p = MuuProgram::default();
        p.commands[0] = Some(cmd(0o11, 11, 0, true));
        let mut m = MuuMachine::new(p);
        m.flags.z = true;
        m.stack.push(0o3);
        m.step().unwrap();
        assert_eq!(m.pc, 0o11);
        assert!(m.stack.is_empty());
    }

    #[test]
    fn loop_true_falls_through_and_pops() {
        let mut p = MuuProgram::default();
        p.commands[0] = Some(cmd(0, 13, 0, true));
        let mut m = MuuMachine::new(p);
        m.flags.z = true;
        m.stack.push(0o4);
        m.step().unwrap();
        assert_eq!(m.pc, 1);
        assert!(m.stack.is_empty());
    }

    #[test]
    fn loop_false_jumps_to_stack() {
        let mut p = MuuProgram::default();
        p.commands[0] = Some(cmd(0, 13, 0, true));
        let mut m = MuuMachine::new(p);
        m.flags.z = false;
        m.stack.push(0o4);
        m.step().unwrap();
        assert_eq!(m.pc, 0o4);
        assert!(m.stack.is_empty());
    }

    #[test]
    fn twb_counter_nonzero_true_continues() {
        let mut p = MuuProgram::default();
        p.commands[0] = Some(cmd(0o7, 15, 0, true));
        let mut m = MuuMachine::new(p);
        m.ra_sc = 2;
        m.flags.z = true;
        m.stack.push(0o3);
        m.step().unwrap();
        assert_eq!(m.pc, 1);
        assert_eq!(m.ra_sc, 1);
        assert!(m.stack.is_empty());
    }

    #[test]
    fn twb_counter_zero_false_uses_d() {
        let mut p = MuuProgram::default();
        p.commands[0] = Some(cmd(0o7, 15, 0, true));
        let mut m = MuuMachine::new(p);
        m.ra_sc = 0;
        m.flags.z = false;
        m.stack.push(0o3);
        m.step().unwrap();
        assert_eq!(m.pc, 0o7);
        assert!(m.stack.is_empty());
    }

    #[test]
    fn c0_zero_holds_pc() {
        let mut p = MuuProgram::default();
        let mut c = cmd(0, 14, 0, false);
        c.c0 = false;
        p.commands[0] = Some(c);
        let mut m = MuuMachine::new(p);
        m.step().unwrap();
        assert_eq!(m.pc, 0);
    }

    #[test]
    fn cce_one_is_unconditional() {
        let mut p = MuuProgram::default();
        let mut c = cmd(0o11, 3, 0, false);
        c.cce = true;
        p.commands[0] = Some(c);
        let mut m = MuuMachine::new(p);
        m.flags.z = false;
        m.step().unwrap();
        assert_eq!(m.pc, 0o11);
    }

    #[test]
    fn oe_disables_y() {
        let mut p = MuuProgram::default();
        let mut c = cmd(0, 14, 0, false);
        c.oe = true;
        p.commands[0] = Some(c);
        let mut m = MuuMachine::new(p);
        m.step().unwrap();
        assert_eq!(m.y, 0);
    }

    #[test]
    fn step_without_transition_keeps_pc() {
        let mut p = MuuProgram::default();
        p.commands[0] = Some(cmd(0, 14, 0, false));
        p.commands[1] = Some(cmd(0, 14, 0, false));
        let mut m = MuuMachine::new(p);
        m.step_without_transition().unwrap();
        assert_eq!(m.pc, 0);
        assert_eq!(m.step_count, 1);
    }

    #[test]
    fn jz_clears_stack() {
        let mut p = MuuProgram::default();
        p.commands[5] = Some(cmd(0, 0, 0, false));
        let mut m = MuuMachine::new(p);
        m.pc = 5;
        m.stack.push(3);
        m.step().unwrap();
        assert_eq!(m.pc, 0);
        assert!(m.stack.is_empty());
    }
}
