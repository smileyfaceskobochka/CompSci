# FPGA Lab2+Lab3 Rebuild and Flash Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Rebuild lr2 and lr3 from current sources in Quartus II 13.1 and JTAG-program each freshly built `.sof` to the miniDiLaB-CIII board (lab2 first, then lab3), with programmer-log evidence.

**Architecture:** No code changes. Each lab is an independent Quartus project under `labs/FPGA/labN/fpga/`; the plan runs the repo's `.env` toolchain wrappers in sequence, gated on live hardware detection, and treats compile/programmer logs as the test oracle for each step.

**Tech Stack:** Quartus II 13.1 Web Edition (`quartus_sh`, `quartus_pgm`, `jtagconfig`) via `labs/FPGA/.env`; Altera Cyclone III EP3C5E144C8N; USB-Blaster JTAG cable; zsh on Arch/CachyOS.

**Spec:** `docs/superpowers/specs/2026-12-15-fpga-lab2-lab3-flash-design.md`

## Global Constraints

- Toolchain only through `labs/FPGA/.env` wrappers (`source ../.env` from each `fpga/` dir); never export Quartus legacy `LD_LIBRARY_PATH` globally, never run Quartus with `sudo`.
- Target device verbatim: family `Cyclone III`, device `EP3C5E144C8` (from both `.qsf` files).
- Volatile JTAG programming only (`-m JTAG -o p;<sof>`); no `.jic`/EPCS permanent flash.
- No RTL, `.qsf`, or pin-assignment changes; no edits to lab reports in this plan.
- Detection gate: if `jtagconfig` does not show the EP3C device, stop — do not program blind.
- Pass criterion per compile/program: exit code 0 and log shows 0 errors (warnings allowed; lab3's known TimeQuest unconstrained-timing warning is not a failure).

## Review Focus

- Board not enumerated at all (unplugged, unpowered, bad cable/port) → expect a hard stop with troubleshooting, never a blind `quartus_pgm` attempt; pinned in Task 1.
- USB-Blaster cable name/index differs from lab1's `USB-Blaster [3-2]` → expect the `-c` argument to be taken from live `jtagconfig` output, not hardcoded; pinned in Tasks 1 and 3.
- Compile fails but a stale `.sof` from 2026-12-05 still exists → expect the step to FAIL on the compile log/timestamp, and no programming of the stale file; pinned in Tasks 2 and 4.
- Wrong device identity (e.g. a different JTAG ID than `020F10DD`) → expect a stop and report, not programming an unknown board; pinned in Task 1.
- Programming lab3 silently replaces lab2 (single volatile SRAM config) → expect the final report to state lab3 is the resident design and lab2 was verified earlier in the sequence; pinned in Task 5.

---

### Task 1: Detect board and cable

**Files:**
- Read: `labs/FPGA/lab1/build/program.log` (lab1 precedent: cable `USB-Blaster [3-2]`, JTAG ID `0x020F10DD`)
- Read: `labs/FPGA/.env`

**Interfaces:**
- Consumes: user has plugged in and powered the miniDiLaB-CIII + USB-Blaster.
- Produces: exact cable string for `quartus_pgm -c` in Tasks 3 and 5 (e.g. `USB-Blaster [3-2]`), plus confirmed JTAG ID `020F10DD`.

- [ ] **Step 1: Confirm USB enumeration**

Run: `lsusb`
Expected: a line with `09fb:6001` (or `6002`/`6003`) — Altera USB-Blaster. If absent, stop and troubleshoot cable/power/port/hub with the user.

- [ ] **Step 2: Confirm JTAG chain via wrapper**

Run from repo root: `source labs/FPGA/.env && timeout 15 jtagconfig`
Expected: exit 0, output lists the cable and `020F10DD EP3C(10|5)/EP4CE(10|6)`. `No JTAG hardware available` (exit 4) = gate fails, stop. Record the exact cable string verbatim for Tasks 3/5.

### Task 2: Rebuild lab2

**Files:**
- Modify (generated): `labs/FPGA/lab2/fpga/output_files/lr2.sof` (regenerated; `output_files/` is gitignored for lab2)
- Read: `labs/FPGA/lab2/fpga/lr2.qsf`, `labs/FPGA/lab2/docs/build.log` (previous good build: 0 errors, 224 LE)

**Interfaces:**
- Consumes: Task 1 cable string (not needed to compile, but board gate must have passed first).
- Produces: fresh `lr2.sof` whose timestamp is newer than the start of this task.

- [ ] **Step 1: Compile lr2**

Run: `cd labs/FPGA/lab2/fpga && source ../../.env && quartus_sh --flow compile lr2`
Expected: exit 0; log ends with `Quartus II 64-Bit Analyzer was unsuccessful` absent and summary `0 errors` (warnings permitted). Save full output to the build log location below.

- [ ] **Step 2: Verify fresh artifact**

Run: `stat -c '%y %s' labs/FPGA/lab2/fpga/output_files/lr2.sof && grep -i 'error' labs/FPGA/lab2/fpga/output_files/lr2.flow.rpt | head`
Expected: timestamp = today/now (not 2026-12-05); flow summary shows 0 errors. If compile failed, FAIL this task — do not fall back to the stale `.sof`.

### Task 3: Program lab2 to the board

**Files:**
- Test/log: `labs/FPGA/lab2/build/program.log` (create)

**Interfaces:**
- Consumes: fresh `lr2.sof` from Task 2; cable string from Task 1.
- Produces: lab2 resident on the FPGA; programmer log with checksum for `EP3C5E144@1`.

- [ ] **Step 1: Program via JTAG (lab1 command shape)**

Run: `cd labs/FPGA/lab2/fpga && source ../../.env && quartus_pgm -c "<cable from Task 1>" -m JTAG -o "p;$PWD/output_files/lr2.sof" 2>&1 | tee ../build/program.log`
(Separator form `p;<path>` is the lab1-proven form from `lab1/build/program.log`; quote the `-o` argument so zsh does not split on `;`.)
Expected: log shows `Using programming cable "<cable>"`, `Device 1 contains JTAG ID code 0x020F10DD`, `Configuration succeeded`, and `Quartus II 64-Bit Programmer was successful. 0 errors, 0 warnings`.

- [ ] **Step 2: Assert evidence**

Check the saved log contains `Configuration succeeded` and `0 errors`. Any programmer error = task FAIL; report the log verbatim to the user (do not retry blindly more than once).

### Task 4: Rebuild lab3

**Files:**
- Modify (generated): `labs/FPGA/lab3/fpga/output_files/lr3.sof` (regenerated)
- Read: `labs/FPGA/lab3/fpga/lr3.qsf`, `labs/FPGA/lab3/docs/build.log` (previous good build: 0 errors, 257 LE)

**Interfaces:**
- Consumes: lab2 programmed and verified in Task 3.
- Produces: fresh `lr3.sof` with today's timestamp.

- [ ] **Step 1: Compile lr3**

Run: `cd labs/FPGA/lab3/fpga && source ../../.env && quartus_sh --flow compile lr3`
Expected: exit 0, `0 errors` in flow summary. Nine known warnings (incl. TimeQuest unconstrained timing — no `.sdc`) are acceptable and must not be treated as failure; equally, timing closure must not be claimed from this build.

- [ ] **Step 2: Verify fresh artifact**

Run: `stat -c '%y %s' labs/FPGA/lab3/fpga/output_files/lr3.sof`
Expected: timestamp = today/now (not 2026-12-05). Compile failure = FAIL; never program the stale `.sof`.

### Task 5: Program lab3 and report

**Files:**
- Test/log: `labs/FPGA/lab3/build/program.log` (create)

**Interfaces:**
- Consumes: fresh `lr3.sof` from Task 4; cable string from Task 1.
- Produces: lab3 resident on the FPGA (replacing lab2's volatile config); final evidence summary for the user.

- [ ] **Step 1: Program via JTAG**

Run: `cd labs/FPGA/lab3/fpga && source ../../.env && quartus_pgm -c "<cable from Task 1>" -m JTAG -o "p;$PWD/output_files/lr3.sof" 2>&1 | tee ../build/program.log`
Expected: same success lines as Task 3 (`0x020F10DD`, `Configuration succeeded`, `0 errors`).

- [ ] **Step 2: Final report to user**

Report, with log excerpts: compile results (LE counts if in summaries), each `.sof` checksum/timestamp, cable name, JTAG ID, and the explicit statement that lab3 is now the resident (volatile) design while lab2 was verified immediately before it. Note follow-up (not done here): updating each lab README's "on-board check pending" status and the jumpers (а)→(б) re-check described in lab2's README.
