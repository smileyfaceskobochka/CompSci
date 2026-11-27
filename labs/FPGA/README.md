# FPGA Labs — Quartus II 13.1 on Arch Linux

This repository contains FPGA laboratory work targeting the **miniDiLaB-CIII board with an Altera Cyclone III EP3C5E144C8N FPGA**.

The workflow uses Quartus II 13.1 Web Edition for synthesis and FPGA programming, SystemVerilog for RTL design, and Icarus Verilog for simulation. It is configured for Arch Linux and CachyOS, including workarounds for running this legacy toolchain on a modern Linux system.

## 1. Repository layout

```text
FPGA/
├── .env
├── README.md
├── common/
│   └── constraints/
├── lab1/
│   ├── lab1.qpf
│   ├── lab1.qsf
│   ├── README.md
│   ├── src/
│   ├── sim/
│   ├── scripts/
│   ├── docs/
│   ├── constraints/
│   └── build/
├── lab2/
├── lab3/
└── lab4/
```

Each lab is an independent Quartus project.

| Directory | Purpose |
|---|---|
| `src/` | Synthesizable SystemVerilog RTL |
| `sim/` | Testbenches and simulation-only source files |
| `scripts/` | Build, simulation, and helper scripts |
| `docs/` | Lab notes, diagrams, and supplementary documentation |
| `constraints/` | Board-specific Quartus pin and timing assignments |
| `build/` | Generated simulation and synthesis artifacts |
| `common/` | Shared resources and verified reusable constraints |

Keep generated files out of source control unless they are explicitly needed to reproduce or document a result. Do not commit Quartus installation files or downloaded installers.

## 2. Install Quartus II 13.1 Web Edition

Quartus II 13.1 is a legacy release. Download the original Linux Web Edition archive from the official Intel/Altera download page:

<https://www.altera.com/downloads/fpga-development-tools/quartus-ii-web-edition-design-software-version-13-1-linux>

The archive used for this setup is:

```text
Quartus-web-13.1.0.162-linux.tar
```

Its verified SHA-1 checksum is:

```text
52dc519e7bd061b5e5fdcc537241b0f7983f2558
```

Download the archive using `curl` and verify it before extracting:

```bash
curl -fL '<OFFICIAL_ARCHIVE_URL>' \
    -o Quartus-web-13.1.0.162-linux.tar

sha1sum Quartus-web-13.1.0.162-linux.tar
```

Replace `<OFFICIAL_ARCHIVE_URL>` with the direct archive URL provided by the official download page. The page URL above is not necessarily the archive URL itself.

The checksum must match before proceeding.

### Extract the installer

The installer used in this setup was extracted under `/opt/quartus-installer-13.1`:

```bash
sudo mkdir -p /opt/quartus-installer-13.1
sudo chown "$USER":"$(id -gn)" /opt/quartus-installer-13.1

tar -xf Quartus-web-13.1.0.162-linux.tar \
    -C /opt/quartus-installer-13.1

cd /opt/quartus-installer-13.1
find . -name '*.run' -exec chmod +x {} +
```

### Work around the installer GUI crash

On the tested CachyOS system, starting the normal graphical installer caused a crash inside the X11 library stack. Unsetting `DISPLAY` allowed the text installer to run successfully:

```bash
env -u DISPLAY \
    ./components/QuartusSetupWeb-13.1.0.162.run
```

Follow the installer's prompts. The tested installation used:

```text
Installation directory: ~/altera/13.1
Edition: Web Edition
Architecture: 64-bit
```

Select the Quartus II core, 64-bit support, and the device support required by your board. Cyclone III support is required for the EP3C5E144C8N.

The installation directory used throughout this guide is:

```text
~/altera/13.1/quartus
```

If you install elsewhere, adjust `.env` accordingly.

## 3. Fix missing legacy libraries

### `libpng12.so.0`

The GUI initially failed with:

```text
error while loading shared libraries: libpng12.so.0:
cannot open shared object file: No such file or directory
```

Quartus 13.1 depends on an older version of libpng that is not normally included in a modern Arch installation.

Install a compatible `libpng12` package if available from your configured repositories or trusted package source, and verify that the linker can locate it:

```bash
ldconfig -p | grep libpng12
```

The tested system had these files:

```text
/usr/lib/libpng12.so
/usr/lib/libpng12.so.0
/usr/lib/libpng12.so.0.59.0
```

Do not replace modern system libraries with old Quartus libraries globally.

### Force the 64-bit launcher

The Quartus launcher is a shell script. On the tested system, launching it without an explicit architecture setting failed, while this command worked:

```bash
QUARTUS_64BIT=1 ~/altera/13.1/quartus/bin/quartus
```

The environment file below incorporates this workaround.

### Missing `libjtag_client.so`

Calling the 64-bit JTAG utility directly initially failed:

```text
error while loading shared libraries: libjtag_client.so:
cannot open shared object file: No such file or directory
```

The library is bundled with Quartus:

```text
~/altera/13.1/quartus/linux/libjtag_client.so
~/altera/13.1/quartus/linux64/libjtag_client.so
```

The correct library directories must be provided to Quartus processes through `LD_LIBRARY_PATH`.

**Important:** do not export Quartus's legacy library directories globally. Doing so can break unrelated applications such as VS Code and Electron by causing them to load Quartus's old `libstdc++.so.6`.

## 4. Temporary environment: `.env`

All Quartus-specific environment configuration belongs in the repository-root `.env`. Do not add it to `~/.zshrc`.

Create or update `FPGA/.env`:

```bash
# Quartus II 13.1 — repository-local environment
export QUARTUS_ROOTDIR="$HOME/altera/13.1/quartus"
export QUARTUS_64BIT=1

# Quartus commands receive the legacy library paths only when launched.
quartus_env() {
    env \
        QUARTUS_64BIT=1 \
        LD_LIBRARY_PATH="$QUARTUS_ROOTDIR/linux64:$QUARTUS_ROOTDIR/linux${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}" \
        "$@"
}

# Quartus GUI
quartus() {
    quartus_env "$QUARTUS_ROOTDIR/bin/quartus" "$@"
}

# Quartus command-line shell
quartus_sh() {
    quartus_env "$QUARTUS_ROOTDIR/bin/quartus_sh" "$@"
}

# JTAG detection
jtagconfig() {
    quartus_env "$QUARTUS_ROOTDIR/linux64/jtagconfig" "$@"
}

# FPGA programming utility
quartus_pgm() {
    quartus_env "$QUARTUS_ROOTDIR/linux64/quartus_pgm" "$@"
}
```

The helper functions are designed for Zsh or Bash. They avoid exporting Quartus's old libraries into the general shell environment.

Load the file from the repository root:

```bash
cd labs/FPGA
source .env
```

Verify the setup:

```bash
quartus_sh --version
jtagconfig
```

Expected version output:

```text
Quartus II 64-Bit Shell
Version 13.1.0 Build 162 10/23/2013 SJ Web Edition
```

With the miniDiLaB board connected and in programming mode, the tested system reported:

```text
1) USB-Blaster [3-2]
  020F10DD   EP3C(10|5)/EP4CE(10|6)
```

The exact device description depends on the detected FPGA and Quartus's device database.

### Launch applications

Start the GUI:

```bash
quartus
```

Start VS Code normally:

```bash
code .
```

The `quartus` function scopes the legacy library path to the Quartus process, so VS Code should continue using the system libraries.

The `.env` file is not loaded automatically. Source it in each terminal that needs the toolchain. When the shell closes, its functions and environment disappear.

Do not run Quartus with `sudo` merely to fix JTAG access. Diagnose USB permissions separately if normal user access fails.

## 5. Install the simulation tools

Use the system package manager for the open-source tools:

```bash
sudo pacman -S --needed iverilog gtkwave
```

Check the installed versions:

```bash
iverilog -V
vvp -V
gtkwave --version
```

Icarus Verilog provides a convenient edit–simulate–inspect loop without requiring a Quartus synthesis run for every RTL change.

Quartus II 13.1 supports only a subset of SystemVerilog features. Keep synthesizable modules compatible with the toolchain and verify support for language features before relying on them. Simulation support does not guarantee synthesis support.

## 6. Per-lab workflow

Each lab should contain an independent project:

```text
labN/
├── labN.qpf
├── labN.qsf
├── README.md
├── src/
├── sim/
├── scripts/
├── docs/
├── constraints/
└── build/
```

### Create a project

From the repository root, source `.env` and launch Quartus:

```bash
source .env
quartus
```

Create the project through the New Project Wizard. For the initial board target, select:

```text
Family: Cyclone III
Device: EP3C5E144C8N
```

Set the top-level entity to the intended module, such as `top`.

Keep each lab's project and assignments separate. Use relative paths where practical, and direct generated outputs to the lab's `build/` directory when configuring the project.

### Write RTL

Store synthesizable modules in `src/` using the `.sv` extension:

```text
src/top.sv
src/counter.sv
src/logic_unit.sv
```

Use descriptive module names and make the top-level module explicit. Keep testbench-only constructs out of synthesizable RTL.

### Simulate

Store testbenches in `sim/`. For example, a basic testbench can be compiled with:

```bash
iverilog -g2012 \
    -s tb_top \
    -o build/tb_top.vvp \
    src/top.sv sim/tb_top.sv

vvp build/tb_top.vvp
```

Create `build/` first if it does not exist. Add waveform dumping to the testbench when needed, then inspect the resulting VCD file with:

```bash
gtkwave build/wave.vcd
```

These commands are a baseline example; each lab's `scripts/sim.sh` should define the actual source list and testbench top.

### Synthesize

Run Quartus from the relevant project directory or configure the project script to use explicit paths:

```bash
cd lab1
source ../.env

quartus_sh --flow compile lab1
```

This assumes the project is named `lab1` and contains `lab1.qpf` and `lab1.qsf`. Keep generated Quartus files under `build/` where the project configuration supports it, and document any unavoidable generated files in the lab README.

### Program the board

After a successful compilation, Quartus generates a `.sof` configuration file. Open the Programmer in Quartus, select the USB-Blaster hardware, add the correct `.sof` file, enable **Program/Configure**, and start programming.

Do not assume that programming success proves the pin assignments are correct. The design's physical pin constraints must match the actual miniDiLaB-CIII board.

## 7. Board constraints and pin assignments

The target board is believed to use an Altera Cyclone III EP3C5E144C8N. JTAG detection confirms a supported device family, but it does not establish the complete board peripheral pinout.

Before assigning pins, verify the exact board revision and use a reliable schematic, official board documentation, or the applicable university lab manual.

Store board-specific assignments in each lab's `constraints/` directory. Move assignments into `common/` only when they have been verified and are genuinely reusable.

Never assume that a package pin number from a datasheet is the same thing as an onboard peripheral assignment. Check the FPGA package, board schematic, I/O voltage requirements, and peripheral polarity before programming hardware.

## 8. Recommended progression

A possible four-lab progression is:

1. **Lab 1 — Combinational logic:** Boolean functions, switches, LEDs, and testbenches.
2. **Lab 2 — Sequential logic:** registers, counters, clocking, and reset.
3. **Lab 3 — Finite-state machines:** state transitions and verification.
4. **Lab 4 — Integrated design:** combine previous modules into a larger design.

Adapt this sequence to the actual university assignments.

## 9. Troubleshooting

| Symptom | Action |
|---|---|
| GUI crashes during installation | Retry the installer with `env -u DISPLAY` |
| `libpng12.so.0` missing | Install a compatible `libpng12` package |
| Quartus GUI requires 64-bit mode | Launch through the `.env` `quartus` function |
| `libjtag_client.so` missing | Use the scoped library environment from `.env` |
| `jtagconfig` cannot find the USB-Blaster | Check USB enumeration, board mode, permissions, and library paths |
| VS Code reports missing `CXXABI` or `GLIBCXX` symbols | Remove any globally exported Quartus `LD_LIBRARY_PATH`; scope it to Quartus commands |
| Quartus cannot find the selected FPGA | Verify the installed Cyclone III device support |
| Compilation fails on SystemVerilog syntax | Check the feature against Quartus 13.1's supported synthesis subset |
| The FPGA programs but peripherals behave incorrectly | Verify board pin assignments, polarity, clock, reset, and I/O standards |

## 10. Working principles

- Keep all persistent project configuration in the repository.
- Keep the legacy toolchain environment isolated in `.env`.
- Do not modify system library symlinks to work around Quartus dependencies.
- Do not use `sudo` for routine Quartus commands.
- Simulate RTL before synthesizing it.
- Keep generated artifacts out of source control unless required.
- Verify physical pin assignments before programming the board.
- Record toolchain workarounds and hardware discoveries in the relevant README.

The goal is a reproducible workflow in which each lab can be developed, simulated, synthesized, and programmed independently on a modern Arch-based Linux system.
