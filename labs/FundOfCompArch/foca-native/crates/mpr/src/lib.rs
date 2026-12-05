//! Microprogrammed microprocessor simulator (`mpr.exe`).
//!
//! `format` holds the `.mpr` model (256 microcommands + RAM/PNA/PA) and
//! `ui` the egui front-end. The execution core is the remaining step; see
//! `PROGRESS.md`.

pub mod format;
pub mod ui;

pub use format::{MprCommand, MprProgram, RamCell};

pub const NAME: &str = "Имитатор микропрограммируемого микропроцессора";
