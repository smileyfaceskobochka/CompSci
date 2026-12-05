//! Operational-unit simulator (`mou.exe`).
//!
//! `format` holds the `.mou` text-file model, `sim` the deterministic ALU /
//! register / shifter model, and `ui` the egui front-end.

pub mod format;
pub mod sim;
pub mod ui;

pub use format::{MouCommand, MouProgram};
pub use sim::{MouFlags, MouMachine, ShiftSignals, Snapshot, TraceEntry};

pub const NAME: &str = "Имитатор операционного устройства";
