//! egui window for the device-control unit simulator.

use std::time::{Duration, Instant};

use eframe::egui;
use egui::{Align, Color32, FontData, FontDefinitions, FontFamily, RichText};

use crate::format::{MuuCommand, MuuProgram, ROWS, mnemonic, mnemonic_description};

// Google Material Design Icons (Apache-2.0), codepoints from
// `assets/MaterialIcons-Regular.codepoints`.
const ICON_OPEN: char = '\u{e2c8}';
const ICON_SAVE: char = '\u{e161}';
const ICON_COPY: char = '\u{e14d}';
const ICON_PASTE: char = '\u{e14f}';
const ICON_CUT: char = '\u{e14e}';
const ICON_CLEAR: char = '\u{e14c}';
const ICON_PLAY: char = '\u{e037}';
const ICON_PAUSE: char = '\u{e034}';
const ICON_STEP: char = '\u{e044}';
const ICON_RESET: char = '\u{f053}';
const ICON_BREAKPOINT: char = '\u{e39e}';
use crate::sim::MuuMachine;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Mode {
    Run,
    Edit,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Speed {
    High,
    Medium,
    Low,
}

impl Speed {
    fn interval(self) -> Duration {
        match self {
            Speed::High => Duration::from_millis(60),
            Speed::Medium => Duration::from_millis(250),
            Speed::Low => Duration::from_millis(700),
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum ToastKind {
    Info,
    Success,
    Warn,
    Error,
}

struct Toast {
    text: String,
    kind: ToastKind,
    at: Instant,
}

pub struct MuuApp {
    machine: MuuMachine,
    mode: Mode,
    selected: usize,
    clipboard: Option<Option<MuuCommand>>,
    running: bool,
    speed: Speed,
    last_tick: Instant,
    status: String,
    show_about: bool,
    show_trace: bool,
    show_help: bool,
    show_shortcuts: bool,
    undo: Vec<MuuProgram>,
    redo: Vec<MuuProgram>,
    toast: Option<Toast>,
    confirm_close: bool,
    scroll_to_current: bool,
}

impl MuuApp {
    pub fn new(cc: &eframe::CreationContext<'_>, initial: Option<std::path::PathBuf>) -> Self {
        install_fonts(&cc.egui_ctx);
        cc.egui_ctx.set_theme(egui::Theme::Light);
        cc.egui_ctx.set_visuals(egui::Visuals::light());
        let mut style = (*cc.egui_ctx.style_of(egui::Theme::Light)).clone();
        style.spacing.item_spacing = egui::vec2(4.0, 2.0);
        style.spacing.button_padding = egui::vec2(4.0, 2.0);
        style
            .text_styles
            .insert(egui::TextStyle::Body, egui::FontId::proportional(13.0));
        style
            .text_styles
            .insert(egui::TextStyle::Button, egui::FontId::proportional(12.0));
        style
            .text_styles
            .insert(egui::TextStyle::Heading, egui::FontId::proportional(15.0));
        style
            .text_styles
            .insert(egui::TextStyle::Monospace, egui::FontId::monospace(12.0));
        cc.egui_ctx.set_style_of(egui::Theme::Light, style);
        let mut app = Self {
            machine: MuuMachine::default(),
            mode: Mode::Run,
            selected: 0,
            clipboard: None,
            running: false,
            speed: Speed::Medium,
            last_tick: Instant::now(),
            status: "Новая микропрограмма".to_string(),
            show_about: false,
            show_trace: false,
            show_help: false,
            show_shortcuts: false,
            undo: Vec::new(),
            redo: Vec::new(),
            toast: None,
            confirm_close: false,
            scroll_to_current: true,
        };
        if let Some(path) = initial {
            match MuuProgram::load(&path) {
                Ok(program) => {
                    let note = program.migration_note();
                    app.machine = MuuMachine::load(program);
                    app.status = note.unwrap_or_else(|| format!("Открыт {}", path.display()));
                }
                Err(err) => app.status = format!("Ошибка открытия: {err:#}"),
            }
        }
        app
    }

    fn notify(&mut self, kind: ToastKind, text: impl Into<String>) {
        let text = text.into();
        self.status = text.clone();
        self.toast = Some(Toast {
            text,
            kind,
            at: Instant::now(),
        });
    }

    #[allow(deprecated)]
    fn show_toast(&mut self, ctx: &egui::Context) {
        let Some(toast) = &self.toast else { return };
        let age = toast.at.elapsed();
        if age > Duration::from_secs(4) {
            self.toast = None;
            return;
        }
        let (fill, stroke, icon) = match toast.kind {
            ToastKind::Info => (
                Color32::from_rgb(232, 240, 254),
                Color32::from_rgb(66, 103, 178),
                "i",
            ),
            ToastKind::Success => (
                Color32::from_rgb(232, 245, 233),
                Color32::from_rgb(46, 125, 50),
                "✓",
            ),
            ToastKind::Warn => (
                Color32::from_rgb(255, 248, 225),
                Color32::from_rgb(245, 124, 0),
                "!",
            ),
            ToastKind::Error => (
                Color32::from_rgb(253, 235, 236),
                Color32::from_rgb(198, 40, 40),
                "×",
            ),
        };
        egui::Area::new(egui::Id::new("foca_toast"))
            .anchor(egui::Align2::RIGHT_TOP, egui::vec2(-8.0, 34.0))
            .order(egui::Order::Foreground)
            .show(ctx, |ui| {
                egui::Frame::new()
                    .fill(fill)
                    .stroke(egui::Stroke::new(1.0, stroke))
                    .corner_radius(6)
                    .inner_margin(egui::Margin::symmetric(10, 7))
                    .show(ui, |ui| {
                        ui.horizontal(|ui| {
                            ui.label(RichText::new(icon).strong().color(stroke));
                            ui.label(&toast.text);
                        });
                    });
            });
        ctx.request_repaint_after(Duration::from_millis(100));
    }

    fn push_undo(&mut self, before: MuuProgram) {
        if self
            .undo
            .last()
            .is_some_and(|p| p.commands == before.commands && p.comments == before.comments)
        {
            return;
        }
        self.undo.push(before);
        if self.undo.len() > 100 {
            self.undo.remove(0);
        }
        self.redo.clear();
    }

    fn record_undo(&mut self) {
        self.push_undo(self.machine.program.clone());
    }

    fn undo(&mut self) {
        let Some(previous) = self.undo.pop() else {
            self.notify(ToastKind::Info, "Отменять нечего");
            return;
        };
        let current = self.machine.program.clone();
        self.redo.push(current);
        let flags = self.machine.flags;
        self.machine = MuuMachine::load(previous);
        self.machine.flags = flags;
        self.machine.program.dirty = true;
        self.mode = Mode::Edit;
        self.notify(ToastKind::Info, "Действие отменено");
    }

    fn redo(&mut self) {
        let Some(next) = self.redo.pop() else {
            self.notify(ToastKind::Info, "Повторять нечего");
            return;
        };
        let current = self.machine.program.clone();
        self.undo.push(current);
        let flags = self.machine.flags;
        self.machine = MuuMachine::load(next);
        self.machine.flags = flags;
        self.machine.program.dirty = true;
        self.mode = Mode::Edit;
        self.notify(ToastKind::Info, "Действие повторено");
    }

    fn handle_shortcuts(&mut self, ctx: &egui::Context) {
        let typing = ctx.egui_wants_keyboard_input();
        let (open, save_as, save, undo, redo, mode, run, step, step_no, reset, breakpoint, trace) =
            ctx.input_mut(|i| {
                (
                    i.consume_key(egui::Modifiers::CTRL, egui::Key::O),
                    // Most specific shortcuts first: consume_key ignores extra Shift.
                    i.consume_key(egui::Modifiers::CTRL | egui::Modifiers::SHIFT, egui::Key::S),
                    i.consume_key(egui::Modifiers::CTRL, egui::Key::S),
                    !typing && i.consume_key(egui::Modifiers::CTRL, egui::Key::Z),
                    !typing
                        && (i.consume_key(
                            egui::Modifiers::CTRL | egui::Modifiers::SHIFT,
                            egui::Key::Z,
                        ) || i.consume_key(egui::Modifiers::CTRL, egui::Key::Y)),
                    !typing && i.consume_key(egui::Modifiers::CTRL, egui::Key::E),
                    i.consume_key(egui::Modifiers::NONE, egui::Key::F5),
                    i.consume_key(egui::Modifiers::NONE, egui::Key::F7),
                    i.consume_key(egui::Modifiers::NONE, egui::Key::F8),
                    i.consume_key(egui::Modifiers::NONE, egui::Key::F4),
                    i.consume_key(egui::Modifiers::NONE, egui::Key::F9),
                    i.consume_key(egui::Modifiers::NONE, egui::Key::F11),
                )
            });
        if open {
            self.open();
        }
        if save_as {
            self.save(true);
        } else if save {
            self.save(false);
        }
        if undo {
            self.undo();
        }
        if redo {
            self.redo();
        }
        if mode {
            self.mode = if self.mode == Mode::Run {
                Mode::Edit
            } else {
                Mode::Run
            };
        }
        if run {
            self.running = !self.running;
            if self.running {
                self.last_tick = Instant::now();
            }
        }
        if step {
            self.step();
        }
        if step_no {
            self.step_without_transition();
        }
        if reset {
            self.reset();
        }
        if breakpoint {
            self.toggle_breakpoint();
        }
        if trace {
            self.show_trace = !self.show_trace;
        }
    }

    fn open(&mut self) {
        if let Some(path) = rfd::FileDialog::new()
            .add_filter("Микропрограммы УУ", &["muu"])
            .add_filter("Все файлы", &["*"])
            .pick_file()
        {
            match MuuProgram::load(&path) {
                Ok(program) => {
                    let note = program.migration_note();
                    self.machine = MuuMachine::load(program);
                    self.selected = 0;
                    self.running = false;
                    self.scroll_to_current = true;
                    self.undo.clear();
                    self.redo.clear();
                    if let Some(note) = note {
                        self.notify(ToastKind::Warn, note);
                    } else {
                        self.notify(ToastKind::Success, format!("Открыт {}", path.display()));
                    }
                }
                Err(err) => self.notify(ToastKind::Error, format!("Ошибка открытия: {err:#}")),
            }
        }
    }

    fn save(&mut self, save_as: bool) {
        let path = if save_as || self.machine.program.path.is_none() {
            rfd::FileDialog::new()
                .add_filter("Микропрограммы УУ", &["muu"])
                .set_file_name("program.muu")
                .save_file()
        } else {
            self.machine.program.path.clone()
        };
        let Some(path) = path else { return };
        match self.machine.program.save(&path) {
            Ok(()) => self.notify(ToastKind::Success, format!("Сохранено {}", path.display())),
            Err(err) => self.notify(ToastKind::Error, format!("Ошибка сохранения: {err:#}")),
        }
    }

    fn save_report(&mut self) {
        let path = rfd::FileDialog::new()
            .add_filter("Текстовый отчет", &["txt"])
            .set_file_name("otchet-uu.txt")
            .save_file();
        let Some(path) = path else { return };
        let mut report = String::new();
        report.push_str("Отчет по лабораторной работе\n");
        report.push_str("Имитатор устройства управления (foca-muu)\n\n");
        report.push_str(&format!("PC = {:03X}\n", self.machine.pc));
        report.push_str(&format!("РА/СЦ = {:03X}\n", self.machine.ra_sc));
        report.push_str(&format!("Y = {:03X}\n", self.machine.y));
        report.push_str(&format!(
            "Z={} F3={} OVR={} C4={}\n",
            self.machine.flags.z as u8,
            self.machine.flags.f3 as u8,
            self.machine.flags.ovr as u8,
            self.machine.flags.c4 as u8
        ));
        report.push_str("Стек: ");
        if self.machine.stack.is_empty() {
            report.push_str("пуст\n");
        } else {
            report.push_str(
                &self
                    .machine
                    .stack
                    .iter()
                    .map(|x| format!("{x:03X}"))
                    .collect::<Vec<_>>()
                    .join(", "),
            );
            report.push('\n');
        }
        report.push_str("\nМикропрограмма:\n");
        report.push_str(&String::from_utf8_lossy(&self.machine.program.to_bytes()));
        report.push_str("\nТрасса:\n");
        for entry in self.machine.trace.iter().rev().take(200).rev() {
            report.push_str(&format!(
                "{:4} PC={:02o} {:>5} D={:04o} -> {:03X} RA={:03X} Y={:03X}\n",
                entry.step,
                entry.pc,
                entry.command.map(|c| c.mnemonic()).unwrap_or("—"),
                entry.command.map(|c| c.d).unwrap_or(0),
                entry.next_pc,
                entry.ra_sc,
                entry.y
            ));
        }
        match std::fs::write(&path, report) {
            Ok(()) => self.notify(
                ToastKind::Success,
                format!("Отчет сохранён: {}", path.display()),
            ),
            Err(err) => self.notify(ToastKind::Error, format!("Ошибка записи отчета: {err:#}")),
        }
    }

    fn step(&mut self) {
        match self.machine.step() {
            Ok(outcome) => {
                self.status = format!(
                    "МК {:02o}: {} {} → {:03X}{}",
                    outcome.pc,
                    outcome.command.mnemonic(),
                    if outcome.condition {
                        "усл. выполнено"
                    } else {
                        "усл. не выполнено"
                    },
                    outcome.next_pc,
                    if outcome.command.oe { " (Y off)" } else { "" }
                );
                self.selected = self.machine.pc as usize;
                self.scroll_to_current = true;
            }
            Err(err) => {
                self.running = false;
                self.notify(ToastKind::Error, err);
            }
        }
    }

    fn step_without_transition(&mut self) {
        match self.machine.step_without_transition() {
            Ok(outcome) => {
                self.status = format!(
                    "МК {:02o}: {} (без перехода)",
                    outcome.pc,
                    outcome.command.mnemonic()
                );
            }
            Err(err) => self.status = err,
        }
    }

    fn reset(&mut self) {
        self.machine.reset();
        self.running = false;
        self.selected = 0;
        self.scroll_to_current = true;
        self.notify(ToastKind::Info, "Сброс УУ");
    }

    fn copy(&mut self) {
        self.clipboard = Some(self.machine.program.commands[self.selected]);
        self.status = format!("МК {:02o} скопирована", self.selected);
    }

    fn paste(&mut self) {
        self.record_undo();
        if let Some(value) = self.clipboard {
            self.machine.program.commands[self.selected] = value;
            self.machine.program.dirty = true;
            self.status = format!("МК {:02o} вставлена", self.selected);
        }
    }

    fn cut(&mut self) {
        self.record_undo();
        self.copy();
        self.machine.program.commands[self.selected] = None;
        self.machine.program.dirty = true;
    }

    fn clear(&mut self) {
        self.record_undo();
        self.machine.program.commands[self.selected] = None;
        self.machine.program.dirty = true;
    }

    fn insert_empty(&mut self) {
        self.record_undo();
        let mut previous = None;
        for addr in self.selected..ROWS {
            let current = self.machine.program.commands[addr];
            self.machine.program.commands[addr] = if addr == self.selected {
                Some(MuuCommand::default())
            } else {
                previous
            };
            previous = current;
        }
        self.machine.program.dirty = true;
    }

    fn delete(&mut self) {
        self.record_undo();
        for addr in self.selected..ROWS - 1 {
            self.machine.program.commands[addr] = self.machine.program.commands[addr + 1];
        }
        self.machine.program.commands[ROWS - 1] = None;
        self.machine.program.dirty = true;
    }

    fn toggle_breakpoint(&mut self) {
        let addr = self.selected as u16;
        if self.machine.breakpoints.remove(&addr) {
            self.notify(
                ToastKind::Info,
                format!("Точка останова снята: МК {addr:02o}"),
            );
        } else {
            self.machine.breakpoints.insert(addr);
            self.notify(ToastKind::Info, format!("Точка останова: МК {addr:02o}"));
        }
    }

    fn menu_bar(&mut self, ui: &mut egui::Ui) {
        egui::MenuBar::new().ui(ui, |ui| {
            ui.menu_button("Файл", |ui| {
                if ui.button("Открыть...").clicked() {
                    self.open();
                    ui.close();
                }
                if ui.button("Сохранить").clicked() {
                    self.save(false);
                    ui.close();
                }
                if ui.button("Сохранить как...").clicked() {
                    self.save(true);
                    ui.close();
                }
                ui.separator();
                if ui.button("Создать отчет по ЛР...").clicked() {
                    self.save_report();
                    ui.close();
                }
                ui.separator();
                if ui.button("Выход").clicked() {
                    ui.ctx().send_viewport_cmd(egui::ViewportCommand::Close);
                }
            });

            ui.menu_button("Редактирование", |ui| {
                if ui
                    .add_enabled(
                        !self.undo.is_empty(),
                        egui::Button::new("Отменить").shortcut_text("Ctrl+Z"),
                    )
                    .clicked()
                {
                    self.undo();
                    ui.close();
                }
                if ui
                    .add_enabled(
                        !self.redo.is_empty(),
                        egui::Button::new("Повторить").shortcut_text("Ctrl+Y"),
                    )
                    .clicked()
                {
                    self.redo();
                    ui.close();
                }
                ui.separator();
                if ui.button("Вырезать").clicked() {
                    self.cut();
                    ui.close();
                }
                if ui.button("Копировать").clicked() {
                    self.copy();
                    ui.close();
                }
                if ui.button("Вставить").clicked() {
                    self.paste();
                    ui.close();
                }
                if ui.button("Очистить").clicked() {
                    self.clear();
                    ui.close();
                }
                ui.separator();
                if ui.button("Удалить строку").clicked() {
                    self.delete();
                    ui.close();
                }
                if ui.button("Вставить пустую строку").clicked() {
                    self.insert_empty();
                    ui.close();
                }
            });

            ui.menu_button("Режим", |ui| {
                ui.radio_value(&mut self.mode, Mode::Edit, "Ввода микрокоманд");
                ui.radio_value(&mut self.mode, Mode::Run, "Выполнения микрокоманд");
                ui.separator();
                if ui.button("Переключить").clicked() {
                    self.mode = if self.mode == Mode::Run {
                        Mode::Edit
                    } else {
                        Mode::Run
                    };
                    ui.close();
                }
            });

            ui.menu_button("Выполнить", |ui| {
                if ui.button("Микрокоманду").clicked() {
                    self.step();
                    ui.close();
                }
                if ui.button("Микрокоманду без перехода").clicked() {
                    self.step_without_transition();
                    ui.close();
                }
                if ui.button("Микропрограмму").clicked() {
                    self.running = true;
                    self.last_tick = Instant::now();
                    ui.close();
                }
                if ui.button("Остановку выполнения").clicked() {
                    self.running = false;
                    ui.close();
                }
                ui.separator();
                if ui.button("Точка останова").clicked() {
                    self.toggle_breakpoint();
                    ui.close();
                }
                if ui.button("Сброс").clicked() {
                    self.reset();
                    ui.close();
                }
            });

            ui.menu_button("Скорость", |ui| {
                ui.radio_value(&mut self.speed, Speed::High, "Высокая");
                ui.radio_value(&mut self.speed, Speed::Medium, "Средняя");
                ui.radio_value(&mut self.speed, Speed::Low, "Низкая");
            });

            ui.menu_button("Справка", |ui| {
                if ui.button("Трасса выполнения").clicked() {
                    self.show_trace = true;
                    ui.close();
                }
                if ui.button("Краткая справка").clicked() {
                    self.show_help = true;
                    ui.close();
                }
                if ui.button("Горячие клавиши").clicked() {
                    self.show_shortcuts = true;
                    ui.close();
                }
                if ui.button("О программе...").clicked() {
                    self.show_about = true;
                    ui.close();
                }
            });
        });
    }

    fn toolbar(&mut self, ui: &mut egui::Ui) {
        ui.horizontal(|ui| {
            if tool_button(
                ui,
                ICON_OPEN,
                Color32::from_rgb(40, 90, 180),
                "Открыть файл",
            )
            .clicked()
            {
                self.open();
            }
            if tool_button(ui, ICON_SAVE, Color32::from_rgb(40, 90, 180), "Сохранить").clicked()
            {
                self.save(false);
            }
            ui.separator();
            if tool_button(ui, ICON_COPY, Color32::from_rgb(40, 120, 80), "Копировать").clicked()
            {
                self.copy();
            }
            if tool_button(ui, ICON_PASTE, Color32::from_rgb(40, 120, 80), "Вставить").clicked()
            {
                self.paste();
            }
            if tool_button(ui, ICON_CUT, Color32::from_rgb(180, 60, 40), "Вырезать").clicked()
            {
                self.cut();
            }
            if tool_button(ui, ICON_CLEAR, Color32::from_rgb(120, 80, 40), "Очистить").clicked()
            {
                self.clear();
            }
            ui.separator();
            if tool_button(
                ui,
                ICON_PLAY,
                Color32::from_rgb(0, 140, 0),
                "Выполнить микропрограмму",
            )
            .clicked()
            {
                self.running = true;
                self.last_tick = Instant::now();
            }
            if tool_button(
                ui,
                ICON_PAUSE,
                Color32::from_rgb(180, 140, 0),
                "Остановить выполнение",
            )
            .clicked()
            {
                self.running = false;
            }
            if tool_button(
                ui,
                ICON_STEP,
                Color32::from_rgb(0, 120, 0),
                "Выполнить микрокоманду",
            )
            .clicked()
            {
                self.step();
            }
            if tool_button(
                ui,
                ICON_STEP,
                Color32::from_rgb(0, 100, 0),
                "Выполнить без перехода",
            )
            .clicked()
            {
                self.step_without_transition();
            }
            if tool_button(ui, ICON_RESET, Color32::from_rgb(30, 80, 180), "Сброс УУ").clicked()
            {
                self.reset();
            }
            if tool_button(
                ui,
                ICON_BREAKPOINT,
                Color32::from_rgb(220, 0, 0),
                "Точка останова",
            )
            .clicked()
            {
                self.toggle_breakpoint();
            }
        });
    }

    fn run_view(&mut self, ui: &mut egui::Ui) {
        let current = self.machine.current();
        ui.horizontal(|ui| {
            if let Some(cmd) = current {
                ui.label(RichText::new(format!("МК {:02o}:", self.machine.pc)).strong());
                ui.label(RichText::new(cmd.mnemonic()).strong());
                ui.label(mnemonic_description(cmd.i));
            } else {
                ui.colored_label(
                    Color32::LIGHT_RED,
                    format!("МК {:02o}: не задана", self.machine.pc),
                );
            }
        });
        self.command_list(ui);

        if let Some(entry) = self.machine.trace.last() {
            ui.label(format!(
                "Выполненная МК: {:02o}  {}  D={:04o}  →  {:03X}",
                entry.pc,
                entry.command.map(|c| c.mnemonic()).unwrap_or("—"),
                entry.command.map(|c| c.d).unwrap_or(0),
                entry.next_pc
            ));
        } else {
            ui.label("Выполненная МК: —");
        }

        ui.separator();
        let before = self.machine.before.clone();
        let after = self.machine.after.clone();
        ui.columns(2, |cols| {
            state_column(
                &mut cols[0],
                "Состояние регистров и шин УУ до выполнения микрокоманды",
                "До выполнения микрокоманды",
                &before,
            );
            state_column(
                &mut cols[1],
                "Состояние регистров и шин УУ после выполнения микрокоманды",
                "После выполнения микрокоманды",
                &after,
            );
        });
        ui.separator();
        ui.horizontal_wrapped(|ui| {
            ui.label("Признаки (вход):");
            ui.checkbox(&mut self.machine.flags.z, "Z");
            ui.checkbox(&mut self.machine.flags.f3, "F3");
            ui.checkbox(&mut self.machine.flags.ovr, "OVR");
            ui.checkbox(&mut self.machine.flags.c4, "C4");
            ui.separator();
            ui.label(format!("РСМК: {:03X}", self.machine.pc));
            ui.label(format!("РА/СЦ: {:03X}", self.machine.ra_sc));
            ui.label(format!("Шина Y: {:03X}", self.machine.y));
        });
    }
    fn command_list(&mut self, ui: &mut egui::Ui) {
        let total_width = (ui.available_width() - 14.0).max(600.0);
        let weights = [
            0.070, 0.100, 0.180, 0.080, 0.055, 0.060, 0.050, 0.060, 0.050, 0.045, 0.050, 0.060,
            0.050,
        ];
        let widths: Vec<f32> = weights.iter().map(|w| w * total_width).collect();
        ui.horizontal(|ui| {
            for (i, h) in [
                "№", "D11-D0", "I3-I0", "A1A0", "U", "CCE", "C0", "RLD", "OE", "Z", "F3", "OVR",
                "C4",
            ]
            .iter()
            .enumerate()
            {
                ui.add_sized(
                    [widths[i], 17.0],
                    egui::Label::new(RichText::new(*h).strong().size(11.5)),
                );
            }
        });
        egui::ScrollArea::both()
            .id_salt("muu_command_list")
            .max_height(125.0)
            .auto_shrink([false, false])
            .show(ui, |ui| {
                for addr in 0..ROWS {
                    let command = self.machine.program.commands[addr];
                    let is_current = self.machine.pc as usize == addr;
                    let is_break = self.machine.breakpoints.contains(&(addr as u16));
                    let fill = if is_current {
                        Color32::from_rgb(0, 120, 215)
                    } else if addr % 2 == 0 {
                        Color32::from_rgb(245, 247, 250)
                    } else {
                        Color32::TRANSPARENT
                    };
                    let fg = if is_current {
                        Color32::WHITE
                    } else {
                        Color32::from_rgb(40, 40, 40)
                    };
                    let row = egui::Frame::new()
                        .fill(fill)
                        .inner_margin(egui::Margin::symmetric(1, 0))
                        .show(ui, |ui| {
                            ui.set_min_width(total_width);
                            ui.horizontal(|ui| {
                                let marker = if is_break { "●" } else { " " };
                                ui.add_sized(
                                    [widths[0], 17.0],
                                    egui::Label::new(
                                        RichText::new(format!("{marker}{addr:02o}:"))
                                            .monospace()
                                            .size(12.0)
                                            .color(fg),
                                    ),
                                );
                                let cell = |ui: &mut egui::Ui, idx: usize, text: String| {
                                    ui.add_sized(
                                        [widths[idx], 17.0],
                                        egui::Label::new(
                                            RichText::new(text).monospace().size(12.0).color(fg),
                                        ),
                                    );
                                };
                                match command {
                                    Some(c) => {
                                        cell(ui, 1, format!("{:04o}", c.d));
                                        cell(ui, 2, format!("{:04b} {}", c.i, c.mnemonic()));
                                        cell(ui, 3, format!("{:02b}", c.a));
                                        cell(ui, 4, (c.u as u8).to_string());
                                        cell(ui, 5, (c.cce as u8).to_string());
                                        cell(ui, 6, (c.c0 as u8).to_string());
                                        cell(ui, 7, (c.rld as u8).to_string());
                                        cell(ui, 8, (c.oe as u8).to_string());
                                        cell(ui, 9, (c.flags.z as u8).to_string());
                                        cell(ui, 10, (c.flags.f3 as u8).to_string());
                                        cell(ui, 11, (c.flags.ovr as u8).to_string());
                                        cell(ui, 12, (c.flags.c4 as u8).to_string());
                                    }
                                    None => {
                                        for idx in 1..13 {
                                            let dots = match idx {
                                                1 => "....",
                                                2 => "....",
                                                3 => "..",
                                                _ => ".",
                                            };
                                            cell(ui, idx, dots.to_string());
                                        }
                                    }
                                }
                            });
                        })
                        .response
                        .interact(egui::Sense::click());
                    if row.clicked() {
                        self.selected = addr;
                    }
                    if row.double_clicked() {
                        self.selected = addr;
                        self.mode = Mode::Edit;
                    }
                    row.context_menu(|ui| {
                        self.selected = addr;
                        if ui.button("Сделать текущей").clicked() {
                            self.machine.pc = addr as u16;
                            self.scroll_to_current = true;
                            ui.close();
                        }
                        if ui.button("Копировать").clicked() {
                            self.copy();
                            ui.close();
                        }
                        if ui.button("Вставить").clicked() {
                            self.paste();
                            ui.close();
                        }
                        if ui.button("Очистить").clicked() {
                            self.clear();
                            ui.close();
                        }
                        if ui.button("Точка останова").clicked() {
                            self.toggle_breakpoint();
                            ui.close();
                        }
                    });
                    if is_current && self.scroll_to_current {
                        row.scroll_to_me(Some(egui::Align::Center));
                    }
                }
            });
        self.scroll_to_current = false;
    }

    fn editor(&mut self, ui: &mut egui::Ui) {
        let edit = self.mode == Mode::Edit;
        ui.add_enabled_ui(edit, |ui| {
            egui::ScrollArea::vertical()
                .max_height(390.0)
                .show(ui, |ui| {
                    egui::Grid::new("muu_editor")
                        .striped(true)
                        .min_col_width(24.0)
                        .show(ui, |ui| {
                            for h in [
                                "№",
                                "D",
                                "МИ",
                                "A",
                                "U",
                                "CCE",
                                "C0",
                                "RLD",
                                "OE",
                                "Z",
                                "F3",
                                "OVR",
                                "C4",
                                "Мнемоника",
                            ] {
                                ui.label(RichText::new(h).strong());
                            }
                            ui.end_row();

                            for addr in 0..ROWS {
                                let is_current = self.machine.pc as usize == addr;
                                let is_selected = self.selected == addr;
                                let is_break = self.machine.breakpoints.contains(&(addr as u16));
                                let addr_text = format!(
                                    "{}{:02o}{}",
                                    if is_break { "●" } else { " " },
                                    addr,
                                    if is_current { '▶' } else { ' ' }
                                );
                                let response = ui.selectable_label(is_selected, addr_text);
                                if response.clicked() {
                                    self.selected = addr;
                                }
                                if response.double_clicked() {
                                    self.selected = addr;
                                    self.toggle_breakpoint();
                                }
                                response.context_menu(|ui| {
                                    self.selected = addr;
                                    if ui.button("Сделать текущей").clicked() {
                                        self.machine.pc = addr as u16;
                                        self.mode = Mode::Run;
                                        ui.close();
                                    }
                                    if ui.button("Копировать").clicked() {
                                        self.copy();
                                        ui.close();
                                    }
                                    if ui.button("Вставить").clicked() {
                                        self.paste();
                                        ui.close();
                                    }
                                    if ui.button("Очистить").clicked() {
                                        self.clear();
                                        ui.close();
                                    }
                                    if ui.button("Точка останова").clicked() {
                                        self.toggle_breakpoint();
                                        ui.close();
                                    }
                                    ui.separator();
                                    if ui.button("Удалить строку").clicked() {
                                        self.delete();
                                        ui.close();
                                    }
                                });

                                let command = self.machine.program.commands[addr];
                                match command {
                                    Some(mut cmd) => {
                                        let changed = self.command_row(ui, addr, &mut cmd);
                                        if changed {
                                            self.machine.program.commands[addr] = Some(cmd);
                                            self.machine.program.dirty = true;
                                        }
                                    }
                                    None => {
                                        ui.label("—");
                                        for _ in 0..12 {
                                            ui.label("");
                                        }
                                        if edit && ui.button("Создать").clicked() {
                                            self.machine.program.commands[addr] =
                                                Some(MuuCommand::default());
                                            self.machine.program.dirty = true;
                                        }
                                    }
                                }
                                ui.end_row();
                            }
                        });
                });
        });
    }

    fn command_row(&mut self, ui: &mut egui::Ui, addr: usize, cmd: &mut MuuCommand) -> bool {
        let mut changed = false;
        changed |= ui
            .add(
                egui::DragValue::new(&mut cmd.d)
                    .range(0..=0o7777)
                    .speed(1.0)
                    .custom_formatter(|n, _| format!("{:04o}", n as u16))
                    .custom_parser(|text| u64::from_str_radix(text, 8).ok().map(|v| v as f64)),
            )
            .changed();

        egui::ComboBox::from_id_salt(("i", addr))
            .selected_text(format!("{:04b} {}", cmd.i, mnemonic(cmd.i)))
            .width(125.0)
            .show_ui(ui, |ui| {
                for code in 0..16u8 {
                    changed |= ui
                        .selectable_value(
                            &mut cmd.i,
                            code,
                            format!("{code:04b} {}", mnemonic(code)),
                        )
                        .changed();
                }
            });

        egui::ComboBox::from_id_salt(("a", addr))
            .selected_text(format!(
                "{:02b} {}",
                cmd.a,
                crate::format::Flags::name(cmd.a)
            ))
            .width(85.0)
            .show_ui(ui, |ui| {
                for a in 0..4u8 {
                    changed |= ui
                        .selectable_value(
                            &mut cmd.a,
                            a,
                            format!("{a:02b} {}", crate::format::Flags::name(a)),
                        )
                        .changed();
                }
            });

        changed |= ui.checkbox(&mut cmd.u, "").changed();
        changed |= ui.checkbox(&mut cmd.cce, "").changed();
        changed |= ui.checkbox(&mut cmd.c0, "").changed();
        changed |= ui.checkbox(&mut cmd.rld, "").changed();
        changed |= ui.checkbox(&mut cmd.oe, "").changed();
        changed |= ui.checkbox(&mut cmd.flags.z, "").changed();
        changed |= ui.checkbox(&mut cmd.flags.f3, "").changed();
        changed |= ui.checkbox(&mut cmd.flags.ovr, "").changed();
        changed |= ui.checkbox(&mut cmd.flags.c4, "").changed();
        ui.label(mnemonic(cmd.i));
        changed
    }

    fn trace_window(&mut self, ctx: &egui::Context) {
        let mut open = self.show_trace;
        egui::Window::new("Трасса выполнения микропрограммы")
            .open(&mut open)
            .default_size([720.0, 320.0])
            .show(ctx, |ui| {
                egui::ScrollArea::vertical().show(ui, |ui| {
                    egui::Grid::new("trace_grid").striped(true).show(ui, |ui| {
                        for h in ["#", "PC", "МИ", "D", "→ PC", "РА/СЦ", "Y"] {
                            ui.label(RichText::new(h).strong());
                        }
                        ui.end_row();
                        for entry in &self.machine.trace {
                            ui.label(entry.step.to_string());
                            ui.label(format!("{:02o}", entry.pc));
                            ui.label(entry.command.map(|c| c.mnemonic()).unwrap_or("—"));
                            ui.label(
                                entry
                                    .command
                                    .map(|c| format!("{:04o}", c.d))
                                    .unwrap_or_default(),
                            );
                            ui.label(format!("{:03X}", entry.next_pc));
                            ui.label(format!("{:03X}", entry.ra_sc));
                            ui.label(format!("{:03X}", entry.y));
                            ui.end_row();
                        }
                    });
                });
            });
        self.show_trace = open;
    }

    fn about_window(&mut self, ctx: &egui::Context) {
        let mut open = self.show_about;
        egui::Window::new("О программе")
            .open(&mut open)
            .collapsible(false)
            .resizable(false)
            .show(ctx, |ui| {
                ui.heading("foca-muu");
                ui.label("Кроссплатформенный аналог «Имитатора устройства управления».");
                ui.label("Формат: .muu, 64 микрокоманды.");
                ui.label("Реализованы микроинструкции JZ…TWB, стек, РА/СЦ и признаки.");
                ui.label("Оригинал: ВятГУ (VGU), 2006.");
            });
        self.show_about = open;
    }

    fn help_window(&mut self, ctx: &egui::Context) {
        let mut open = self.show_help;
        egui::Window::new("Краткая справка")
            .open(&mut open)
            .default_size([560.0, 380.0])
            .show(ctx, |ui| {
                ui.label("Поля микрокоманды:");
                ui.label("D — 12-разрядный адрес/данные (восьмеричное).");
                ui.label("МИ — микроинструкция I3…I0 (JZ, CJS, JMAP, CJP, … TWB).");
                ui.label("A — выбор признака: 00 Z, 01 F3, 10 OVR, 11 C4.");
                ui.label("U — ожидаемая полярность признака.");
                ui.label("CCE — 1 делает микроинструкцию безусловной.");
                ui.label("C0/RLD/OE — служебные сигналы, отображаются как в оригинале.");
                ui.separator();
                ui.label("Двойной щелчок по номеру МК ставит точку останова.");
                ui.label("Шаг «без перехода» выполняет МК, но оставляет PC на месте.");
            });
        self.show_help = open;
    }

    fn shortcuts_window(&mut self, ctx: &egui::Context) {
        let mut open = self.show_shortcuts;
        egui::Window::new("Горячие клавиши")
            .open(&mut open)
            .default_size([430.0, 330.0])
            .show(ctx, |ui| {
                egui::Grid::new("shortcuts_grid")
                    .striped(true)
                    .show(ui, |ui| {
                        for (key, action) in [
                            ("Ctrl+O", "Открыть файл"),
                            ("Ctrl+S", "Сохранить"),
                            ("Ctrl+Shift+S", "Сохранить как"),
                            ("Ctrl+Z", "Отменить"),
                            ("Ctrl+Y / Ctrl+Shift+Z", "Повторить"),
                            ("Ctrl+E", "Переключить режим"),
                            ("F5", "Выполнить / пауза"),
                            ("F7", "Шаг"),
                            ("F8", "Шаг без перехода"),
                            ("F4", "Сброс"),
                            ("F9", "Точка останова"),
                            ("F11", "Трасса"),
                        ] {
                            ui.monospace(key);
                            ui.label(action);
                            ui.end_row();
                        }
                    });
                ui.separator();
                ui.label("Двойной щелчок по номеру МК переключает точку останова.");
                ui.label("Правый щелчок по строке МК — контекстное меню.");
            });
        self.show_shortcuts = open;
    }

    fn close_window(&mut self, ctx: &egui::Context) {
        if !self.confirm_close {
            return;
        }
        let mut open = true;
        egui::Window::new("Несохранённые изменения")
            .collapsible(false)
            .resizable(false)
            .open(&mut open)
            .show(ctx, |ui| {
                ui.label("В микропрограмме есть несохранённые изменения.");
                ui.horizontal(|ui| {
                    if ui.button("Сохранить и выйти").clicked() {
                        self.save(false);
                        if !self.machine.program.dirty {
                            self.confirm_close = false;
                            ctx.send_viewport_cmd(egui::ViewportCommand::Close);
                        }
                    }
                    if ui.button("Выйти без сохранения").clicked() {
                        self.machine.program.dirty = false;
                        self.confirm_close = false;
                        ctx.send_viewport_cmd(egui::ViewportCommand::Close);
                    }
                    if ui.button("Отмена").clicked() {
                        self.confirm_close = false;
                    }
                });
            });
        if !open {
            self.confirm_close = false;
        }
    }

    fn tick(&mut self, ctx: &egui::Context) {
        if !self.running {
            return;
        }
        if self.machine.breakpoints.contains(&self.machine.pc) {
            self.running = false;
            self.status = format!("Точка останова в МК {:02o}", self.machine.pc);
            return;
        }
        if self.last_tick.elapsed() >= self.speed.interval() {
            self.last_tick = Instant::now();
            self.step();
        }
        ctx.request_repaint_after(self.speed.interval());
    }
}

fn material_font(size: f32) -> egui::FontId {
    egui::FontId::new(size, egui::FontFamily::Name("material".into()))
}

fn tool_button(ui: &mut egui::Ui, glyph: char, color: Color32, tooltip: &str) -> egui::Response {
    let response = ui.add(
        egui::Button::new(
            RichText::new(glyph.to_string())
                .font(material_font(18.0))
                .color(color),
        )
        .min_size(egui::vec2(27.0, 25.0)),
    );
    response.on_hover_text(tooltip)
}

fn state_column(ui: &mut egui::Ui, tooltip: &str, title: &str, s: &crate::sim::Snapshot) {
    ui.group(|ui| {
        ui.label(RichText::new(title).strong())
            .on_hover_text(tooltip);
        egui::Grid::new(title).spacing([8.0, 2.0]).show(ui, |ui| {
            ui.label("Шина D:");
            ui.label(format!("{:04o}", s.command.map(|c| c.d).unwrap_or(0)));
            ui.end_row();
            ui.label("Шина Y:");
            ui.label(format!("{:03X}", s.y));
            ui.end_row();
            ui.label("Состояние:");
            ui.label(format!(
                "Z={} F3={} OVR={} C4={}",
                s.flags.z as u8, s.flags.f3 as u8, s.flags.ovr as u8, s.flags.c4 as u8
            ));
            ui.end_row();
            ui.label("РСМК:");
            ui.label(format!("{:03X}", s.pc));
            ui.end_row();
            ui.label("РА/СЦ:");
            ui.label(format!("{:03X}", s.ra_sc));
            ui.end_row();
            ui.label("^PE ^ME ^VE ^FL:");
            let (pe, me, ve) = s
                .command
                .map(|c| match c.i {
                    2 => (1, 0, 1),
                    6 => (1, 1, 0),
                    _ => (1, 1, 1),
                })
                .unwrap_or((1, 1, 1));
            ui.label(format!(
                "{} {} {} {}",
                pe,
                me,
                ve,
                if s.stack.len() >= crate::format::STACK_LIMIT {
                    0
                } else {
                    1
                }
            ));
            ui.end_row();
            ui.label("Стек:");
            ui.label("");
            ui.end_row();
        });
        let mut rows = [None; crate::format::STACK_LIMIT];
        for (i, value) in s.stack.iter().take(crate::format::STACK_LIMIT).enumerate() {
            rows[i] = Some(*value);
        }
        egui::Grid::new(format!("{title}_stack"))
            .num_columns(2)
            .spacing([8.0, 0.0])
            .show(ui, |ui| {
                for (i, value) in rows.iter().enumerate() {
                    ui.label(format!("{}.", i + 1));
                    ui.monospace(
                        value
                            .map(|v| format!("{v:03X}"))
                            .unwrap_or_else(|| "---".to_string()),
                    );
                    ui.end_row();
                }
            });
    });
}

impl eframe::App for MuuApp {
    fn logic(&mut self, ctx: &egui::Context, _frame: &mut eframe::Frame) {
        if ctx.input(|i| i.viewport().close_requested())
            && self.machine.program.dirty
            && !self.confirm_close
        {
            ctx.send_viewport_cmd(egui::ViewportCommand::CancelClose);
            self.confirm_close = true;
        }
    }

    fn ui(&mut self, ui: &mut egui::Ui, _frame: &mut eframe::Frame) {
        // Context7/egui confirm-exit example: veto close_requested, show the dialog,
        // then send ViewportCommand::Close only after an explicit choice.
        if ui.ctx().input(|i| i.viewport().close_requested())
            && self.machine.program.dirty
            && !self.confirm_close
        {
            ui.ctx()
                .send_viewport_cmd(egui::ViewportCommand::CancelClose);
            self.confirm_close = true;
        }
        let title = if self.machine.program.dirty {
            "Имитатор устройства управления *"
        } else {
            "Имитатор устройства управления"
        };
        ui.ctx()
            .send_viewport_cmd(egui::ViewportCommand::Title(title.to_owned()));
        self.handle_shortcuts(ui.ctx());
        self.tick(ui.ctx());

        egui::Panel::top("muu_top").show(ui, |ui| {
            self.menu_bar(ui);
            ui.separator();
            self.toolbar(ui);
        });

        egui::Panel::bottom("muu_status").show(ui, |ui| {
            ui.horizontal(|ui| {
                ui.label(format!("Адрес: {:03X}", self.machine.pc));
                ui.separator();
                ui.colored_label(
                    if self.running {
                        Color32::from_rgb(0, 140, 0)
                    } else {
                        Color32::from_rgb(110, 110, 110)
                    },
                    if self.running {
                        "● выполнение"
                    } else {
                        "○ остановлено"
                    },
                );
                ui.separator();
                ui.label(&self.status);
                ui.with_layout(egui::Layout::right_to_left(Align::Center), |ui| {
                    ui.label(format!(
                        "Режим: {}",
                        if self.mode == Mode::Run { "2" } else { "1" }
                    ));
                    ui.label(format!("МК: {}/{}", self.machine.program.count(), ROWS));
                });
            });
        });

        let edit_before = if self.mode == Mode::Edit {
            Some(self.machine.program.clone())
        } else {
            None
        };
        egui::CentralPanel::default().show(ui, |ui| {
            if self.mode == Mode::Run {
                self.run_view(ui);
            } else {
                ui.horizontal(|ui| {
                    ui.label(RichText::new("Микропрограмма УУ").strong());
                    ui.label("— режим ввода микрокоманд; изменения применяются сразу");
                });
                ui.separator();
                self.editor(ui);
                ui.separator();
                ui.horizontal(|ui| {
                    ui.label(RichText::new("Комментарии к микропрограмме").strong());
                });
                let response = ui.add(
                    egui::TextEdit::multiline(&mut self.machine.program.comments)
                        .desired_rows(2)
                        .desired_width(f32::INFINITY),
                );
                if response.changed() {
                    self.machine.program.dirty = true;
                }
            }
        });

        if let Some(before) = edit_before
            && (before.commands != self.machine.program.commands
                || before.comments != self.machine.program.comments)
        {
            self.push_undo(before);
        }

        self.trace_window(ui.ctx());
        self.about_window(ui.ctx());
        self.help_window(ui.ctx());
        self.shortcuts_window(ui.ctx());
        self.close_window(ui.ctx());
        self.show_toast(ui.ctx());
    }
}

fn install_fonts(ctx: &egui::Context) {
    let mut fonts = FontDefinitions::default();
    let candidates = [
        "/usr/share/fonts/TTF/DejaVuSans.ttf",
        "/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf",
        "/usr/share/fonts/dejavu/DejaVuSans.ttf",
        "/System/Library/Fonts/Supplemental/Arial Unicode.ttf",
        "/Library/Fonts/Arial.ttf",
        "C:/Windows/Fonts/arial.ttf",
        "C:/Windows/Fonts/segoeui.ttf",
    ];
    for path in candidates {
        if let Ok(bytes) = std::fs::read(path) {
            fonts
                .font_data
                .insert("foca-dejavu".to_owned(), FontData::from_owned(bytes).into());
            for family in [FontFamily::Proportional, FontFamily::Monospace] {
                fonts
                    .families
                    .entry(family)
                    .or_default()
                    .insert(0, "foca-dejavu".to_owned());
            }
            break;
        }
    }
    fonts.font_data.insert(
        "material-icons".to_owned(),
        FontData::from_static(include_bytes!("../assets/MaterialIcons-Regular.ttf")).into(),
    );
    fonts.families.insert(
        egui::FontFamily::Name("material".into()),
        vec!["material-icons".to_owned()],
    );
    ctx.set_fonts(fonts);
}
