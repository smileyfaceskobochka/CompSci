//! egui window for the device-control unit simulator.

use std::time::{Duration, Instant};

use eframe::egui;
use egui::{Color32, FontData, FontDefinitions, FontFamily, RichText};

use crate::format::{
    MuuCommand, MuuProgram, ROWS, STACK_LIMIT, format_row, mnemonic, mnemonic_description,
};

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
const ICON_STEP_NO: char = '\u{e042}';
const ICON_RESET: char = '\u{f053}';
const ICON_BREAKPOINT: char = '\u{e153}';
use crate::sim::MuuMachine;

// Geometry recovered from `uu_TFORMPERFORATOR000002.dfm`. The native window is
// resizable, so these are fixed logical widths (as in the original form).
const TABLE_W: f32 = 489.0;
const ROW_H: f32 = 19.0;
const HEADER_H: f32 = 18.0;
const COL_W: [f32; 13] = [
    30.0, 80.0, 55.0, 45.0, 20.0, 40.0, 25.0, 45.0, 35.0, 20.0, 25.0, 35.0, 34.0,
];
const GROUP_W: [f32; 6] = [30.0, 80.0, 55.0, 105.0, 105.0, 114.0];
const GROUP_T: [&str; 6] = [
    "№",
    "Шина данных",
    "Код МИ",
    "Упр. признаками",
    "Упр. сигналы",
    "Признаки",
];
const FIELD_T: [&str; 13] = [
    "МК", "D11 - D0", "I3 - I0", "A1 A0", "U", "^CCE", "C0", "^RLD", "^OE", "Z", "F3", "OVR", "C4",
];

const HEADER_BG: Color32 = Color32::from_rgb(238, 238, 238);
const HEADER_LINE: Color32 = Color32::from_rgb(196, 196, 196);
const HEADER_FG: Color32 = Color32::from_rgb(45, 45, 45);
const STRIPE_BG: Color32 = Color32::from_rgb(247, 248, 250);
const SELECTED_BG: Color32 = Color32::from_rgb(213, 232, 252);
const CURRENT_BG: Color32 = Color32::from_rgb(255, 244, 206);
const HELP_BG: Color32 = Color32::from_rgb(245, 246, 248);
const PANEL_BG: Color32 = Color32::from_rgb(250, 250, 250);
const VALUE_BG: Color32 = Color32::from_rgb(236, 239, 241);
const ROW_FG: Color32 = Color32::from_rgb(35, 35, 35);
const DIM_FG: Color32 = Color32::from_rgb(150, 150, 150);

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
        // Same order as the original 3×5 speed-button block: file/edit row,
        // save/edit row, then breakpoint/reset on the third row.
        ui.spacing_mut().button_padding = egui::vec2(2.0, 2.0);
        egui::Grid::new("muu_toolbar")
            .spacing([0.0, 2.0])
            .min_col_width(25.0)
            .max_col_width(25.0)
            .show(ui, |ui| {
                if tool_button(ui, ICON_OPEN, BLUE, "Открыть файл с микропрограммой\nЧтение микропрограммы из файла в окно редактирования", true).clicked() {
                    self.open();
                }
                if tool_button(ui, ICON_COPY, GREEN, "Копировать в буфер\nКопировать выделенную часть микропрограммы в буфер", true).clicked() {
                    self.copy();
                }
                if tool_button(ui, ICON_PASTE, GREEN, "Вставить из буфера\nВставка части микропрограммы из буфера в текущую позицию", true).clicked() {
                    self.paste();
                }
                if tool_button(ui, ICON_PLAY, EXEC, "Выполнить микропрограмму", self.mode == Mode::Run).clicked() {
                    self.running = true;
                    self.last_tick = Instant::now();
                }
                if tool_button(ui, ICON_PAUSE, STOP, "Остановить выполнение микропрограммы", self.mode == Mode::Run).clicked() {
                    self.running = false;
                }
                ui.end_row();

                if tool_button(ui, ICON_SAVE, BLUE, "Сохранить микропрограмму\nЗаписать микропрограмму из окна редактирования в файл", true).clicked() {
                    self.save(false);
                }
                if tool_button(ui, ICON_CUT, RED, "Вырезать в буфер\nВырезать выделенную часть микропрограммы в буфер", true).clicked() {
                    self.cut();
                }
                if tool_button(ui, ICON_CLEAR, RED, "Очистить выделенное\nОбнулить выделенную часть микропрограммы", true).clicked() {
                    self.clear();
                }
                if tool_button(ui, ICON_STEP, EXEC, "Выполнить микрокоманду\nВыполнить микрокоманду с автоматическим переходом к следующей", self.mode == Mode::Run).clicked() {
                    self.step();
                }
                if tool_button(ui, ICON_STEP_NO, EXEC, "Выполнить микрокоманду без перехода к следующей\nВыполнить микрокоманду без автоматического перехода к следующей", self.mode == Mode::Run).clicked() {
                    self.step_without_transition();
                }
                ui.end_row();

                ui.allocate_space(egui::vec2(25.0, 25.0));
                ui.allocate_space(egui::vec2(25.0, 25.0));
                ui.allocate_space(egui::vec2(25.0, 25.0));
                if tool_button(ui, ICON_BREAKPOINT, STOP, "Точка останова\nПоставить точку останова в текущей позиции", true).clicked() {
                    self.toggle_breakpoint();
                }
                if tool_button(ui, ICON_RESET, AMBER, "Сброс\nСброс", self.mode == Mode::Run).clicked() {
                    self.reset();
                }
                ui.end_row();
            });
    }

    fn headers(&mut self, ui: &mut egui::Ui) {
        ui.horizontal(|ui| {
            ui.spacing_mut().item_spacing.x = 0.0;
            for (width, title) in GROUP_W.iter().zip(GROUP_T) {
                header_cell(ui, *width, title, true);
            }
        });
        ui.horizontal(|ui| {
            ui.spacing_mut().item_spacing.x = 0.0;
            for (index, (width, title)) in COL_W.iter().zip(FIELD_T).enumerate() {
                header_cell(ui, *width, title, false).on_hover_text(field_hint(index));
            }
        });
    }

    fn table(&mut self, ui: &mut egui::Ui, height: f32) {
        // Input mode: the whole 64-row table. Execution mode: the original
        // MKMemo is squeezed to a single visible line (`MKMemo1.Height` = 25),
        // so show just the microcommand that is about to run.
        if self.mode == Mode::Edit {
            egui::ScrollArea::vertical()
                .id_salt("muu_table")
                .max_height(height)
                .auto_shrink([false, false])
                .show(ui, |ui| {
                    ui.set_width(TABLE_W);
                    for addr in 0..ROWS {
                        self.table_row(ui, addr, true);
                    }
                });
        } else {
            let addr = self.machine.pc as usize;
            ui.scope(|ui| {
                ui.set_width(TABLE_W);
                self.table_row(ui, addr, false);
            });
        }
        self.scroll_to_current = false;
    }

    fn table_row(&mut self, ui: &mut egui::Ui, addr: usize, editable: bool) {
        let command = self.machine.program.commands[addr];
        let is_current = self.machine.pc as usize == addr;
        let is_selected = self.selected == addr;
        let is_break = self.machine.breakpoints.contains(&(addr as u16));
        let fill = if is_selected {
            SELECTED_BG
        } else if is_current {
            CURRENT_BG
        } else if addr.is_multiple_of(2) {
            STRIPE_BG
        } else {
            Color32::TRANSPARENT
        };

        let response = egui::Frame::new()
            .fill(fill)
            .inner_margin(egui::Margin::symmetric(0, 0))
            .show(ui, |ui| {
                ui.spacing_mut().item_spacing.x = 0.0;
                ui.horizontal(|ui| {
                    // Address cell: click selects, double click toggles a
                    // breakpoint (the original toolbar button still works).
                    let marker = if is_break {
                        "●"
                    } else if is_current {
                        "▶"
                    } else {
                        " "
                    };
                    let address = format!("{marker}{addr:02o}");
                    let (rect, address_response) =
                        ui.allocate_exact_size(egui::vec2(COL_W[0], ROW_H), egui::Sense::click());
                    ui.painter().text(
                        rect.center(),
                        egui::Align2::CENTER_CENTER,
                        address,
                        egui::FontId::monospace(12.0),
                        if is_break {
                            Color32::from_rgb(180, 0, 0)
                        } else {
                            ROW_FG
                        },
                    );
                    if address_response.clicked() {
                        self.selected = addr;
                    }
                    if address_response.double_clicked() {
                        self.selected = addr;
                        self.toggle_breakpoint();
                    }

                    match command {
                        Some(mut cmd) => {
                            if editable {
                                let changed = edit_cells(ui, &mut cmd);
                                if changed {
                                    self.machine.program.commands[addr] = Some(cmd);
                                    self.machine.program.dirty = true;
                                }
                            } else {
                                read_cells(ui, cmd);
                            }
                        }
                        None => {
                            for width in &COL_W[1..12] {
                                cell_text(ui, *width, ".", DIM_FG);
                            }
                            if editable {
                                let response = ui.add_sized(
                                    [COL_W[12], ROW_H],
                                    egui::Button::new("+").frame(false),
                                );
                                if response
                                    .on_hover_text("Создать микрокоманду в этой строке")
                                    .clicked()
                                {
                                    self.machine.program.commands[addr] =
                                        Some(MuuCommand::default());
                                    self.machine.program.dirty = true;
                                    self.selected = addr;
                                }
                            } else {
                                cell_text(ui, COL_W[12], ".", DIM_FG);
                            }
                        }
                    }
                });
            })
            .response
            .interact(egui::Sense::click());

        if response.clicked() {
            self.selected = addr;
        }
        if is_current && self.scroll_to_current {
            response.scroll_to_me(Some(egui::Align::Center));
        }
        response.context_menu(|ui| {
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
            ui.separator();
            if ui.button("Удалить строку").clicked() {
                self.delete();
                ui.close();
            }
        });
    }

    fn comment_row(&mut self, ui: &mut egui::Ui, addr: usize) {
        ui.horizontal(|ui| {
            ui.label(RichText::new(format!("Комментарий к МК {addr:02o}:")).strong());
            let response = ui.add_sized(
                [ui.available_width(), 22.0],
                egui::TextEdit::singleline(self.machine.program.comment_mut(addr))
                    .hint_text("Комментарии к микрокоманде"),
            );
            if response.changed() {
                self.machine.program.dirty = true;
            }
        });
    }

    fn help_row(&mut self, ui: &mut egui::Ui, addr: usize) {
        let command = self.machine.program.commands[addr];
        let (first, second, third) = match command {
            Some(cmd) => {
                let condition = if cmd.cce {
                    "безусловно".to_string()
                } else {
                    format!(
                        "{}{} = {}",
                        if cmd.u { "" } else { "^" },
                        crate::format::Flags::name(cmd.a),
                        cmd.u as u8
                    )
                };
                let effect = match cmd.i {
                    0 => "РСМК := 0, стек очищается".to_string(),
                    4 => format!("РА/СЦ := {:04o}", cmd.d),
                    12 => format!("РА/СЦ := {:04o}", cmd.d),
                    2 | 3 | 6 | 7 | 9 => format!("переход на {:04o}", cmd.d),
                    _ => "инкремент РСМК".to_string(),
                };
                (
                    format!("МК: {} — {}", cmd.mnemonic(), mnemonic_description(cmd.i)),
                    format!("Условие: {condition}"),
                    effect,
                )
            }
            None => (
                format!("МК {addr:02o}: не задана"),
                "Условие: —".to_string(),
                "Нет микрокоманды".to_string(),
            ),
        };
        egui::Frame::new()
            .fill(HELP_BG)
            .stroke(egui::Stroke::new(1.0, HEADER_LINE))
            .corner_radius(3)
            .inner_margin(egui::Margin::symmetric(7, 3))
            .show(ui, |ui| {
                ui.horizontal(|ui| {
                    ui.label(RichText::new(first).size(12.0));
                    ui.label(RichText::new("│").color(HEADER_LINE));
                    ui.label(RichText::new(second).size(12.0));
                    ui.label(RichText::new("│").color(HEADER_LINE));
                    ui.label(RichText::new(third).size(12.0).color(DIM_FG));
                });
            });
    }

    fn status_bar(&mut self, ui: &mut egui::Ui) {
        // Original TStatusBar1 panels: 380 px hint, 170 px mode, 50 px speed.
        // Paint them from one rect so they can never wrap onto extra lines.
        let mode_text = match self.mode {
            Mode::Edit => "Ввод микрокоманд",
            Mode::Run => "Выполнение микрокоманд",
        };
        let speed_text = speed_text(self.speed);
        let width = ui.available_width();
        let (rect, _) = ui.allocate_exact_size(egui::vec2(width, 18.0), egui::Sense::hover());
        let mode_w = 170.0_f32.min(rect.width() * 0.4);
        let speed_w = 50.0_f32.min(rect.width() * 0.15);
        let hint_w = (rect.width() - mode_w - speed_w).max(60.0);
        let p0 = egui::Rect::from_min_size(rect.min, egui::vec2(hint_w, rect.height()));
        let p1 = egui::Rect::from_min_size(
            egui::pos2(p0.right(), rect.top()),
            egui::vec2(mode_w, rect.height()),
        );
        let p2 = egui::Rect::from_min_size(
            egui::pos2(p1.right(), rect.top()),
            egui::vec2((rect.right() - p1.right()).max(1.0), rect.height()),
        );
        draw_status_panel(ui, p0, &self.status, egui::Align::Min);
        draw_status_panel(ui, p1, mode_text, egui::Align::Center);
        draw_status_panel(ui, p2, speed_text, egui::Align::Center);
    }

    fn execution_panel(&mut self, ui: &mut egui::Ui) {
        let before = self.machine.before.clone();
        let after = self.machine.after.clone();
        let executed = self.machine.trace.last().map(|entry| {
            entry
                .command
                .map(|c| format_row(entry.pc as usize, c))
                .unwrap_or_else(|| format!("{:02o}: не задана", entry.pc))
        });
        egui::Frame::new()
            .fill(PANEL_BG)
            .stroke(egui::Stroke::new(1.0, HEADER_LINE))
            .corner_radius(3)
            .inner_margin(egui::Margin::symmetric(6, 4))
            .show(ui, |ui| {
                ui.set_width(ui.available_width());
                ui.horizontal(|ui| {
                    ui.label(RichText::new("Выполненная МК:").strong().size(12.0));
                    ui.monospace(executed.unwrap_or_else(|| "—".to_string()));
                });
                ui.separator();
                ui.columns(2, |columns| {
                    state_column(
                        &mut columns[0],
                        "До выполнения микрокоманды",
                        "Состояние регистров и шин УУ до выполнения микрокоманды",
                        &before,
                    );
                    state_column(
                        &mut columns[1],
                        "После выполнения микрокоманды",
                        "Состояние регистров и шин УУ после выполнения микрокоманды",
                        &after,
                    );
                });
            });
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

const BLUE: Color32 = Color32::from_rgb(43, 87, 154);
const GREEN: Color32 = Color32::from_rgb(46, 125, 50);
const RED: Color32 = Color32::from_rgb(198, 40, 40);
const EXEC: Color32 = Color32::from_rgb(27, 127, 59);
const STOP: Color32 = Color32::from_rgb(183, 28, 28);
const AMBER: Color32 = Color32::from_rgb(178, 106, 0);

fn material_font(size: f32) -> egui::FontId {
    egui::FontId::new(size, egui::FontFamily::Name("material".into()))
}

fn tool_button(
    ui: &mut egui::Ui,
    glyph: char,
    color: Color32,
    tooltip: &str,
    enabled: bool,
) -> egui::Response {
    let response = ui.add_enabled(
        enabled,
        egui::Button::new(
            RichText::new(glyph.to_string())
                .font(material_font(18.0))
                .color(color),
        )
        .min_size(egui::vec2(25.0, 25.0)),
    );
    response.on_hover_text(tooltip)
}

fn header_cell(ui: &mut egui::Ui, width: f32, text: &str, group: bool) -> egui::Response {
    let (rect, response) =
        ui.allocate_exact_size(egui::vec2(width, HEADER_H), egui::Sense::hover());
    ui.painter().rect_filled(rect, 0.0, HEADER_BG);
    ui.painter().rect_stroke(
        rect,
        0.0,
        egui::Stroke::new(1.0, HEADER_LINE),
        egui::StrokeKind::Inside,
    );
    ui.painter().text(
        rect.center(),
        egui::Align2::CENTER_CENTER,
        text,
        egui::FontId::proportional(if group { 11.5 } else { 10.5 }),
        HEADER_FG,
    );
    response
}

fn field_hint(index: usize) -> &'static str {
    match index {
        0 => "Номер микрокоманды (восьмеричный адрес)",
        1 => "D11…D0 — 12-разрядное данное/адрес",
        2 => "I3…I0 — код микроинструкции (щелчок по значению меняет код)",
        3 => "A1 A0 — выбор признака: Z, F3, OVR, C4",
        4 => "U — ожидаемая полярность признака",
        5 => "^CCE — безусловное выполнение",
        6 => "C0 — счётчик/продолжение",
        7 => "^RLD — загрузка регистра",
        8 => "^OE — выдача адреса на шину Y (активный низкий)",
        9 => "Z — признак нуля",
        10 => "F3 — признак F3",
        11 => "OVR — переполнение",
        12 => "C4 — признак C4",
        _ => "",
    }
}

fn cell_text(ui: &mut egui::Ui, width: f32, text: &str, color: Color32) {
    let (rect, _) = ui.allocate_exact_size(egui::vec2(width, ROW_H), egui::Sense::hover());
    ui.painter().text(
        rect.center(),
        egui::Align2::CENTER_CENTER,
        text,
        egui::FontId::monospace(12.0),
        color,
    );
}

fn read_cells(ui: &mut egui::Ui, cmd: MuuCommand) {
    let values = [
        format!("{:04o}", cmd.d),
        format!("{:04b}", cmd.i),
        format!("{:02b}", cmd.a),
        (cmd.u as u8).to_string(),
        (cmd.cce as u8).to_string(),
        (cmd.c0 as u8).to_string(),
        (cmd.rld as u8).to_string(),
        (cmd.oe as u8).to_string(),
        (cmd.flags.z as u8).to_string(),
        (cmd.flags.f3 as u8).to_string(),
        (cmd.flags.ovr as u8).to_string(),
        (cmd.flags.c4 as u8).to_string(),
    ];
    for (width, value) in COL_W[1..].iter().zip(values) {
        cell_text(ui, *width, &value, ROW_FG);
    }
}

fn edit_cells(ui: &mut egui::Ui, cmd: &mut MuuCommand) -> bool {
    let mut changed = false;
    changed |= ui
        .add_sized(
            [COL_W[1], ROW_H],
            egui::DragValue::new(&mut cmd.d)
                .range(0..=0o7777)
                .speed(1.0)
                .custom_formatter(|n, _| format!("{:04o}", n as u16))
                .custom_parser(|text| u16::from_str_radix(text.trim(), 8).ok().map(|v| v as f64)),
        )
        .changed();

    let i_response = ui.add_sized(
        [COL_W[2], ROW_H],
        egui::DragValue::new(&mut cmd.i)
            .range(0..=15u8)
            .speed(0.2)
            .custom_formatter(|n, _| format!("{:04b}", n as u8))
            .custom_parser(|text| u8::from_str_radix(text.trim(), 2).ok().map(|v| v as f64)),
    );
    i_response.clone().on_hover_text(format!(
        "{} — {}",
        mnemonic(cmd.i),
        mnemonic_description(cmd.i)
    ));
    changed |= i_response.changed();

    let a_response = ui.add_sized(
        [COL_W[3], ROW_H],
        egui::DragValue::new(&mut cmd.a)
            .range(0..=3u8)
            .speed(0.2)
            .custom_formatter(|n, _| format!("{:02b}", n as u8))
            .custom_parser(|text| u8::from_str_radix(text.trim(), 2).ok().map(|v| v as f64)),
    );
    a_response
        .clone()
        .on_hover_text(crate::format::Flags::name(cmd.a));
    changed |= a_response.changed();

    let bits: [(&mut bool, f32); 9] = [
        (&mut cmd.u, COL_W[4]),
        (&mut cmd.cce, COL_W[5]),
        (&mut cmd.c0, COL_W[6]),
        (&mut cmd.rld, COL_W[7]),
        (&mut cmd.oe, COL_W[8]),
        (&mut cmd.flags.z, COL_W[9]),
        (&mut cmd.flags.f3, COL_W[10]),
        (&mut cmd.flags.ovr, COL_W[11]),
        (&mut cmd.flags.c4, COL_W[12]),
    ];
    for (value, width) in bits {
        changed |= ui
            .add_sized([width, ROW_H], egui::Checkbox::without_text(value))
            .changed();
    }
    changed
}

fn format12(value: u16) -> String {
    let value = value & 0x0FFF;
    format!("{value:012b}  {value:04o}")
}

fn signals(command: Option<MuuCommand>, stack_len: usize) -> (u8, u8, u8, u8) {
    let (pe, me, ve) = match command.map(|c| c.i) {
        Some(2) => (1, 0, 1), // JMAP drives the ПНА address
        Some(6) => (1, 1, 0), // CJV drives the ПВА address
        _ => (0, 1, 1),       // default: РМК outputs enabled (^PE = 0)
    };
    let fl = if stack_len >= STACK_LIMIT { 0 } else { 1 };
    (pe, me, ve, fl)
}

fn state_column(ui: &mut egui::Ui, title: &str, tooltip: &str, snapshot: &crate::sim::Snapshot) {
    ui.vertical(|ui| {
        egui::Frame::new()
            .fill(HEADER_BG)
            .stroke(egui::Stroke::new(1.0, HEADER_LINE))
            .inner_margin(egui::Margin::symmetric(4, 2))
            .show(ui, |ui| {
                ui.set_width(ui.available_width());
                ui.vertical_centered(|ui| {
                    ui.label(RichText::new(title).strong().size(11.5))
                        .on_hover_text(tooltip);
                });
            });

        let d = snapshot.command.map(|c| c.d).unwrap_or(0);
        value_row(ui, "Шина D:", &format12(d));
        value_row(ui, "Шина Y:", &format12(snapshot.y));

        let (pe, me, ve, fl) = signals(snapshot.command, snapshot.stack.len());
        ui.horizontal(|ui| {
            ui.label(RichText::new("Состояние:").size(11.5));
            signal_box(ui, "^PE", pe, "Разрешение выходов РМК");
            signal_box(ui, "^ME", me, "Разрешение выходов ПНА");
            signal_box(ui, "^VE", ve, "Разрешение выходов ПВА");
            signal_box(ui, "^FL", fl, "Признак переполнения стека");
        });

        value_row(ui, "РСМК:", &format12(snapshot.pc));
        value_row(ui, "РА/СЦ:", &format12(snapshot.ra_sc));

        ui.label(RichText::new("Стек").strong().size(11.5));
        for i in 0..STACK_LIMIT {
            let value = snapshot
                .stack
                .get(i)
                .map(|v| format12(*v))
                .unwrap_or_else(|| "............  ....".to_string());
            ui.horizontal(|ui| {
                ui.add_sized(
                    [18.0, 17.0],
                    egui::Label::new(RichText::new(format!("{}.", i + 1)).size(11.0)),
                );
                egui::Frame::new()
                    .fill(VALUE_BG)
                    .inner_margin(egui::Margin::symmetric(4, 0))
                    .show(ui, |ui| {
                        ui.monospace(RichText::new(value).size(12.0));
                    });
            });
        }
    });
}

fn value_row(ui: &mut egui::Ui, label: &str, value: &str) {
    ui.horizontal(|ui| {
        ui.add_sized(
            [66.0, 20.0],
            egui::Label::new(RichText::new(label).size(11.5)),
        );
        egui::Frame::new()
            .fill(VALUE_BG)
            .inner_margin(egui::Margin::symmetric(5, 1))
            .show(ui, |ui| {
                ui.monospace(RichText::new(value).size(12.0));
            });
    });
}

fn signal_box(ui: &mut egui::Ui, label: &str, value: u8, tooltip: &str) {
    ui.add_space(2.0);
    ui.label(RichText::new(label).size(10.5).color(DIM_FG))
        .on_hover_text(tooltip);
    egui::Frame::new()
        .fill(VALUE_BG)
        .inner_margin(egui::Margin::symmetric(3, 0))
        .show(ui, |ui| {
            ui.monospace(RichText::new(value.to_string()).size(11.0));
        });
}

fn speed_text(speed: Speed) -> &'static str {
    match speed {
        Speed::High => "Скорость 1",
        Speed::Medium => "Скорость 2",
        Speed::Low => "Скорость 3",
    }
}

fn draw_status_panel(ui: &egui::Ui, rect: egui::Rect, text: &str, align: egui::Align) {
    ui.painter().rect_filled(rect, 0.0, HEADER_BG);
    ui.painter().rect_stroke(
        rect,
        0.0,
        egui::Stroke::new(1.0, HEADER_LINE),
        egui::StrokeKind::Inside,
    );
    let (pos, anchor) = match align {
        egui::Align::Min => (
            egui::pos2(rect.left() + 6.0, rect.center().y),
            egui::Align2::LEFT_CENTER,
        ),
        _ => (rect.center(), egui::Align2::CENTER_CENTER),
    };
    ui.painter().text(
        pos,
        anchor,
        text,
        egui::FontId::proportional(11.5),
        HEADER_FG,
    );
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
        });

        egui::Panel::bottom("muu_status").show(ui, |ui| {
            self.status_bar(ui);
        });

        let edit_before = if self.mode == Mode::Edit {
            Some(self.machine.program.clone())
        } else {
            None
        };
        egui::CentralPanel::default().show(ui, |ui| {
            let edit = self.mode == Mode::Edit;
            // Input pane: the original toolbar block sits to the left of the
            // microprogram table (HeaderControl1 starts at x = 139).
            ui.horizontal_top(|ui| {
                ui.vertical(|ui| {
                    ui.set_width(150.0);
                    self.toolbar(ui);
                });
                // A plain `ui.separator()` inside a horizontal layout expands to
                // the full available height and would push the execution panel
                // off-screen; draw a toolbar-height divider instead.
                let (sep, _) = ui.allocate_exact_size(egui::vec2(8.0, 84.0), egui::Sense::hover());
                ui.painter().vline(
                    sep.center().x,
                    sep.y_range(),
                    egui::Stroke::new(1.0, HEADER_LINE),
                );
                ui.vertical(|ui| {
                    ui.set_width(TABLE_W);
                    self.headers(ui);
                    let table_h = if edit {
                        (ui.available_height() - 86.0).max(ROW_H * 6.0)
                    } else {
                        ROW_H + 2.0
                    };
                    self.table(ui, table_h);
                    let addr = if edit {
                        self.selected
                    } else {
                        self.machine.pc as usize
                    };
                    self.comment_row(ui, addr);
                    self.help_row(ui, addr);
                });
            });
            if !edit {
                ui.add_space(2.0);
                self.execution_panel(ui);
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
