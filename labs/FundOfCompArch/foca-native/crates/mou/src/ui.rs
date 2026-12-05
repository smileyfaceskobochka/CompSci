//! egui front-end for the operational-unit simulator.
//!
//! The layout follows `ou_TFORMPERFORATOR000001.dfm`: a 5×3 toolbar block on
//! the left, a 480 px two-row header + 64-row table on the right, the comment
//! and decoding rows, and a two-column «До/После» execution panel with the
//! R0..R15 register file, buses D/Y/PQ, shift signals and F7/Z/OVR/C8.

use std::time::{Duration, Instant};

use eframe::egui;
use egui::{Color32, FontData, FontDefinitions, FontFamily, RichText};

use crate::format::{MouCommand, MouProgram, REGS, ROWS, format_row, parse_bits};
use crate::sim::{MouFlags, MouMachine, Snapshot, TraceEntry};

// Google Material Design Icons (Apache-2.0), same codepoints as `foca-muu`.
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

const TABLE_W: f32 = 480.0;
const ROW_H: f32 = 19.0;
const HEADER_H: f32 = 17.0;

const COL_W: [f32; 11] = [
    30.0, 40.0, 40.0, 40.0, 85.0, 45.0, 45.0, 35.0, 35.0, 35.0, 50.0,
];
const GROUP_W: [f32; 6] = [30.0, 120.0, 85.0, 45.0, 45.0, 155.0];
const GROUP_T: [&str; 6] = [
    "№",
    "Код микрокоманды",
    "Шина данных",
    "Адрес",
    "Адрес",
    "Управляющие сигналы",
];
const FIELD_T: [&str; 11] = [
    "МК", "I8 - I6", "I5 - I3", "I2 - I0", "D", "A", "B", "C0", "^OE", "SC1", "SC0",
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
const BLUE: Color32 = Color32::from_rgb(43, 87, 154);
const GREEN: Color32 = Color32::from_rgb(46, 125, 50);
const RED: Color32 = Color32::from_rgb(198, 40, 40);
const EXEC: Color32 = Color32::from_rgb(27, 127, 59);
const STOP: Color32 = Color32::from_rgb(183, 28, 28);
const AMBER: Color32 = Color32::from_rgb(178, 106, 0);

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
            Speed::High => Duration::from_millis(100),
            Speed::Medium => Duration::from_millis(500),
            Speed::Low => Duration::from_millis(1000),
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

pub struct MouApp {
    machine: MouMachine,
    mode: Mode,
    selected: usize,
    clipboard: Option<Option<MouCommand>>,
    running: bool,
    speed: Speed,
    last_tick: Instant,
    status: String,
    show_about: bool,
    show_trace: bool,
    show_help: bool,
    undo: Vec<MouProgram>,
    redo: Vec<MouProgram>,
    toast: Option<Toast>,
    confirm_close: bool,
    scroll_to_current: bool,
}

impl MouApp {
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
            machine: MouMachine::default(),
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
            undo: Vec::new(),
            redo: Vec::new(),
            toast: None,
            confirm_close: false,
            scroll_to_current: true,
        };
        if let Some(path) = initial {
            match MouProgram::load(&path) {
                Ok(program) => {
                    let note = program.migration_note();
                    app.machine = MouMachine::load(program);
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

    fn push_undo(&mut self, before: MouProgram) {
        self.redo.clear();
        self.undo.push(before);
        if self.undo.len() > 100 {
            self.undo.remove(0);
        }
    }

    fn undo(&mut self) {
        if let Some(program) = self.undo.pop() {
            let current = self.machine.program.clone();
            self.redo.push(current);
            self.machine.program = program;
            self.machine.program.dirty = true;
            self.notify(ToastKind::Info, "Отменено");
        }
    }

    fn redo(&mut self) {
        if let Some(program) = self.redo.pop() {
            let current = self.machine.program.clone();
            self.undo.push(current);
            self.machine.program = program;
            self.machine.program.dirty = true;
            self.notify(ToastKind::Info, "Повторено");
        }
    }

    fn handle_shortcuts(&mut self, ctx: &egui::Context) {
        let input = ctx.input(|i| i.clone());
        if input.modifiers.command && input.key_pressed(egui::Key::O) {
            self.open();
        }
        if input.modifiers.command && input.key_pressed(egui::Key::S) {
            self.save(input.modifiers.shift);
        }
        if input.modifiers.command && input.key_pressed(egui::Key::Z) {
            self.undo();
        }
        if input.modifiers.command && input.key_pressed(egui::Key::Y) {
            self.redo();
        }
        if input.modifiers.command && input.key_pressed(egui::Key::E) {
            self.toggle_mode();
        }
        if input.key_pressed(egui::Key::F5) {
            self.running = !self.running;
            self.last_tick = Instant::now();
        }
        if input.key_pressed(egui::Key::F7) {
            self.step_without_transition();
        }
        if input.key_pressed(egui::Key::F8) {
            self.step();
        }
        if input.key_pressed(egui::Key::F9) {
            self.toggle_breakpoint();
        }
        if input.key_pressed(egui::Key::F11) {
            self.show_trace = true;
        }
    }

    fn toggle_mode(&mut self) {
        self.mode = if self.mode == Mode::Run {
            Mode::Edit
        } else {
            Mode::Run
        };
    }

    fn open(&mut self) {
        let Some(path) = rfd::FileDialog::new()
            .add_filter("Микропрограмма ОУ", &["mou"])
            .pick_file()
        else {
            return;
        };
        match MouProgram::load(&path) {
            Ok(program) => {
                let note = program.migration_note();
                self.machine = MouMachine::load(program);
                self.mode = Mode::Run;
                self.running = false;
                self.selected = 0;
                self.undo.clear();
                self.redo.clear();
                self.notify(
                    ToastKind::Success,
                    note.unwrap_or_else(|| format!("Открыт {}", path.display())),
                );
            }
            Err(err) => self.notify(ToastKind::Error, format!("Ошибка открытия: {err:#}")),
        }
    }

    fn save(&mut self, save_as: bool) {
        let path = if save_as || self.machine.program.path.is_none() {
            rfd::FileDialog::new()
                .add_filter("Микропрограмма ОУ", &["mou"])
                .set_file_name("program.mou")
                .save_file()
        } else {
            self.machine.program.path.clone()
        };
        let Some(path) = path else { return };
        self.machine.program.registers = self.machine.regs;
        match self.machine.program.save(&path) {
            Ok(()) => self.notify(ToastKind::Success, format!("Сохранено {}", path.display())),
            Err(err) => self.notify(ToastKind::Error, format!("Ошибка записи: {err:#}")),
        }
    }

    fn save_report(&mut self) {
        let Some(path) = rfd::FileDialog::new()
            .add_filter("Текстовый отчет", &["txt"])
            .set_file_name("otchet-ou.txt")
            .save_file()
        else {
            return;
        };
        self.machine.program.registers = self.machine.regs;
        let mut report = String::new();
        report.push_str("Отчет по лабораторной работе\n");
        report.push_str("Имитатор операционного устройства (foca-mou)\n\n");
        report.push_str(&format!("Текущая МК: {:02o}\n", self.machine.line));
        report.push_str(&format!(
            "F7={} Z={} OVR={} C8={}\n",
            self.machine.flags.f7 as u8,
            self.machine.flags.z as u8,
            self.machine.flags.ovr as u8,
            self.machine.flags.c8 as u8
        ));
        report.push_str("Регистры:\n");
        for (i, value) in self.machine.regs.iter().enumerate() {
            report.push_str(&format!("  R{i:<2} = {value:08b}\n"));
        }
        report.push_str(&format!("Q  = {:08b}\n", self.machine.q));
        report.push_str("\nМикропрограмма:\n");
        report.push_str(&String::from_utf8_lossy(&self.machine.program.to_bytes()));
        report.push_str("\nТрасса:\n");
        for entry in self.machine.trace.iter().rev().take(200).rev() {
            report.push_str(&format!(
                "{:4} МК={:02o} {:>22} -> {:02o}\n",
                entry.step,
                entry.line,
                entry
                    .command
                    .map(|c| c.to_string())
                    .unwrap_or_else(|| "—".into()),
                entry.next_line,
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
        self.machine.step();
        self.selected = self.machine.line;
        self.scroll_to_current = true;
        if self.machine.breakpoints.contains(&self.machine.line) {
            self.running = false;
            self.notify(
                ToastKind::Warn,
                format!("Точка останова: МК {:02o}", self.machine.line),
            );
        }
    }

    fn step_without_transition(&mut self) {
        self.machine.step_without_transition();
        self.selected = self.machine.line;
    }

    fn reset(&mut self) {
        self.machine.reset();
        self.running = false;
        self.selected = 0;
        self.scroll_to_current = true;
        self.notify(ToastKind::Info, "Сброс");
    }

    fn copy(&mut self) {
        self.clipboard = Some(self.machine.program.commands[self.selected]);
        self.notify(ToastKind::Info, "Скопировано");
    }

    fn paste(&mut self) {
        if let Some(command) = self.clipboard {
            self.machine.program.commands[self.selected] = command;
            self.machine.program.dirty = true;
        }
    }

    fn cut(&mut self) {
        self.copy();
        self.clear();
    }

    fn clear(&mut self) {
        self.machine.program.commands[self.selected] = None;
        self.machine.program.dirty = true;
    }

    fn insert_empty(&mut self) {
        if self.selected + 1 < ROWS {
            self.machine
                .program
                .commands
                .copy_within(self.selected..ROWS - 1, self.selected + 1);
            self.machine.program.commands[self.selected] = None;
            self.machine.program.dirty = true;
            self.notify(ToastKind::Info, "Вставлена пустая строка");
        }
    }

    fn delete(&mut self) {
        if self.selected + 1 < ROWS {
            self.machine
                .program
                .commands
                .copy_within(self.selected + 1..ROWS, self.selected);
            self.machine.program.commands[ROWS - 1] = None;
        } else {
            self.machine.program.commands[self.selected] = None;
        }
        self.machine.program.dirty = true;
    }

    fn toggle_breakpoint(&mut self) {
        let line = if self.mode == Mode::Run {
            self.machine.line
        } else {
            self.selected
        };
        if !self.machine.breakpoints.remove(&line) {
            self.machine.breakpoints.insert(line);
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
                    self.toggle_mode();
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
                if ui.button("Окно трассировки").clicked() {
                    self.show_trace = true;
                    ui.close();
                }
                if ui.button("Краткая справка").clicked() {
                    self.show_help = true;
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
        ui.spacing_mut().button_padding = egui::vec2(2.0, 2.0);
        egui::Grid::new("mou_toolbar")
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
                if tool_button(ui, ICON_RESET, AMBER, "Сброс", self.mode == Mode::Run).clicked() {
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
        if self.mode == Mode::Edit {
            egui::ScrollArea::vertical()
                .id_salt("mou_table")
                .max_height(height)
                .auto_shrink([false, false])
                .show(ui, |ui| {
                    ui.set_width(TABLE_W);
                    for addr in 0..ROWS {
                        self.table_row(ui, addr, true);
                    }
                });
        } else {
            let addr = self.machine.line;
            ui.scope(|ui| {
                ui.set_width(TABLE_W);
                self.table_row(ui, addr, false);
            });
        }
        self.scroll_to_current = false;
    }

    fn table_row(&mut self, ui: &mut egui::Ui, addr: usize, editable: bool) {
        let command = self.machine.program.commands[addr];
        let is_current = self.machine.line == addr;
        let is_selected = self.selected == addr;
        let is_break = self.machine.breakpoints.contains(&addr);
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
                    let marker = if is_break {
                        "●"
                    } else if is_current {
                        "▶"
                    } else {
                        " "
                    };
                    let (rect, address_response) =
                        ui.allocate_exact_size(egui::vec2(COL_W[0], ROW_H), egui::Sense::click());
                    ui.painter().text(
                        rect.center(),
                        egui::Align2::CENTER_CENTER,
                        format!("{marker}{addr:02o}"),
                        egui::FontId::monospace(12.0),
                        if is_break { RED } else { ROW_FG },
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
                                if edit_cells(ui, &mut cmd) {
                                    self.machine.program.commands[addr] = Some(cmd);
                                    self.machine.program.dirty = true;
                                }
                            } else {
                                read_cells(ui, cmd);
                            }
                        }
                        None => {
                            for width in &COL_W[1..] {
                                cell_text(ui, *width, ".", DIM_FG);
                            }
                            if editable {
                                let response = ui.add_sized(
                                    [COL_W[10], ROW_H],
                                    egui::Button::new("+").frame(false),
                                );
                                if response
                                    .on_hover_text("Создать микрокоманду в этой строке")
                                    .clicked()
                                {
                                    self.machine.program.commands[addr] =
                                        Some(MouCommand::default());
                                    self.machine.program.dirty = true;
                                    self.selected = addr;
                                }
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
                self.machine.line = addr;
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
                    .hint_text("Комментарий к микрокоманде"),
            );
            if response.changed() {
                self.machine.program.dirty = true;
            }
        });
    }

    fn help_row(&mut self, ui: &mut egui::Ui, addr: usize) {
        let command = self.machine.program.commands[addr];
        let (first, second) = match command {
            Some(cmd) => (
                format!(
                    "МК {:02o}: источник {} | АЛУ: {} | сдвиг: {} ({})",
                    addr,
                    cmd.src_text(),
                    cmd.alu_text(),
                    cmd.shift_text(),
                    cmd.sc_text()
                ),
                format!(
                    "A = R{}, B = R{}, D = {:08b}, C0 = {}, ^OE = {}, SC = {:02b}",
                    cmd.a, cmd.b, cmd.d, cmd.c0 as u8, cmd.oe as u8, cmd.sc
                ),
            ),
            None => (
                format!("МК {addr:02o}: не задана"),
                "Выберите микрокоманду или создайте новую".to_string(),
            ),
        };
        egui::Frame::new()
            .fill(HELP_BG)
            .stroke(egui::Stroke::new(1.0, HEADER_LINE))
            .corner_radius(3)
            .inner_margin(egui::Margin::symmetric(7, 3))
            .show(ui, |ui| {
                ui.label(RichText::new(first).size(12.0));
                ui.label(RichText::new(second).size(11.5).color(DIM_FG));
            });
    }

    fn status_bar(&mut self, ui: &mut egui::Ui) {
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
        let before = self.machine.before;
        let after = self.machine.after;
        let executed = self.machine.trace.last().map(|entry| {
            entry
                .command
                .map(|c| format_row(entry.line, c))
                .unwrap_or_else(|| format!("{:02o}: не задана", entry.line))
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
                    state_column(&mut columns[0], "До выполнения микрокоманды", &before, None);
                    let changed = state_column(
                        &mut columns[1],
                        "После выполнения микрокоманды",
                        &after,
                        Some(&mut self.machine.regs),
                    );
                    if changed {
                        self.machine.program.dirty = true;
                        self.machine.program.registers = self.machine.regs;
                        for i in 0..REGS {
                            if self.machine.regs[i] != 0 {
                                self.machine.program.reg_enabled[i] = true;
                            }
                        }
                        self.machine.after.regs = self.machine.regs;
                        self.machine.after.valid = true;
                    }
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
                    egui::Grid::new("mou_trace_grid")
                        .striped(true)
                        .show(ui, |ui| {
                            for h in [
                                "Шаг",
                                "МК",
                                "Микрокоманда",
                                "R[A]",
                                "R[B]",
                                "Q",
                                "F7 Z OVR C8",
                            ] {
                                ui.label(RichText::new(h).strong());
                            }
                            ui.end_row();
                            for entry in &self.machine.trace {
                                trace_row(ui, entry);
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
            .resizable(false)
            .show(ctx, |ui| {
                ui.heading("foca-mou");
                ui.label("Имитатор операционного устройства (аналог mou.exe).");
                ui.label("Реализация на Rust/egui, формат .mou совместим с оригиналом.");
            });
        self.show_about = open;
    }

    fn help_window(&mut self, ctx: &egui::Context) {
        let mut open = self.show_help;
        egui::Window::new("Краткая справка")
            .open(&mut open)
            .default_width(520.0)
            .show(ctx, |ui| {
                ui.label("Поля микрокоманды ОУ:");
                ui.label("I8-I6 — режим сдвигателя (0..7)");
                ui.label("I5-I3 — операция АЛУ (0..7)");
                ui.label("I2-I0 — выбор пары операндов");
                ui.label("D — входные данные, A/B — адреса РЗУ");
                ui.label("C0 — перенос, ^OE — разрешение шины Y, SC — вид сдвига");
                ui.separator();
                ui.label("Источники операндов:");
                for (i, name) in crate::format::SOURCE_NAMES.iter().enumerate() {
                    ui.label(format!("  {i:03b} — {name}"));
                }
                ui.separator();
                ui.label("Операции АЛУ:");
                for (i, name) in crate::format::ALU_NAMES.iter().enumerate() {
                    ui.label(format!("  {i:03b} — {name}"));
                }
            });
        self.show_help = open;
    }

    fn close_window(&mut self, ctx: &egui::Context) {
        if !self.confirm_close {
            return;
        }
        egui::Window::new("Несохранённые изменения")
            .collapsible(false)
            .resizable(false)
            .anchor(egui::Align2::CENTER_CENTER, egui::vec2(0.0, 0.0))
            .show(ctx, |ui| {
                ui.label("Микропрограмма изменена. Закрыть без сохранения?");
                ui.horizontal(|ui| {
                    if ui.button("Сохранить и закрыть").clicked() {
                        self.save(false);
                        if !self.machine.program.dirty {
                            ctx.send_viewport_cmd(egui::ViewportCommand::Close);
                        }
                        self.confirm_close = false;
                    }
                    if ui.button("Закрыть без сохранения").clicked() {
                        ctx.send_viewport_cmd(egui::ViewportCommand::Close);
                    }
                    if ui.button("Отмена").clicked() {
                        self.confirm_close = false;
                    }
                });
            });
    }

    fn tick(&mut self, ctx: &egui::Context) {
        if !self.running {
            return;
        }
        if self.last_tick.elapsed() < self.speed.interval() {
            ctx.request_repaint_after(self.speed.interval());
            return;
        }
        self.last_tick = Instant::now();
        self.machine.step();
        self.selected = self.machine.line;
        if self.machine.breakpoints.contains(&self.machine.line) {
            self.running = false;
            self.status = format!("Точка останова: МК {:02o}", self.machine.line);
        }
        ctx.request_repaint();
    }

    #[allow(deprecated)]
    fn show_toast(&mut self, ctx: &egui::Context) {
        let Some(toast) = &self.toast else { return };
        if toast.at.elapsed() > Duration::from_secs(4) {
            self.toast = None;
            return;
        }
        let (fill, stroke) = match toast.kind {
            ToastKind::Info => (
                Color32::from_rgb(232, 240, 254),
                Color32::from_rgb(66, 103, 178),
            ),
            ToastKind::Success => (
                Color32::from_rgb(232, 245, 233),
                Color32::from_rgb(46, 125, 50),
            ),
            ToastKind::Warn => (
                Color32::from_rgb(255, 248, 225),
                Color32::from_rgb(245, 124, 0),
            ),
            ToastKind::Error => (
                Color32::from_rgb(253, 235, 236),
                Color32::from_rgb(198, 40, 40),
            ),
        };
        egui::Area::new(egui::Id::new("mou_toast"))
            .anchor(egui::Align2::RIGHT_TOP, egui::vec2(-8.0, 34.0))
            .order(egui::Order::Foreground)
            .show(ctx, |ui| {
                egui::Frame::new()
                    .fill(fill)
                    .stroke(egui::Stroke::new(1.0, stroke))
                    .corner_radius(6)
                    .inner_margin(egui::Margin::symmetric(10, 6))
                    .show(ui, |ui| {
                        ui.label(RichText::new(&toast.text).size(12.5));
                    });
            });
    }
}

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
        egui::FontId::proportional(if group { 11.0 } else { 10.0 }),
        HEADER_FG,
    );
    response
}

fn field_hint(index: usize) -> &'static str {
    match index {
        0 => "Номер микрокоманды (восьмеричный адрес)",
        1 => "I8…I6 — режим сдвигателя",
        2 => "I5…I3 — операция АЛУ",
        3 => "I2…I0 — выбор пары операндов",
        4 => "D — входные данные (8 разрядов)",
        5 => "A — адрес первого регистра РЗУ",
        6 => "B — адрес второго регистра / приёмника записи",
        7 => "C0 — входной перенос",
        8 => "^OE — разрешение выхода Y (активный низкий)",
        9 => "SC1 — старший разряд вида сдвига",
        10 => "SC0 — младший разряд вида сдвига",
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

fn read_cells(ui: &mut egui::Ui, cmd: MouCommand) {
    let values = [
        format!("{:03b}", cmd.shift),
        format!("{:03b}", cmd.alu),
        format!("{:03b}", cmd.src),
        format!("{:08b}", cmd.d),
        format!("{:04b}", cmd.a),
        format!("{:04b}", cmd.b),
        (cmd.c0 as u8).to_string(),
        (cmd.oe as u8).to_string(),
        ((cmd.sc >> 1) & 1).to_string(),
        (cmd.sc & 1).to_string(),
    ];
    for (width, value) in COL_W[1..].iter().zip(values) {
        cell_text(ui, *width, &value, ROW_FG);
    }
}

fn edit_cells(ui: &mut egui::Ui, cmd: &mut MouCommand) -> bool {
    let mut changed = false;
    let drag = |ui: &mut egui::Ui, value: &mut u8, width: f32, bits: usize, max: u8| -> bool {
        ui.add_sized(
            [width, ROW_H],
            egui::DragValue::new(value)
                .range(0..=max)
                .speed(0.2)
                .custom_formatter(move |n, _| format!("{:0width$b}", n as u8, width = bits))
                .custom_parser(|text| parse_bits(text, 8).ok().map(|v| v as f64)),
        )
        .changed()
    };
    changed |= drag(ui, &mut cmd.shift, COL_W[1], 3, 7);
    changed |= drag(ui, &mut cmd.alu, COL_W[2], 3, 7);
    changed |= drag(ui, &mut cmd.src, COL_W[3], 3, 7);
    changed |= drag(ui, &mut cmd.d, COL_W[4], 8, 255);
    changed |= drag(ui, &mut cmd.a, COL_W[5], 4, 15);
    changed |= drag(ui, &mut cmd.b, COL_W[6], 4, 15);
    changed |= ui
        .add_sized([COL_W[7], ROW_H], egui::Checkbox::without_text(&mut cmd.c0))
        .changed();
    changed |= ui
        .add_sized([COL_W[8], ROW_H], egui::Checkbox::without_text(&mut cmd.oe))
        .changed();
    let mut sc1 = (cmd.sc >> 1) & 1 == 1;
    let mut sc0 = cmd.sc & 1 == 1;
    let a = ui
        .add_sized([COL_W[9], ROW_H], egui::Checkbox::without_text(&mut sc1))
        .changed();
    let b = ui
        .add_sized([COL_W[10], ROW_H], egui::Checkbox::without_text(&mut sc0))
        .changed();
    if a || b {
        cmd.sc = (u8::from(sc1) << 1) | u8::from(sc0);
        changed = true;
    }
    changed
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

fn value_box(ui: &mut egui::Ui, text: &str, width: f32) {
    egui::Frame::new()
        .fill(VALUE_BG)
        .inner_margin(egui::Margin::symmetric(4, 0))
        .show(ui, |ui| {
            ui.add_sized(
                [width, 18.0],
                egui::Label::new(RichText::new(text).monospace().size(11.5)),
            );
        });
}

fn bit_box(ui: &mut egui::Ui, label: &str, value: Option<bool>, undefined: &str) {
    ui.label(RichText::new(label).size(10.0));
    let text = match value {
        Some(true) => "1".to_string(),
        Some(false) => "0".to_string(),
        None => undefined.to_string(),
    };
    egui::Frame::new()
        .fill(VALUE_BG)
        .inner_margin(egui::Margin::symmetric(3, 0))
        .show(ui, |ui| {
            ui.add_sized(
                [14.0, 15.0],
                egui::Label::new(RichText::new(text).monospace().size(11.0)),
            );
        });
}

fn register_group(
    ui: &mut egui::Ui,
    title: &str,
    base: usize,
    snap: &Snapshot,
    regs: Option<&mut [u8]>,
) -> bool {
    let mut changed = false;
    ui.spacing_mut().interact_size.y = 16.0;
    ui.vertical(|ui| {
        ui.label(RichText::new(title).strong().size(10.5));
        let mut regs = regs;
        for i in 0..8 {
            ui.horizontal(|ui| {
                ui.add_sized(
                    [24.0, 16.0],
                    egui::Label::new(
                        RichText::new(format!("{}:", base + i))
                            .monospace()
                            .size(10.5),
                    ),
                );
                match regs.as_deref_mut() {
                    Some(values) => {
                        let mut value = values[i];
                        let response = ui.add_sized(
                            [62.0, 16.0],
                            egui::DragValue::new(&mut value)
                                .range(0..=255u8)
                                .speed(0.2)
                                .custom_formatter(|n, _| format!("{:08b}", n as u8))
                                .custom_parser(|text| parse_bits(text, 8).ok().map(|v| v as f64)),
                        );
                        if response.changed() {
                            values[i] = value;
                            changed = true;
                        }
                    }
                    None => {
                        value_box(ui, &format!("{:08b}", snap.regs[base + i]), 62.0);
                    }
                }
            });
        }
    });
    changed
}

fn state_column(
    ui: &mut egui::Ui,
    title: &str,
    snap: &Snapshot,
    mut regs: Option<&mut [u8; REGS]>,
) -> bool {
    let mut changed = false;
    egui::Frame::new()
        .fill(HEADER_BG)
        .stroke(egui::Stroke::new(1.0, HEADER_LINE))
        .inner_margin(egui::Margin::symmetric(4, 2))
        .show(ui, |ui| {
            ui.set_width(ui.available_width());
            ui.vertical_centered(|ui| {
                ui.label(RichText::new(title).strong().size(11.0));
            });
        });

    let (lo, hi) = match regs.as_mut() {
        Some(values) => {
            let (lo, hi) = values.split_at_mut(8);
            (Some(lo), Some(hi))
        }
        None => (None, None),
    };
    ui.horizontal_top(|ui| {
        changed |= register_group(ui, "РЗУ (R0-R7):", 0, snap, lo);
        changed |= register_group(ui, "РЗУ (R8-R15):", 8, snap, hi);
    });

    let invalid = !snap.valid;
    let bus = |value: u8| {
        if invalid {
            "........".to_string()
        } else {
            format!("{value:08b}")
        }
    };
    ui.horizontal(|ui| {
        ui.label(RichText::new("Шина D:").size(10.5));
        value_box(ui, &bus(snap.bus_d), 62.0);
        ui.label(RichText::new("PQ:").size(10.5));
        value_box(ui, &format!("{:08b}", snap.q), 62.0);
    });
    let y = if invalid {
        "........".to_string()
    } else if snap.y_z {
        "ZZZZZZZZ".to_string()
    } else {
        format!("{:08b}", snap.bus_y)
    };
    ui.horizontal(|ui| {
        ui.label(RichText::new("Шина Y:").size(10.5));
        value_box(ui, &y, 62.0);
    });

    let shift = snap.shift;
    ui.horizontal(|ui| {
        ui.label(RichText::new("Сигналы сдвига:").size(10.0));
        bit_box(ui, "PR0", shift.pr0, "Z");
        bit_box(ui, "PR7", shift.pr7, "Z");
        bit_box(ui, "PQ0", shift.pq0, "Z");
        bit_box(ui, "PQ7", shift.pq7, "Z");
    });
    let flags = if invalid {
        MouFlags::default()
    } else {
        snap.flags
    };
    ui.horizontal(|ui| {
        ui.label(RichText::new("Состояние:").size(10.0));
        bit_box(ui, "F7", (!invalid).then_some(flags.f7), ".");
        bit_box(ui, "Z", (!invalid).then_some(flags.z), ".");
        bit_box(ui, "OVR", (!invalid).then_some(flags.ovr), ".");
        bit_box(ui, "C8", (!invalid).then_some(flags.c8), ".");
    });
    changed
}

fn trace_row(ui: &mut egui::Ui, entry: &TraceEntry) {
    ui.label(entry.step.to_string());
    ui.label(format!("{:02o}", entry.line));
    ui.label(
        entry
            .command
            .map(|c| c.to_string())
            .unwrap_or_else(|| "—".into()),
    );
    if let Some(cmd) = entry.command {
        let a = (cmd.a & 0xF) as usize;
        let b = (cmd.b & 0xF) as usize;
        ui.label(format!("R{a}={:08b}", entry.before.regs[a]));
        ui.label(format!("R{b}={:08b}", entry.after.regs[b]));
        ui.label(format!("Q={:08b}", entry.after.q));
        ui.label(format!(
            "{} {} {} {}",
            entry.after.flags.f7 as u8,
            entry.after.flags.z as u8,
            entry.after.flags.ovr as u8,
            entry.after.flags.c8 as u8
        ));
    } else {
        for _ in 0..5 {
            ui.label("—");
        }
    }
    ui.end_row();
}

impl eframe::App for MouApp {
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
        if ui.ctx().input(|i| i.viewport().close_requested())
            && self.machine.program.dirty
            && !self.confirm_close
        {
            ui.ctx()
                .send_viewport_cmd(egui::ViewportCommand::CancelClose);
            self.confirm_close = true;
        }
        let title = if self.machine.program.dirty {
            "Имитатор операционного устройства *"
        } else {
            "Имитатор операционного устройства"
        };
        ui.ctx()
            .send_viewport_cmd(egui::ViewportCommand::Title(title.to_owned()));
        self.handle_shortcuts(ui.ctx());
        self.tick(ui.ctx());

        egui::Panel::top("mou_top").show(ui, |ui| {
            self.menu_bar(ui);
        });
        egui::Panel::bottom("mou_status").show(ui, |ui| {
            self.status_bar(ui);
        });

        let edit_before = if self.mode == Mode::Edit {
            Some(self.machine.program.clone())
        } else {
            None
        };
        egui::CentralPanel::default().show(ui, |ui| {
            let edit = self.mode == Mode::Edit;
            ui.horizontal_top(|ui| {
                ui.vertical(|ui| {
                    ui.set_width(150.0);
                    self.toolbar(ui);
                });
                // `ui.separator()` would expand to the full available height.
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
                        self.machine.line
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
                || before.comments != self.machine.program.comments
                || before.registers != self.machine.program.registers)
        {
            self.push_undo(before);
        }

        self.trace_window(ui.ctx());
        self.about_window(ui.ctx());
        self.help_window(ui.ctx());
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
        FontData::from_static(include_bytes!("../../muu/assets/MaterialIcons-Regular.ttf")).into(),
    );
    fonts.families.insert(
        egui::FontFamily::Name("material".into()),
        vec!["material-icons".to_owned()],
    );
    ctx.set_fonts(fonts);
}
