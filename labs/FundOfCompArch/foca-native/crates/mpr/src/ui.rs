//! egui front-end for the microprogrammed microprocessor simulator.
//!
//! This is the editor/format-complete stage: both DFM tabs are present and
//! all four tables can be read, edited and saved. The 16-bit execution core
//! is the remaining step (see `PROGRESS.md`), so the run actions are disabled
//! instead of pretending to simulate.

use std::time::{Duration, Instant};

use eframe::egui;
use egui::{Color32, FontData, FontDefinitions, FontFamily, RichText};

use crate::format::{COMMANDS, MprCommand, MprProgram, parse_bits_lenient};

const ICON_OPEN: char = '\u{e2c8}';
const ICON_SAVE: char = '\u{e161}';
const ICON_PLAY: char = '\u{e037}';
const ICON_STEP: char = '\u{e044}';

const ROW_H: f32 = 19.0;
const HEADER_BG: Color32 = Color32::from_rgb(238, 238, 238);
const HEADER_LINE: Color32 = Color32::from_rgb(196, 196, 196);
const HEADER_FG: Color32 = Color32::from_rgb(45, 45, 45);
const STRIPE_BG: Color32 = Color32::from_rgb(247, 248, 250);
const SELECTED_BG: Color32 = Color32::from_rgb(213, 232, 252);
const PANEL_BG: Color32 = Color32::from_rgb(250, 250, 250);
const ROW_FG: Color32 = Color32::from_rgb(35, 35, 35);
const DIM_FG: Color32 = Color32::from_rgb(150, 150, 150);
const BLUE: Color32 = Color32::from_rgb(43, 87, 154);
const GREEN: Color32 = Color32::from_rgb(46, 125, 50);

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Tab {
    Cpu,
    Data,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum DataView {
    Ram,
    Pna,
    Pa,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Base {
    Bin,
    Oct,
    Hex,
}

impl Base {
    fn next(self) -> Self {
        match self {
            Base::Bin => Base::Oct,
            Base::Oct => Base::Hex,
            Base::Hex => Base::Bin,
        }
    }

    fn name(self) -> &'static str {
        match self {
            Base::Bin => "2cc",
            Base::Oct => "8cc",
            Base::Hex => "16cc",
        }
    }

    fn radix(self) -> u32 {
        match self {
            Base::Bin => 2,
            Base::Oct => 8,
            Base::Hex => 16,
        }
    }

    fn digits(self, bits: u32) -> String {
        match self {
            Base::Bin => "01".to_string(),
            Base::Oct => format!("0..7 ({} цифр)", (bits as usize).div_ceil(3)),
            Base::Hex => format!("0..F ({} цифр)", (bits as usize).div_ceil(4)),
        }
    }
}

fn format_value(value: u32, bits: u32, base: Base) -> String {
    match base {
        Base::Bin => format!("{:0width$b}", value, width = bits as usize),
        Base::Oct => {
            let digits = (bits as usize).div_ceil(3);
            format!("{:0width$o}", value, width = digits)
        }
        Base::Hex => {
            let digits = (bits as usize).div_ceil(4);
            format!("{:0width$X}", value, width = digits)
        }
    }
}

fn parse_value(text: &str, base: Base, bits: u32) -> Option<u32> {
    let text = text.trim();
    if text.is_empty() {
        return Some(0);
    }
    let value = if base == Base::Bin {
        parse_bits_lenient(text, bits as usize)
    } else {
        u32::from_str_radix(text, base.radix()).ok()?
    };
    Some(value & ((1u32 << bits) - 1))
}

struct Toast {
    text: String,
    at: Instant,
}

pub struct MprApp {
    program: MprProgram,
    tab: Tab,
    data_view: DataView,
    base: Base,
    selected: usize,
    status: String,
    show_about: bool,
    show_help: bool,
    toast: Option<Toast>,
}

impl MprApp {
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
            .insert(egui::TextStyle::Monospace, egui::FontId::monospace(12.0));
        cc.egui_ctx.set_style_of(egui::Theme::Light, style);

        let mut app = Self {
            program: MprProgram::default(),
            tab: Tab::Cpu,
            data_view: DataView::Ram,
            base: Base::Hex,
            selected: 0,
            status: "Новый проект".to_string(),
            show_about: false,
            show_help: false,
            toast: None,
        };
        if let Some(path) = initial {
            match MprProgram::load(&path) {
                Ok(program) => {
                    let note = program.migration_note();
                    app.status = note.unwrap_or_else(|| format!("Открыт {}", path.display()));
                    app.program = program;
                }
                Err(err) => app.status = format!("Ошибка открытия: {err:#}"),
            }
        }
        app
    }

    fn notify(&mut self, text: impl Into<String>) {
        let text = text.into();
        self.status = text.clone();
        self.toast = Some(Toast {
            text,
            at: Instant::now(),
        });
    }

    fn open(&mut self) {
        let Some(path) = rfd::FileDialog::new()
            .add_filter("Микропрограмма МПР", &["mpr"])
            .pick_file()
        else {
            return;
        };
        match MprProgram::load(&path) {
            Ok(program) => {
                let note = program.migration_note();
                self.program = program;
                self.notify(note.unwrap_or_else(|| format!("Открыт {}", path.display())));
            }
            Err(err) => self.notify(format!("Ошибка открытия: {err:#}")),
        }
    }

    fn save(&mut self, save_as: bool) {
        let path = if save_as || self.program.path.is_none() {
            rfd::FileDialog::new()
                .add_filter("Микропрограмма МПР", &["mpr"])
                .set_file_name("program.mpr")
                .save_file()
        } else {
            self.program.path.clone()
        };
        let Some(path) = path else { return };
        match self.program.save(&path) {
            Ok(()) => self.notify(format!("Сохранено {}", path.display())),
            Err(err) => self.notify(format!("Ошибка записи: {err:#}")),
        }
    }

    fn save_report(&mut self) {
        let Some(path) = rfd::FileDialog::new()
            .add_filter("Текстовый отчет", &["txt"])
            .set_file_name("otchet-mpr.txt")
            .save_file()
        else {
            return;
        };
        let mut report = String::new();
        report.push_str("Отчет по лабораторной работе\n");
        report.push_str("Имитатор микропрограммируемого микропроцессора (foca-mpr)\n\n");
        report.push_str(&format!("Микрокоманд: {}\n\n", self.program.count()));
        report.push_str(&String::from_utf8_lossy(&self.program.to_bytes()));
        match std::fs::write(&path, report) {
            Ok(()) => self.notify(format!("Отчет сохранён: {}", path.display())),
            Err(err) => self.notify(format!("Ошибка записи отчета: {err:#}")),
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
            ui.menu_button("Вид", |ui| {
                ui.radio_value(&mut self.tab, Tab::Cpu, "ОУ и УУ");
                ui.radio_value(&mut self.tab, Tab::Data, "ОЗУ, ПНА и ПА");
                ui.separator();
                if ui
                    .button(format!("Система счисления: {}", self.base.name()))
                    .clicked()
                {
                    self.base = self.base.next();
                    ui.close();
                }
            });
            ui.menu_button("Справка", |ui| {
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
        ui.horizontal(|ui| {
            if tool_button(ui, ICON_OPEN, BLUE, "Открыть .mpr", true).clicked() {
                self.open();
            }
            if tool_button(ui, ICON_SAVE, BLUE, "Сохранить .mpr", true).clicked() {
                self.save(false);
            }
            ui.separator();
            if tool_button(
                ui,
                ICON_PLAY,
                GREEN,
                "Выполнение МПР ещё не реализовано",
                false,
            )
            .clicked()
            {
                self.notify("Модель выполнения МПР ещё не перенесена");
            }
            if tool_button(
                ui,
                ICON_STEP,
                GREEN,
                "Выполнение МПР ещё не реализовано",
                false,
            )
            .clicked()
            {
                self.notify("Модель выполнения МПР ещё не перенесена");
            }
            if ui
                .button("2/8/16")
                .on_hover_text("Переключить систему счисления")
                .clicked()
            {
                self.base = self.base.next();
            }
            ui.label(RichText::new(self.base.name()).strong());
        });
    }

    fn tabs(&mut self, ui: &mut egui::Ui) {
        ui.horizontal(|ui| {
            ui.selectable_value(&mut self.tab, Tab::Cpu, "ОУ и УУ");
            ui.selectable_value(&mut self.tab, Tab::Data, "ОЗУ, ПНА и ПА");
        });
    }

    fn cpu_tab(&mut self, ui: &mut egui::Ui) {
        ui.label(
            RichText::new(
                "Редактор микропрограмм. Выполнение 16-разрядной модели МПР ещё не перенесено.",
            )
            .size(11.5)
            .color(DIM_FG),
        );
        ui.separator();
        egui::ScrollArea::both()
            .id_salt("mpr_table")
            .auto_shrink([false, false])
            .show(ui, |ui| {
                self.table_header(ui);
                for addr in 0..COMMANDS {
                    self.table_row(ui, addr);
                }
            });
        ui.separator();
        self.comment_row(ui);
        self.help_row(ui);
    }

    fn table_header(&mut self, ui: &mut egui::Ui) {
        ui.horizontal(|ui| {
            ui.spacing_mut().item_spacing.x = 0.0;
            for (title, width) in MICRO_COLUMNS {
                header_cell(ui, width, title);
            }
        });
    }

    fn table_row(&mut self, ui: &mut egui::Ui, addr: usize) {
        let command = self.program.commands[addr];
        let selected = self.selected == addr;
        let fill = if selected {
            SELECTED_BG
        } else if addr.is_multiple_of(2) {
            STRIPE_BG
        } else {
            Color32::TRANSPARENT
        };
        let response = egui::Frame::new()
            .fill(fill)
            .show(ui, |ui| {
                ui.spacing_mut().item_spacing.x = 0.0;
                ui.horizontal(|ui| {
                    let (rect, address_response) = ui.allocate_exact_size(
                        egui::vec2(MICRO_COLUMNS[0].1, ROW_H),
                        egui::Sense::click(),
                    );
                    ui.painter().text(
                        rect.center(),
                        egui::Align2::CENTER_CENTER,
                        format!("{addr:02X}"),
                        egui::FontId::monospace(11.5),
                        ROW_FG,
                    );
                    if address_response.clicked() {
                        self.selected = addr;
                    }
                    match command {
                        Some(mut cmd) => {
                            if edit_command(ui, &mut cmd) {
                                self.program.commands[addr] = Some(cmd);
                                self.program.dirty = true;
                            }
                        }
                        None => {
                            for &(_, width) in &MICRO_COLUMNS[1..] {
                                cell_text(ui, width, ".", DIM_FG);
                            }
                            let response =
                                ui.add_sized([60.0, ROW_H], egui::Button::new("+").frame(false));
                            if response.on_hover_text("Создать микрокоманду").clicked()
                            {
                                self.program.commands[addr] = Some(MprCommand::default());
                                self.program.dirty = true;
                                self.selected = addr;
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
    }

    fn comment_row(&mut self, ui: &mut egui::Ui) {
        let addr = self.selected;
        ui.horizontal(|ui| {
            ui.label(RichText::new(format!("Комментарий к МК {addr:02X}:")).strong());
            let response = ui.add_sized(
                [ui.available_width(), 22.0],
                egui::TextEdit::singleline(self.program.comment_mut(addr))
                    .hint_text("Комментарий к микрокоманде"),
            );
            if response.changed() {
                self.program.dirty = true;
            }
        });
    }

    fn help_row(&mut self, ui: &mut egui::Ui) {
        let addr = self.selected;
        let text = match self.program.commands[addr] {
            Some(cmd) => format!(
                "МК {addr:02X}: {cmd}. A=R{}, B=R{}, D={:03X}, UU МИ={:X}, U={}, CCE={}, MS={} LD={} OE={}, CZ={} OEV={} LM={} OEM={}",
                cmd.a,
                cmd.b,
                cmd.d,
                cmd.uu_mi,
                cmd.u as u8,
                cmd.cce as u8,
                cmd.ms as u8,
                cmd.ld as u8,
                cmd.oe3 as u8,
                cmd.cz as u8,
                cmd.oev as u8,
                cmd.lm as u8,
                cmd.oem as u8
            ),
            None => format!("МК {addr:02X}: не задана"),
        };
        egui::Frame::new()
            .fill(PANEL_BG)
            .stroke(egui::Stroke::new(1.0, HEADER_LINE))
            .corner_radius(3)
            .inner_margin(egui::Margin::symmetric(7, 3))
            .show(ui, |ui| {
                ui.label(RichText::new(text).size(11.5));
            });
    }

    fn data_tab(&mut self, ui: &mut egui::Ui) {
        ui.horizontal(|ui| {
            ui.selectable_value(&mut self.data_view, DataView::Ram, "ОЗУ");
            ui.selectable_value(&mut self.data_view, DataView::Pna, "ПНА");
            ui.selectable_value(&mut self.data_view, DataView::Pa, "ПА");
            ui.separator();
            if ui
                .button("2/8/16")
                .on_hover_text("Система счисления")
                .clicked()
            {
                self.base = self.base.next();
            }
            ui.label(RichText::new(self.base.name()).strong());
            ui.label(
                RichText::new(format!("(допустимо: {})", self.base.digits(16)))
                    .size(11.0)
                    .color(DIM_FG),
            );
        });
        ui.separator();
        egui::ScrollArea::vertical()
            .id_salt("mpr_data")
            .auto_shrink([false, false])
            .show(ui, |ui| match self.data_view {
                DataView::Ram => self.ram_table(ui),
                DataView::Pna => self.byte_table(ui, false),
                DataView::Pa => self.byte_table(ui, true),
            });
    }

    fn ram_table(&mut self, ui: &mut egui::Ui) {
        ui.horizontal(|ui| {
            ui.spacing_mut().item_spacing.x = 0.0;
            header_cell(ui, 44.0, "Адрес");
            header_cell(ui, 130.0, "Данные");
            header_cell(ui, 260.0, "Метка");
        });
        for addr in 0..COMMANDS {
            ui.horizontal(|ui| {
                ui.spacing_mut().item_spacing.x = 0.0;
                cell_text(ui, 44.0, &format!("{addr:02X}"), ROW_FG);
                let cell = &mut self.program.ram[addr];
                let mut value = cell.value as u32;
                let response = ui.add_sized(
                    [130.0, ROW_H],
                    egui::DragValue::new(&mut value)
                        .range(0..=0xFFFFu32)
                        .custom_formatter(|n, _| format_value(n as u32, 16, self.base))
                        .custom_parser(|text| parse_value(text, self.base, 16).map(|v| v as f64)),
                );
                if response.changed() {
                    cell.value = value as u16;
                    self.program.dirty = true;
                }
                let response = ui.add_sized(
                    [260.0, ROW_H],
                    egui::TextEdit::singleline(&mut cell.label).font(egui::TextStyle::Monospace),
                );
                if response.changed() {
                    self.program.dirty = true;
                }
            });
        }
    }

    fn byte_table(&mut self, ui: &mut egui::Ui, pa: bool) {
        ui.horizontal(|ui| {
            ui.spacing_mut().item_spacing.x = 0.0;
            header_cell(ui, 44.0, "Адрес");
            header_cell(ui, 130.0, "Значение");
        });
        for addr in 0..COMMANDS {
            ui.horizontal(|ui| {
                ui.spacing_mut().item_spacing.x = 0.0;
                cell_text(ui, 44.0, &format!("{addr:02X}"), ROW_FG);
                let slot = if pa {
                    &mut self.program.pa[addr]
                } else {
                    &mut self.program.pna[addr]
                };
                let mut value = *slot as u32;
                let response = ui.add_sized(
                    [130.0, ROW_H],
                    egui::DragValue::new(&mut value)
                        .range(0..=0xFFu32)
                        .custom_formatter(|n, _| format_value(n as u32, 8, self.base))
                        .custom_parser(|text| parse_value(text, self.base, 8).map(|v| v as f64)),
                );
                if response.changed() {
                    *slot = value as u8;
                    self.program.dirty = true;
                }
            });
        }
    }

    fn status_bar(&mut self, ui: &mut egui::Ui) {
        let width = ui.available_width();
        let (rect, _) = ui.allocate_exact_size(egui::vec2(width, 18.0), egui::Sense::hover());
        let right = 220.0;
        let p0 = egui::Rect::from_min_size(
            rect.min,
            egui::vec2((rect.width() - right).max(60.0), rect.height()),
        );
        let p1 = egui::Rect::from_min_size(
            egui::pos2(p0.right(), rect.top()),
            egui::vec2((rect.right() - p0.right()).max(1.0), rect.height()),
        );
        draw_status_panel(ui, p0, &self.status, egui::Align::Min);
        draw_status_panel(
            ui,
            p1,
            &format!(
                "{} | {} | {}",
                self.base.name(),
                self.program.count(),
                "редактор"
            ),
            egui::Align::Center,
        );
    }

    fn about_window(&mut self, ctx: &egui::Context) {
        let mut open = self.show_about;
        egui::Window::new("О программе")
            .open(&mut open)
            .resizable(false)
            .show(ctx, |ui| {
                ui.heading("foca-mpr");
                ui.label("Имитатор микропрограммируемого микропроцессора.");
                ui.label("Редактор и формат .mpr совместимы с оригиналом; 16-разрядная модель выполнения пока не перенесена.");
            });
        self.show_about = open;
    }

    fn help_window(&mut self, ctx: &egui::Context) {
        let mut open = self.show_help;
        egui::Window::new("Краткая справка")
            .open(&mut open)
            .default_width(520.0)
            .show(ctx, |ui| {
                ui.label("Вкладка «ОУ и УУ» — микропрограмма на 256 строк.");
                ui.label("МИ (3 восьмеричные цифры) — I8-6, I5-3, I2-0.");
                ui.label("A/B — адреса РЗУ; D11-0 — данные УУ; МИ — код УУ.");
                ui.label("CS/W/EA — управление ОЗУ; MS/LD/OE — регистры и шины.");
                ui.label("CZ/OEV/LM/OEM — служебные признаки.");
                ui.separator();
                ui.label("Вкладка «ОЗУ, ПНА и ПА» — 256 ячеек ОЗУ (16 бит + метка), 256 слов ПНА и 256 слов ПА.");
                ui.label("Кнопка 2/8/16 переключает систему счисления.");
                ui.separator();
                ui.label("Выполнение 16-разрядной модели МПР ещё не реализовано.");
            });
        self.show_help = open;
    }

    #[allow(deprecated)]
    fn show_toast(&mut self, ctx: &egui::Context) {
        let Some(toast) = &self.toast else { return };
        if toast.at.elapsed() > Duration::from_secs(4) {
            self.toast = None;
            return;
        }
        egui::Area::new(egui::Id::new("mpr_toast"))
            .anchor(egui::Align2::RIGHT_TOP, egui::vec2(-8.0, 34.0))
            .order(egui::Order::Foreground)
            .show(ctx, |ui| {
                egui::Frame::new()
                    .fill(Color32::from_rgb(232, 240, 254))
                    .stroke(egui::Stroke::new(1.0, BLUE))
                    .corner_radius(6)
                    .inner_margin(egui::Margin::symmetric(10, 6))
                    .show(ui, |ui| {
                        ui.label(RichText::new(&toast.text).size(12.5));
                    });
            });
    }
}

const MICRO_COLUMNS: [(&str, f32); 25] = [
    ("МК", 40.0),
    ("МИ", 42.0),
    ("A", 26.0),
    ("B", 26.0),
    ("C0", 24.0),
    ("OE", 24.0),
    ("SC", 30.0),
    ("CS", 24.0),
    ("W", 24.0),
    ("EA", 24.0),
    ("D11-0", 56.0),
    ("МИ", 30.0),
    ("A", 32.0),
    ("U", 24.0),
    ("CCE", 32.0),
    ("C0", 30.0),
    ("RLD", 32.0),
    ("OE", 30.0),
    ("MS", 30.0),
    ("LD", 30.0),
    ("OE", 30.0),
    ("CZ", 30.0),
    ("OEV", 36.0),
    ("LM", 30.0),
    ("OEM", 36.0),
];

fn cell_text(ui: &mut egui::Ui, width: f32, text: &str, color: Color32) {
    let (rect, _) = ui.allocate_exact_size(egui::vec2(width, ROW_H), egui::Sense::hover());
    ui.painter().text(
        rect.center(),
        egui::Align2::CENTER_CENTER,
        text,
        egui::FontId::monospace(11.5),
        color,
    );
}

fn header_cell(ui: &mut egui::Ui, width: f32, text: &str) {
    let (rect, _) = ui.allocate_exact_size(egui::vec2(width, 18.0), egui::Sense::hover());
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
        egui::FontId::proportional(10.0),
        HEADER_FG,
    );
}

fn edit_command(ui: &mut egui::Ui, cmd: &mut MprCommand) -> bool {
    let mut changed = false;
    let widths = &MICRO_COLUMNS[1..];
    let drag =
        |ui: &mut egui::Ui, value: &mut u32, width: f32, base: Base, bits: u32, max: u32| -> bool {
            ui.add_sized(
                [width, ROW_H],
                egui::DragValue::new(value)
                    .range(0..=max)
                    .speed(0.2)
                    .custom_formatter(move |n, _| format_value(n as u32, bits, base))
                    .custom_parser(move |text| parse_value(text, base, bits).map(|v| v as f64)),
            )
            .changed()
        };
    let mut mi = cmd.mi as u32;
    changed |= drag(ui, &mut mi, widths[0].1, Base::Oct, 9, 0o777);
    cmd.mi = mi as u16;
    let mut a = cmd.a as u32;
    changed |= drag(ui, &mut a, widths[1].1, Base::Hex, 4, 0xF);
    cmd.a = a as u8;
    let mut b = cmd.b as u32;
    changed |= drag(ui, &mut b, widths[2].1, Base::Hex, 4, 0xF);
    cmd.b = b as u8;
    changed |= ui
        .add_sized(
            [widths[3].1, ROW_H],
            egui::Checkbox::without_text(&mut cmd.c0),
        )
        .changed();
    changed |= ui
        .add_sized(
            [widths[4].1, ROW_H],
            egui::Checkbox::without_text(&mut cmd.oe),
        )
        .changed();
    let mut sc = cmd.sc as u32;
    changed |= drag(ui, &mut sc, widths[5].1, Base::Bin, 2, 3);
    cmd.sc = sc as u8;
    changed |= ui
        .add_sized(
            [widths[6].1, ROW_H],
            egui::Checkbox::without_text(&mut cmd.cs),
        )
        .changed();
    changed |= ui
        .add_sized(
            [widths[7].1, ROW_H],
            egui::Checkbox::without_text(&mut cmd.w),
        )
        .changed();
    changed |= ui
        .add_sized(
            [widths[8].1, ROW_H],
            egui::Checkbox::without_text(&mut cmd.ea),
        )
        .changed();
    let mut d = cmd.d as u32;
    changed |= drag(ui, &mut d, widths[9].1, Base::Hex, 12, 0xFFF);
    cmd.d = d as u16;
    let mut uu_mi = cmd.uu_mi as u32;
    changed |= drag(ui, &mut uu_mi, widths[10].1, Base::Hex, 4, 0xF);
    cmd.uu_mi = uu_mi as u8;
    let mut uu_a = cmd.uu_a as u32;
    changed |= drag(ui, &mut uu_a, widths[11].1, Base::Bin, 2, 3);
    cmd.uu_a = uu_a as u8;
    changed |= ui
        .add_sized(
            [widths[12].1, ROW_H],
            egui::Checkbox::without_text(&mut cmd.u),
        )
        .changed();
    changed |= ui
        .add_sized(
            [widths[13].1, ROW_H],
            egui::Checkbox::without_text(&mut cmd.cce),
        )
        .changed();
    changed |= ui
        .add_sized(
            [widths[14].1, ROW_H],
            egui::Checkbox::without_text(&mut cmd.uu_c0),
        )
        .changed();
    changed |= ui
        .add_sized(
            [widths[15].1, ROW_H],
            egui::Checkbox::without_text(&mut cmd.rld),
        )
        .changed();
    changed |= ui
        .add_sized(
            [widths[16].1, ROW_H],
            egui::Checkbox::without_text(&mut cmd.uu_oe),
        )
        .changed();
    changed |= ui
        .add_sized(
            [widths[17].1, ROW_H],
            egui::Checkbox::without_text(&mut cmd.ms),
        )
        .changed();
    changed |= ui
        .add_sized(
            [widths[18].1, ROW_H],
            egui::Checkbox::without_text(&mut cmd.ld),
        )
        .changed();
    changed |= ui
        .add_sized(
            [widths[19].1, ROW_H],
            egui::Checkbox::without_text(&mut cmd.oe3),
        )
        .changed();
    changed |= ui
        .add_sized(
            [widths[20].1, ROW_H],
            egui::Checkbox::without_text(&mut cmd.cz),
        )
        .changed();
    changed |= ui
        .add_sized(
            [widths[21].1, ROW_H],
            egui::Checkbox::without_text(&mut cmd.oev),
        )
        .changed();
    changed |= ui
        .add_sized(
            [widths[22].1, ROW_H],
            egui::Checkbox::without_text(&mut cmd.lm),
        )
        .changed();
    changed |= ui
        .add_sized(
            [widths[23].1, ROW_H],
            egui::Checkbox::without_text(&mut cmd.oem),
        )
        .changed();
    changed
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
                .font(egui::FontId::new(
                    18.0,
                    egui::FontFamily::Name("material".into()),
                ))
                .color(color),
        )
        .min_size(egui::vec2(25.0, 25.0)),
    );
    response.on_hover_text(tooltip)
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

impl eframe::App for MprApp {
    fn ui(&mut self, ui: &mut egui::Ui, _frame: &mut eframe::Frame) {
        let title = if self.program.dirty {
            "Имитатор микропрограммируемого микропроцессора *"
        } else {
            "Имитатор микропрограммируемого микропроцессора"
        };
        ui.ctx()
            .send_viewport_cmd(egui::ViewportCommand::Title(title.to_owned()));

        egui::Panel::top("mpr_top").show(ui, |ui| {
            self.menu_bar(ui);
        });
        egui::Panel::top("mpr_toolbar").show(ui, |ui| {
            self.toolbar(ui);
            self.tabs(ui);
        });
        egui::Panel::bottom("mpr_status").show(ui, |ui| {
            self.status_bar(ui);
        });
        egui::CentralPanel::default().show(ui, |ui| match self.tab {
            Tab::Cpu => self.cpu_tab(ui),
            Tab::Data => self.data_tab(ui),
        });

        self.about_window(ui.ctx());
        self.help_window(ui.ctx());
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
