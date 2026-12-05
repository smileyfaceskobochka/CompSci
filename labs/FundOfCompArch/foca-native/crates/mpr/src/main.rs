use eframe::egui;

struct Scaffold;

impl eframe::App for Scaffold {
    fn ui(&mut self, ui: &mut egui::Ui, _frame: &mut eframe::Frame) {
        egui::CentralPanel::default().show(ui, |ui| {
            ui.heading("Имитатор микропрограммируемого микропроцессора");
            ui.label("Каркас проекта. Зависит от foca-muu и foca-mou.");
        });
    }
}

fn main() -> eframe::Result<()> {
    let options = eframe::NativeOptions {
        viewport: egui::ViewportBuilder::default().with_inner_size([1100.0, 750.0]),
        ..Default::default()
    };
    eframe::run_native("foca-mpr", options, Box::new(|_cc| Ok(Box::new(Scaffold))))
}
