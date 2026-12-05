use eframe::egui;

struct Scaffold;

impl eframe::App for Scaffold {
    fn ui(&mut self, ui: &mut egui::Ui, _frame: &mut eframe::Frame) {
        egui::CentralPanel::default().show(ui, |ui| {
            ui.heading("Имитатор операционного устройства");
            ui.label("Каркас проекта. Полный паритет будет реализован после foca-muu.");
        });
    }
}

fn main() -> eframe::Result<()> {
    let options = eframe::NativeOptions {
        viewport: egui::ViewportBuilder::default().with_inner_size([900.0, 600.0]),
        ..Default::default()
    };
    eframe::run_native("foca-mou", options, Box::new(|_cc| Ok(Box::new(Scaffold))))
}
