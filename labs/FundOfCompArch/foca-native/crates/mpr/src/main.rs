fn main() -> eframe::Result<()> {
    let initial = std::env::args().nth(1).map(std::path::PathBuf::from);
    let options = eframe::NativeOptions {
        viewport: eframe::egui::ViewportBuilder::default()
            .with_app_id("foca-mpr")
            .with_inner_size([1000.0, 700.0])
            .with_min_inner_size([820.0, 560.0]),
        ..Default::default()
    };
    eframe::run_native(
        "Имитатор микропрограммируемого микропроцессора",
        options,
        Box::new(move |cc| Ok(Box::new(foca_mpr::ui::MprApp::new(cc, initial)))),
    )
}
