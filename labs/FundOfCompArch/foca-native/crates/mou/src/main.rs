fn main() -> eframe::Result<()> {
    let initial = std::env::args().nth(1).map(std::path::PathBuf::from);
    let options = eframe::NativeOptions {
        viewport: eframe::egui::ViewportBuilder::default()
            .with_inner_size([720.0, 560.0])
            .with_min_inner_size([640.0, 500.0]),
        ..Default::default()
    };
    eframe::run_native(
        "Имитатор операционного устройства",
        options,
        Box::new(move |cc| Ok(Box::new(foca_mou::ui::MouApp::new(cc, initial)))),
    )
}
