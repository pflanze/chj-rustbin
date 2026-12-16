/// Implement `Display` for values implementing `clap::ValueEnum`
///
/// `#[derive(clap::ValueEnum)]` does provide for parsing with nice
/// error messages for clap, but it does not provide easy
/// printing. This solves that.
#[macro_export]
macro_rules! impl_display_for_value_enum {
    { $T:ty } => {
        impl std::fmt::Display for $T {
            fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
                use clap::ValueEnum;
                let pv = self.to_possible_value();
                f.write_str(
                    pv.as_ref()
                        .map(|v| v.get_name())
                        .unwrap_or("(can't get enum instance name)"),
                )
            }
        }
    }
}
