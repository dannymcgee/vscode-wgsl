use bevy_app::{App, Plugin};
use bevy_utils::tracing::{subscriber as bevy_subscriber, Level};
pub use bevy_utils::{
	debug_once, error_once, info_once, once, trace_once,
	tracing::{
		debug, debug_span, error, error_span, info, info_span, trace, trace_span, warn, warn_span,
	},
	warn_once,
};
use tracing_error::ErrorLayer;
use tracing_log::LogTracer;
use tracing_subscriber::{fmt::time::FormatTime, prelude::*, registry::Registry, EnvFilter};

pub struct LogPlugin {
	/// Filters logs using the [`EnvFilter`] format
	pub filter: String,

	/// Filters out logs that are "less than" the given level.
	/// This can be further filtered using the `filter` setting.
	pub level: Level,
}

impl Default for LogPlugin {
	fn default() -> Self {
		Self {
			filter: String::new(),
			level: Level::INFO,
		}
	}
}

impl Plugin for LogPlugin {
	fn build(&self, _: &mut App) {
		let old_handler = std::panic::take_hook();
		std::panic::set_hook(Box::new(move |infos| {
			eprintln!("{}", tracing_error::SpanTrace::capture());
			old_handler(infos);
		}));

		let default_filter = format!("{},{}", self.level, self.filter);
		let filter_layer = EnvFilter::try_from_default_env()
			.or_else(|_| EnvFilter::try_new(&default_filter))
			.unwrap();

		let subscriber = Registry::default()
			.with(filter_layer)
			.with(ErrorLayer::default())
			.with(
				tracing_subscriber::fmt::layer()
					.with_ansi(false)
					.with_timer(fmt_time())
					.with_writer(std::io::stderr),
			);

		#[cfg(r#false)]
		let subscriber = {
			let log_file_timestamp = time::OffsetDateTime::now_local()
				.unwrap()
				.format(time::macros::format_description!(
					"[year]-[month padding:zero]-[day padding:zero]_\
					[hour repr:24]-[minute padding:zero]-[second padding:zero]"
				))
				.unwrap();

			let log_path = format!("D:/.vscode-wgsl/{log_file_timestamp}.log");
			let log_file = std::fs::OpenOptions::new()
				.append(false)
				.write(true)
				.truncate(true)
				.create(true)
				.open(log_path)
				.unwrap();

			subscriber.with(
				tracing_subscriber::fmt::layer()
					.with_ansi(false)
					.with_timer(fmt_time())
					.with_writer(log_file),
			)
		};

		let subscriber = Box::new(subscriber);

		let logger_already_set = LogTracer::init().is_err();
		let subscriber_already_set = bevy_subscriber::set_global_default(subscriber).is_err();

		match (logger_already_set, subscriber_already_set) {
			(true, true) => error!(
				"Could not set global logger and tracing subscriber as they are already set. \
				 Consider disabling LogPlugin."
			),
			(true, false) => error!(
				"Could not set global logger as it is already set. \
				 Consider disabling LogPlugin."
			),
			(false, true) => error!(
				"Could not set global tracing subscriber as it is already set. \
				 Consider disabling LogPlugin."
			),
			(false, false) => (),
		}
	}
}

fn fmt_time() -> impl FormatTime {
	let timer = time::macros::format_description!(
		"[year]-[month padding:zero]-[day padding:zero] \
		 [hour repr:24]:[minute padding:zero]:[second padding:zero].[subsecond digits:3]"
	);
	let time_offset = time::UtcOffset::current_local_offset().unwrap_or(time::UtcOffset::UTC);

	tracing_subscriber::fmt::time::OffsetTime::new(time_offset, timer)
}
