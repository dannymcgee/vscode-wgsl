use bevy_app::{App, Plugin};
use bevy_utils::tracing::{subscriber as bevy_subscriber, Event, Level, Subscriber};
pub use bevy_utils::{
	debug_once, error_once, info_once, once, trace_once,
	tracing::{
		debug, debug_span, error, error_span, info, info_span, trace, trace_span, warn, warn_span,
	},
	warn_once,
};
use time::format_description::{BorrowedFormatItem, FormatItem};
use tracing_error::ErrorLayer;
use tracing_log::{LogTracer, NormalizeEvent};
use tracing_subscriber::{
	fmt::{
		format::{Format, Full, Writer},
		time::{FormatTime, OffsetTime, SystemTime},
		FmtContext, FormatEvent, FormatFields,
	},
	prelude::*,
	registry::{LookupSpan, Registry},
	EnvFilter, FmtSubscriber,
};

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

// struct CustomFormat(Format<Full, OffsetTime<Vec<BorrowedFormatItem<'static>>>>);
// struct CustomFormat {
// 	timer: OffsetTime<Vec<BorrowedFormatItem<'static>>>,
// }

fn fmt_time() -> impl FormatTime {
	let timer = time::format_description::parse(
		"[year]-[month padding:zero]-[day padding:zero] \
		[hour repr:24]:[minute padding:zero]:[second padding:zero].[subsecond digits:3]",
	)
	.expect("Failed to parse date-time format");

	let time_offset = time::UtcOffset::current_local_offset().unwrap_or(time::UtcOffset::UTC);
	tracing_subscriber::fmt::time::OffsetTime::new(time_offset, timer)
}

// impl Default for CustomFormat {
// 	fn default() -> Self {
// 		let timer = time::format_description::parse(
// 			"[year]-[month padding:zero]-[day padding:zero] \
// 			[hour repr:24]:[minute padding:zero]:[second padding:zero].[subsecond digits:3]",
// 		)
// 		.expect("Failed to parse date-time format");

// 		let time_offset = time::UtcOffset::current_local_offset().unwrap_or(time::UtcOffset::UTC);
// 		let timer = tracing_subscriber::fmt::time::OffsetTime::new(time_offset, timer);

// 		Self { timer }
// 	}
// }

// impl<S, N> FormatEvent<S, N> for CustomFormat
// where
// 	S: Subscriber + for<'a> LookupSpan<'a>,
// 	N: for<'a> FormatFields<'a> + 'static,
// {
// 	fn format_event(
// 		&self,
// 		ctx: &FmtContext<'_, S, N>,
// 		mut writer: Writer<'_>,
// 		event: &Event<'_>,
// 	) -> std::fmt::Result {
// 		let meta = event.normalized_metadata();
// 		let meta = meta.as_ref().unwrap_or_else(|| event.metadata());

// 		self.timer.format_time(&mut writer)?;
// 		writer.write_char(' ')?;

// 		write!(writer, "{} ", FmtLevel(*meta.level()))?;

// 		ctx.format_fields(writer.by_ref(), event)?;

// 		writeln!(writer)
// 	}
// }

// struct FmtLevel(Level);

// impl std::fmt::Display for FmtLevel {
// 	fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
// 		match self.0 {
// 			Level::TRACE => f.pad("[trace]"),
// 			Level::DEBUG => f.pad("[debug]"),
// 			Level::INFO => f.pad("[info]"),
// 			Level::WARN => f.pad("[warn]"),
// 			Level::ERROR => f.pad("[error]"),
// 		}
// 	}
// }

// fn format() -> Format<Full, OffsetTime<Vec<BorrowedFormatItem<'static>>>> {
// 	let timer = time::format_description::parse(
// 		"[year]-[month padding:zero]-[day padding:zero] \
// 		[hour repr:24]:[minute padding:zero]:[second padding:zero].[subsecond digits:3]",
// 	)
// 	.expect("Failed to parse date-time format");

// 	let time_offset = time::UtcOffset::current_local_offset().unwrap_or(time::UtcOffset::UTC);
// 	let timer = tracing_subscriber::fmt::time::OffsetTime::new(time_offset, timer);

// 	let result = Format::default().with_ansi(false).with_timer(timer);
// 	result
// }
