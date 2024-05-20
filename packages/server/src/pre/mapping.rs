use core::fmt;
use std::cmp::Ordering;

use gramatika::Position;
use parser::Span;

#[derive(Clone, Default)]
pub struct SourceMap(Vec<(Span, Span)>);

impl SourceMap {
	pub fn to_src(&self, needle: Span) -> Option<Span> {
		match self.find_index_by_dest(needle) {
			Some(index) => {
				let (dest, src) = self.0[index];
				if dest == src {
					return Some(needle);
				}

				let offset = compute_offset(needle, dest.start, src.start);
				Some(apply_offset(needle, offset))
			}
			None => {
				let start_idx = self.find_index_by_dest_pos(needle.start)?;
				let (dest_start, src_start) = self.0[start_idx];
				let start_offset = compute_offset(needle, dest_start.start, src_start.start);

				let end_idx = self.find_index_by_dest_pos(needle.end)?;
				let (dest_end, src_end) = self.0[end_idx];
				let end_offset = compute_offset(needle, dest_end.end, src_end.end);

				Some(apply_offsets(needle, start_offset, end_offset))
			}
		}
	}

	pub fn to_dest(&self, needle: Span) -> Option<Span> {
		match self.find_index_by_src(needle) {
			Some(index) => {
				let (dest, src) = self.0[index];
				if dest == src {
					return Some(needle);
				}

				let offset = compute_offset(needle, src.start, dest.start);
				Some(apply_offset(needle, offset))
			}
			None => {
				let start_idx = self.find_index_by_src_pos(needle.start)?;
				let (dest_start, src_start) = self.0[start_idx];
				let start_offset = compute_offset(needle, src_start.start, dest_start.start);

				let end_idx = self.find_index_by_src_pos(needle.end)?;
				let (dest_end, src_end) = self.0[end_idx];
				let end_offset = compute_offset(needle, src_end.end, dest_end.end);

				Some(apply_offsets(needle, start_offset, end_offset))
			}
		}
	}

	pub(super) fn define(&mut self, dest: Span, src: Span) {
		self.0.push((dest, src));
	}

	fn find_index_by_dest(&self, dest: Span) -> Option<usize> {
		self.0
			.binary_search_by(|&(d, _s)| {
				if d.contains(dest) {
					Ordering::Equal
				} else {
					d.cmp(&dest)
				}
			})
			.ok()
	}

	fn find_index_by_dest_pos(&self, pos: Position) -> Option<usize> {
		let span = Span {
			start: pos,
			end: pos,
		};
		self.find_index_by_dest(span)
	}

	fn find_index_by_src(&self, src: Span) -> Option<usize> {
		self.0
			.binary_search_by(|&(_d, s)| {
				if s.contains(src) {
					Ordering::Equal
				} else {
					s.cmp(&src)
				}
			})
			.ok()
	}

	fn find_index_by_src_pos(&self, pos: Position) -> Option<usize> {
		let span = Span {
			start: pos,
			end: pos,
		};
		self.find_index_by_src(span)
	}
}

fn compute_offset(needle: Span, from: Position, to: Position) -> (isize, isize) {
	let line = (to.line as isize) - (from.line as isize);
	let character = if line == 0 && needle.start.line == from.line {
		(to.character as isize) - (from.character as isize)
	} else {
		0
	};

	(line, character)
}

fn apply_offset(target: Span, (offset_line, offset_char): (isize, isize)) -> Span {
	let start_line = (target.start.line as isize) + offset_line;
	let start_char = (target.start.character as isize) + offset_char;

	let end_line = (target.end.line as isize) + offset_line;
	let end_char = (target.end.character as isize) + offset_char;

	assert!(start_line >= 0 && start_char >= 0 && end_line >= 0 && end_char >= 0);

	Span::new(
		(start_line as _, start_char as _),
		(end_line as _, end_char as _),
	)
}

fn apply_offsets(
	target: Span,
	(offset_start_line, offset_start_char): (isize, isize),
	(offset_end_line, offset_end_char): (isize, isize),
) -> Span {
	let start_line = (target.start.line as isize) + offset_start_line;
	let start_char = (target.start.character as isize) + offset_start_char;

	let end_line = (target.end.line as isize) + offset_end_line;
	let end_char = (target.end.character as isize) + offset_end_char;

	assert!(start_line >= 0 && start_char >= 0 && end_line >= 0 && end_char >= 0);

	Span::new(
		(start_line as _, start_char as _),
		(end_line as _, end_char as _),
	)
}

impl fmt::Debug for SourceMap {
	fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
		write!(f, "(SourceMap")?;

		if f.alternate() {
			writeln!(f)?;
		} else {
			write!(f, " ")?;
		}

		for (idx, (dest, src)) in self.0.iter().enumerate() {
			if f.alternate() {
				writeln!(f, "  ({dest:?}) -> ({src:?})")?;
			} else {
				write!(f, "({dest:?}) -> ({src:?})")?;

				if idx < self.0.len() - 1 {
					write!(f, ", ")?;
				}
			}
		}

		write!(f, ")")
	}
}
