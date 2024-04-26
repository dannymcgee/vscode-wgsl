struct Unsized {
	data: array<f32>,
}

fn unacceptable_unsized(arg: Unsized) {}
