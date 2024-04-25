@fragment
fn fragment(input: vec3<f32>) -> @location(0) vec4<f32> {
	return vec4<f32>(input, 1.0);
}
