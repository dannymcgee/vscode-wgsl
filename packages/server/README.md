# WGSL Language Server

A language server for WebGPU Shading Language, implementing the
[language server protocol](https://microsoft.github.io/language-server-protocol/).

The server is implemented in Rust using a very small subset of
[Bevy Engine](https://bevyengine.org/), with a plugin for each of its supported
language-feature providers, and a custom runner that calls `app.update()` once
for each notification or request received from the client.
