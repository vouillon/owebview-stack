# owebview stack — IPC, runners, and custom scheme

| dir | package | status |
|---|---|---|
| `core/` | `owebview-ipc.core` | typed `cmd`/`event`, wire envelopes, router (pure, JS-safe) |
| `host/` | `owebview-ipc.host` | `Host.Make(W : WEBVIEW)` functor, bootstrap JS, origin gate, safe close |
| `client/` | `owebview-ipc.client` | Brr client: `call`, `on` |
| `runner-threads/` | `owebview-runner-threads` | bounded thread pool |
| `runner-eio/` | `owebview-runner-eio` | Eio on a background domain, fiber per RPC, cancel on close |
| `scheme/` | `owebview-scheme` | platform URI hooks, embedded/dev assets, dynamic binary responses, origin and navigation guards |

`Host.Make` takes any module with `init/bind/return/eval/dispatch`; wire it to
`owebview` once installed. Router tests run with `dune test`; IPC/runner tests
use a fake webview and run with `dune exec ./test/test_ipc.exe`.

`Scheme.prepare ()` must run before `Webview.create` on macOS. Register the
router and call `Scheme.guard_navigation` before navigating to `Scheme.origin`;
also pass `[Scheme.origin]` to the IPC host's `allowed_origins` option. On
Windows the normalized origin is `https://app.localhost`; on macOS and Linux
it is `app://localhost`.

The scheme self-test in `examples/scheme-selftest/` exercises embedded ES
modules, Wasm streaming, and an 8 MiB `Bigarray` response. The Linux build and
unit tests run locally; native WebView integration and macOS/Windows builds
need their respective CI hosts.

`examples/phase3-gallery/` is the first Phase 3 dogfood app. It lists top-level
image files in a local directory, uses typed IPC on the Eio runner, and fetches
selected images as raw binary responses. Run it with
`dune exec ./examples/phase3-gallery/main.exe -- /path/to/images`, set
`TAURI_LITE_IMAGE_DIR`, or select a directory using **File > Open folder...**
or the Open folder button. Refresh using the menu or button; individual
images are capped at 128 MiB. The native folder dialog runs on the GUI thread.

The gallery has catalog unit tests (`dune exec
./examples/phase3-gallery/test_gallery.exe`) and a self-terminating WebView
integration test (`dune exec ./examples/phase3-gallery/gallery_selftest.exe`).
On headless Linux, run the integration test with `WEBKIT_DISABLE_DMABUF_RENDERER=1
xvfb-run -a`. The dialog and menu interactions still require manual testing.

Not yet done: Lwt runner, streaming channels, Phase 4 bundler, and Phase 5 OS
capability packages.
