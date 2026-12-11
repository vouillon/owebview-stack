# owebview stack — IPC, runners, and custom scheme

| dir | package | status |
|---|---|---|
| `core/` | `owebview-ipc.core` | typed `cmd`/`event`, wire envelopes, router (pure, JS-safe) |
| `host/` | `owebview-ipc.host` | `Host.Make(W : WEBVIEW)` functor, guarded bootstrap, capability check, safe close |
| `client/` | `owebview-ipc.client` | Brr client: `call`, `on` |
| `runner-threads/` | `owebview-runner-threads` | bounded thread pool |
| `runner-eio/` | `owebview-runner-eio` | Eio on a background domain, fiber per RPC, cancel on close |
| `scheme/` | `owebview-scheme` | platform URI hooks, embedded/dev assets, dynamic binary responses, origin and navigation guards |
| `bundle/` | `ocaml-bundle` | initial Linux `.deb` packager |

`Host.Make` takes any module with `init/bind/return/eval/dispatch`; wire it to
`owebview` once installed. Router tests run with `dune test`; IPC/runner tests
use a fake webview and run with `dune exec ./test/test_ipc.exe`.

The host requires an explicit `allowed_origins` list. It generates a random
per-WebView capability; the document-start bootstrap captures it only in an
allowed top-level document. Calls without it are rejected.
`unsafe_allow_any_origin:true` opts out of the
origin restriction and must only be used with fully trusted content (the
`minimal-html` example needs it because `set_html` has an opaque origin).

This is a mitigation, **not native sender-origin verification**: stock
`owebview` does not identify the calling frame. All scripts in an allowed
document are privileged; same-origin frames may access the top-level bridge.
Install a navigation guard before loading the page, use a strict CSP, and do
not load untrusted scripts or frames (the asset router's default CSP blocks
frames). Navigation must be blocked before it
happens: pending replies and push events are not protected against delivery to
a replacement document.

`Scheme.prepare ()` must run before `Webview.create` on macOS. Register the
router and call `Scheme.guard_navigation` before navigating to `Scheme.origin`;
also pass `[Scheme.origin]` to the IPC host's `allowed_origins` option. On
Windows the normalized origin is `https://app.localhost`; on macOS and Linux
it is `app://localhost`.
On Windows, serving assets to cross-origin frames requires WebView2 SDK
1.0.2365.46 or newer and a runtime supporting `ICoreWebView2_22`. Otherwise
the legacy filter handles only main and same-origin frames. The default router
CSP blocks frames.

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

## Linux Debian packaging

`ocaml-bundle deb` packages a prebuilt native Linux executable for the build
machine's architecture. It requires `dpkg`, `dpkg-deb`, `dpkg-shlibdeps`
(`dpkg-dev`), `binutils`, and `gzip`. For example:

```lisp
(app
 (name "My App")
 (bundle_id "org.example.myapp")
 (version "0.1.0-1")
 (executable "_build/default/bin/myapp.exe")
 (description "A local desktop application")
 (long_description "A longer description of the application.")
 (categories ("Utility"))
 (linux
  (maintainer "Package Maintainers <maintainers@example.invalid>")
  (copyright "packaging/copyright")
  (changelog "packaging/changelog")
  (depends ("libwebkit2gtk-4.1-0" "libgtk-3-0"))))
```

Save this as `bundle.sexp`, replace the example maintainer and dependency list
with the application's actual metadata, and run:

```sh
dune exec ocaml-bundle -- deb --manifest bundle.sexp --output myapp.deb
```

Paths in the manifest are relative to the manifest. An optional `(icon
"path/to/icon.svg")` installs a scalable hicolor icon. The output must not
already exist. The executable, desktop file and icon are installed under
`/usr/bin` and `/usr/share`; unsupported manifest fields are rejected.
`dpkg-shlibdeps` discovers versioned dependencies for linked libraries from the
build machine's package database. Executables with RPATH/RUNPATH or absolute
library references are rejected; private libraries are not bundled.
`(depends (...))` adds package names for runtime
requirements not detectable from linked libraries, such as plugins loaded with
`dlopen`. The tool does not bundle shared libraries or ensure portability to
another distribution or detect every runtime dependency: build against the
target distribution and review the generated dependencies.

The optional `long_description` supports paragraphs separated by blank lines.
`copyright` and `changelog` are paths to existing metadata files; the latter
is compressed when packaged. Supply accurate metadata for a release. This
initial packager does not provide manual pages or strip binaries and does not
guarantee Debian-policy compliance.

Not yet done: macOS/Windows bundlers and signing, Linux formats other than
`.deb`, release CI, Lwt runner, streaming channels, and Phase 5 OS capability
packages.
