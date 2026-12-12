# owebview stack — IPC, runners, and custom scheme

| dir | package | status |
|---|---|---|
| `core/` | `owebview-ipc.core` | typed `cmd`/`event`, wire envelopes, router (pure, JS-safe) |
| `host/` | `owebview-ipc.host` | `Host.Make(W : WEBVIEW)` functor, guarded bootstrap, capability check, safe close |
| `client/` | `owebview-ipc.client` | Brr client: `call`, `on` |
| `runner-threads/` | `owebview-runner-threads` | bounded thread pool |
| `runner-eio/` | `owebview-runner-eio` | Eio on a background domain, fiber per RPC, cancel on close |
| `scheme/` | `owebview-scheme` | platform URI hooks, embedded/dev assets, dynamic binary responses, origin and navigation guards |
| `bundle/` | `ocaml-bundle` | initial Linux `.deb`, macOS `.app`/`.dmg`, and Windows NSIS packager |
| `secrets/` | `os-secrets` | system credential storage for binary secrets |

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

## System credentials

The standalone `os-secrets` package stores binary secrets in the current
user's Keychain (macOS), Secret Service (Linux), or Credential Manager
(Windows):

```ocaml
Os_secrets.set ~service:"my-app" ~account:"alice" (Bytes.of_string "example");
let secret = Os_secrets.get ~service:"my-app" ~account:"alice" in
Os_secrets.delete ~service:"my-app" ~account:"alice";
secret
```

`set` replaces an existing entry, `get` returns `None` when absent, and
`delete` succeeds if absent. Service and account are nonempty byte strings of
up to 512 bytes; secrets may contain any bytes and are limited to 2560 bytes.
Identifiers are namespaced but are metadata, not secrets. OS failures raise
`Failure`. Calls are synchronous and may block or prompt to unlock a keyring:
run them off the GUI thread. Secret values can remain in OCaml-managed memory;
the library does not guarantee erasure.

On Linux, building requires `pkg-config` and libsecret development files
(for example `libsecret-1-dev` on Debian/Ubuntu). At runtime an available,
unlocked Secret Service collection is required. The OS controls access and
persistence; applications should handle locked or unavailable stores.

The gallery has catalog unit tests (`dune exec
./examples/phase3-gallery/test_gallery.exe`) and a self-terminating WebView
integration test (`dune exec ./examples/phase3-gallery/gallery_selftest.exe`).
On headless Linux, run the integration test with `WEBKIT_DISABLE_DMABUF_RENDERER=1
xvfb-run -a`. The dialog and menu interactions still require manual testing.

## Gallery CI artifacts

Run the `ci` workflow manually with a numeric version, or push a numeric tag
such as `v1.2.3`, to build and test the gallery. Download its Linux `.deb`,
macOS `.dmg`, and Windows NSIS installer from that run's artifacts. Other tags
do not produce packages. This does not publish a GitHub Release.
Each artifact includes a SHA-256 checksum file; on Linux use
`sha256sum -c gallery-linux.sha256`, and on macOS use
`shasum -a 256 -c gallery-macos.sha256` from the download directory. On
Windows, compare `Get-FileHash -Algorithm SHA256 gallery-windows-setup.exe`
with `gallery-windows.sha256`. These checks detect corruption, not authenticity.
These are example packages: the Linux maintainer metadata is a placeholder,
the macOS and Windows packages are unsigned, macOS is not notarized, and the
Windows package requires WebView2 to be installed separately. Linux packages
target the runner distribution and may not work on other distributions.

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
  (manpage "packaging/myapp.1")
  (strip true)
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
is compressed when packaged. Optional `manpage` supplies an uncompressed
section 1 manual page, installed as `/usr/share/man/man1/<bundle_id>.1.gz`.
`(strip true)` strips the packaged copy with `strip --strip-unneeded`; it
defaults to `false` to preserve debugging information. Supply accurate
metadata for a release; the tool does not guarantee Debian-policy compliance.

## macOS app packaging

On macOS, `ocaml-bundle app` creates an unsigned `.app` from a prebuilt
Mach-O executable:

```lisp
(app
 (name "My App")
 (bundle_id "org.example.myapp")
 (version "0.1.0")
 (executable "_build/default/bin/myapp.exe")
 (description "A local desktop application")
 (macos
  (min_version "13.0")
  (icon "packaging/myapp.icns")))
```

```sh
dune exec ocaml-bundle -- app --manifest bundle.sexp --output MyApp.app
dune exec ocaml-bundle -- dmg --manifest bundle.sexp --output MyApp.dmg
```

The icon is optional and must already be an `.icns` file. Neither output may
already exist; the binary is installed under `Contents/MacOS/<bundle_id>`.
Versions must contain one to three numeric components. `otool` checks every
Mach-O slice and rejects direct non-system dynamic-library references; the
tool does not bundle libraries or discover libraries loaded dynamically at
runtime. A manifest may contain both `linux` and `macos` sections; the root
SVG `icon`, `categories` and `long_description` apply only to Debian packages.
The `.dmg` contains the `.app` and is created using `hdiutil`. By default the
app is unsigned. Pass `--sign "Developer ID Application: ..."` to sign the
app with hardened runtime, or `--sign -` for an ad-hoc signature. Add
`--timestamp` to request a secure timestamp (requires network access and a
non-ad-hoc identity). A `(entitlements "path/to/entitlements.plist")` field
in the `macos` section requires signing and supplies the entitlements file.
Paths are relative to the manifest. For `.dmg`, add `--sign-dmg` to sign the
image as well as the contained app; this requires `--sign`.

To notarize and staple the disk image, first store Apple notarization credentials
in a keychain profile with `xcrun notarytool store-credentials`, then run:

```sh
dune exec ocaml-bundle -- dmg --manifest bundle.sexp --output MyApp.dmg \
  --sign "Developer ID Application: ..." --timestamp --sign-dmg \
  --notary-profile "my-profile"
```

Notarization requires a Developer ID signing identity, secure timestamps,
network access, and an accessible keychain profile. It submits the signed
image to Apple and publishes the output only after acceptance and stapling.
For a standalone app, use `app` instead of `dmg` and omit `--sign-dmg`. The
app is zipped with `ditto` for submission, then stapled after acceptance. An
incomplete app may be visible during packaging and is removed on failure.
Icon conversion is not implemented.

## Windows NSIS packaging

On Windows, install NSIS 3 and make `makensis` available on `PATH`. Add an
empty `(windows)` section to the manifest and run:

```powershell
opam exec -- dune exec ocaml-bundle -- nsis --manifest bundle.sexp --output MyApp-setup.exe
```

The prebuilt executable must be a PE executable for x86, x86-64 or ARM64.
The installer is per-user, defaults to `%LOCALAPPDATA%\Programs\<bundle_id>`,
adds a Start Menu shortcut and uninstall entry, and does not overwrite an
existing output installer. Uninstall removes only the files and shortcut it
installed. App names containing `$` or double quotes are currently rejected
to prevent NSIS script injection.

By default the installer does not bundle runtime dependencies. To provision
WebView2, obtain Microsoft's Evergreen Bootstrapper, verify its origin and
signature, and supply its path relative to the manifest:

```lisp
(windows (webview2_bootstrapper "packaging/MicrosoftEdgeWebview2Setup.exe"))
```

The installer checks machine and current-user WebView2 Runtime registrations,
then runs the bundled bootstrapper only if the runtime is missing. The
bootstrapper downloads the runtime from Microsoft, so installation requires
network access when it is absent. Installation fails if bootstrapping fails
or the runtime is still missing. The bundler checks the bootstrapper is a PE
executable but does **not** verify its publisher or signature. Without this
option, install WebView2 separately. Other runtime dependencies, target
architecture checks, and file/URL associations are not handled.

To sign the installer, put Windows SDK `signtool.exe` on `PATH` and provide
the 40-digit SHA-1 thumbprint of a code-signing certificate with an accessible
private key in the current user's `My` certificate store:

```powershell
opam exec -- dune exec ocaml-bundle -- nsis --manifest bundle.sexp --output MyApp-setup.exe `
  --windows-sign THUMBPRINT --windows-timestamp https://timestamp.example.com
```

The RFC 3161 timestamp URL is optional; SHA-256 is used for both file and
timestamp digests. Signing or timestamping warnings fail the build. Add
`--windows-sign-app` to sign a staged copy of the app before packaging, using
the same certificate and timestamp settings; the original binary is not
modified. Add `--windows-sign-uninstaller` to sign the NSIS-generated
uninstaller with the same settings. Since NSIS runs that signing hook through
a shell, this option only accepts timestamp URLs containing letters, digits,
`:`, `/`, `.`, `-`, and `_`, and output paths must not contain `%` or `!`.
No private keys or passwords are stored in the manifest. Self-signed
certificates are suitable for testing, not public trust.

Not yet done: Linux formats other than `.deb`, release CI, Lwt runner,
streaming channels, and Phase 5 OS capability packages.
