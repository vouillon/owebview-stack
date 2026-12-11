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

Not yet done: Lwt runner, streaming channels, Phase 3 reference app, Phase 4
bundler/CI template, and Phase 5 OS capability packages.
