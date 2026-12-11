# owebview stack — Phase 1 (IPC + runners)

| dir | package | status |
|---|---|---|
| `core/` | `owebview-ipc.core` | typed `cmd`/`event`, wire envelopes, router (pure, JS-safe) |
| `host/` | `owebview-ipc.host` | `Host.Make(W : WEBVIEW)` functor, bootstrap JS, origin gate, safe close |
| `client/` | `owebview-ipc.client` | Brr client: `call`, `on` |
| `runner-threads/` | `owebview-runner-threads` | bounded thread pool |
| `runner-eio/` | `owebview-runner-eio` | Eio on a background domain, fiber per RPC, cancel on close |

`Host.Make` takes any module with `init/bind/return/eval/dispatch`; wire it to
`owebview` once installed. Tests use a fake webview: `dune test`.
Not yet done: Lwt runner, streaming channels, `owebview` example app, Phases 2–5.
