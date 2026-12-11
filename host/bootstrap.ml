(* Injected with [Webview.init] before document load. *)
let js ~capability_json ~allowed_origins_json =
  "(function () {\n  var allowedOrigins = " ^ allowed_origins_json ^ {js|;
  if (window !== window.top) return;
  if (allowedOrigins !== null && !allowedOrigins.includes(location.origin)) return;
|js} ^ "  var capability = " ^ capability_json ^ {js|;
  if (window.__ocaml_ipc) return;
  var next = 0, listeners = new Map();
  function call(cmd, arg) {
    var env = { id: ++next, cmd: cmd, arg: arg === undefined ? null : arg,
                origin: location.origin, capability: capability };
    return window.__ocaml_ipc_call(JSON.stringify(env));
  }
  function on(name, f) {
    var s = listeners.get(name); if (!s) listeners.set(name, s = new Set());
    s.add(f); return function unsubscribe() { s.delete(f); };
  }
  window.__ocaml_ipc_recv_event = function (name, payload) {
    var s = listeners.get(name); if (!s) return;
    s.forEach(function (f) { try { f(payload); } catch (e) { console.error(e); } });
  };
  Object.defineProperty(window, "__ocaml_ipc", {
    value: Object.freeze({ call: call, on: on }) });
})();|js}
