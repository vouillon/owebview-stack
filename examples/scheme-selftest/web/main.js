const r = { esm: false, wasm: false, len: 0, sum: 0, csp: false, blob_image: false,
  spoof_blocked: false, frame_blocked: false, frame_sent: false, frame_denied: false, err: "" };
try {
  const forged = await window.__ocaml_ipc_call(JSON.stringify({
    id: 999, cmd: "test.protected", arg: null, origin: location.origin
  }));
  r.spoof_blocked = forged.status === "proto_err" && forged.message === "unauthorized";
  const iframe = document.createElement("iframe");
  iframe.sandbox = "allow-scripts";
  iframe.src = "/attacker.html?origin=" + encodeURIComponent(location.origin);
  const previousReply = window.__webview__.onReply;
  let frameReply;
  window.__webview__.onReply = function(id, status, result) {
    if (id === "frame-forgery") {
      frameReply = { status, result: JSON.parse(result) };
      return;
    }
    return previousReply.call(this, id, status, result);
  };
  const frameMessage = new Promise((resolve, reject) => {
    let loaded = false;
    iframe.addEventListener("load", () => { loaded = true; });
    const timer = setTimeout(() => reject(new Error(`frame probe timeout (load event: ${loaded})`)), 10000);
    window.addEventListener("message", function onMessage(event) {
      if (event.source !== iframe.contentWindow || event.data?.kind !== "frame-probe") return;
      clearTimeout(timer);
      window.removeEventListener("message", onMessage);
      resolve(event.data);
    });
  });
  document.body.append(iframe);
  const frame = await frameMessage;
  if (frame.sent) await new Promise(resolve => setTimeout(resolve, 1500));
  r.frame_sent = frame.sent;
  r.frame_denied = !!frameReply && frameReply.status === 0 &&
    frameReply.result.message === "unauthorized";
  r.frame_blocked = frame.bridge === "undefined" &&
    (!frameReply || r.frame_denied);
  window.__webview__.onReply = previousReply;
  iframe.remove();
  r.esm = (await import("/mod.js")).value === 42;
  const w = await WebAssembly.instantiateStreaming(fetch("/min.wasm"));
  r.wasm = w.instance instanceof WebAssembly.Instance;
  const buf = await (await fetch("/api/blob/big")).arrayBuffer();
  r.len = buf.byteLength;
  const u = new Uint8Array(buf); let s = 0;
  for (let i = 0; i < u.length; i++) s += u[i];
  r.sum = s;
  const blob = new Blob(['<svg xmlns="http://www.w3.org/2000/svg" width="1" height="1"/>'],
    { type: "image/svg+xml" });
  const url = URL.createObjectURL(blob);
  try {
    const image = new Image();
    r.blob_image = await new Promise(resolve => {
      image.onload = () => resolve(image.naturalWidth === 1);
      image.onerror = () => resolve(false);
      image.src = url;
    });
  } finally {
    URL.revokeObjectURL(url);
  }
  try { await fetch("https://example.com/"); } catch (e) { r.csp = true; }
} catch (e) { r.err = String(e); }
await window.__ocaml_ipc.call("test.done", r);
window.__test_exit();
