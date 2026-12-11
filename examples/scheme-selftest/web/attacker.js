const origin = new URL(location.href).searchParams.get("origin");
const envelope = { id: 1001, cmd: "test.protected", arg: null, origin };
const message = JSON.stringify({
  id: "frame-forgery",
  method: "__ocaml_ipc_call",
  params: [JSON.stringify(envelope)]
});
let sent = false;
if (window.webkit?.messageHandlers?.__webview__) {
  window.webkit.messageHandlers.__webview__.postMessage(message);
  sent = true;
} else if (window.chrome?.webview) {
  window.chrome.webview.postMessage(message);
  sent = true;
}
window.parent.postMessage({ kind: "frame-probe", bridge: typeof window.__ocaml_ipc, sent }, "*");
