const r = { esm: false, wasm: false, len: 0, sum: 0, csp: false, err: "" };
try {
  r.esm = (await import("/mod.js")).value === 42;
  const w = await WebAssembly.instantiateStreaming(fetch("/min.wasm"));
  r.wasm = w.instance instanceof WebAssembly.Instance;
  const buf = await (await fetch("/api/blob/big")).arrayBuffer();
  r.len = buf.byteLength;
  const u = new Uint8Array(buf); let s = 0;
  for (let i = 0; i < u.length; i++) s += u[i];
  r.sum = s;
  try { await fetch("https://example.com/"); } catch (e) { r.csp = true; }
} catch (e) { r.err = String(e); }
await window.__ocaml_ipc.call("test.done", r);
