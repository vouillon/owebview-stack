(* Minimal app: vanilla HTML frontend, typed host commands, push events. *)
let greet : (string, string, string) Ipc.cmd =
  Ipc.cmd "greet" ~arg:Jsont.string ~ok:Jsont.string ~err:Jsont.string
let tick : int Ipc.event = Ipc.event "tick" ~payload:Jsont.int

let html = {|<!doctype html><body><h1>Tauri-lite OCaml</h1>
<input id=n value=world><button id=b>Greet</button><pre id=out></pre>
<script>
document.getElementById('b').onclick = async () => {
  const r = await window.__ocaml_ipc.call('greet', document.getElementById('n').value);
  out.textContent += JSON.stringify(r) + "\n";
};
window.__ocaml_ipc.on('tick', n => out.textContent += 'tick ' + n + "\n");
</script></body>|}

let () =
  let w = Webview.create ~debug:true () in
  let runner = Runner_threads.create () in
  let h = Ipc_owebview.create ~unsafe_allow_any_origin:true ~runner w in
  Ipc_owebview.handle h greet (fun n ->
      if n = "" then Error "empty name" else Ok ("Hello, " ^ n ^ "!"));
  Webview.set_title w "owebview-ipc demo";
  Webview.set_size w ~width:600 ~height:400 Webview.Hint_none;
  Webview.set_html w html;
  let _ticker = Thread.create (fun () ->
      for i = 1 to 5 do Thread.delay 1.0; Ipc_owebview.emit h tick i done) () in
  Webview.run w;
  Ipc_owebview.close h;
  Webview.destroy w
