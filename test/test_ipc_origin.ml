let protected : (unit, unit, string) Ipc.cmd =
  Ipc.cmd "test.protected" ~arg:(Jsont.null ()) ~ok:(Jsont.null ()) ~err:Jsont.string

let test_script = {js|
window.addEventListener("DOMContentLoaded", async function () {
  try {
    const absent = typeof window.__ocaml_ipc === "undefined";
    const reply = await window.__ocaml_ipc_call(JSON.stringify({
      id: 1, cmd: "test.protected", arg: null, origin: "https://trusted.invalid"
    }));
    window.__security_test_done(absent && reply.status === "proto_err" &&
      reply.message === "unauthorized");
  } catch (e) {
    window.__security_test_done(false);
  }
});
|js}

let () =
  let success = ref false in
  let calls = Atomic.make 0 in
  let w = Webview.create ~debug:false () in
  let runner = Runner_threads.create () in
  let host =
    Ipc_owebview.create ~allowed_origins:["https://trusted.invalid"] ~runner w
  in
  Ipc_owebview.handle host protected (fun () -> Atomic.incr calls; Ok ());
  Webview.bind w "__security_test_done" (fun _ args ->
      (match Jsont_bytesrw.decode_string (Jsont.list Jsont.bool) args with
       | Ok [true] when Atomic.get calls = 0 -> success := true
       | _ -> ());
      Webview.terminate w);
  Webview.init w test_script;
  ignore (Thread.create (fun () ->
      Thread.delay 40.;
      prerr_endline "IPC origin test timeout";
      Webview.dispatch w Webview.terminate) ());
  Webview.set_html w "<!doctype html><title>untrusted</title>";
  Webview.run w;
  Ipc_owebview.close host;
  Webview.destroy w;
  if !success then print_endline "untrusted document rejected"
  else failwith "untrusted document was not rejected"
