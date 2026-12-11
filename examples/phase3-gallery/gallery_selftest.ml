open Owebview_scheme

let fixture = {|<svg xmlns="http://www.w3.org/2000/svg" width="2" height="2"/>|}

let write root name =
  Out_channel.with_open_bin (Filename.concat root name) (fun oc -> output_string oc fixture)

let add : (unit, unit, string) Ipc.cmd =
  Ipc.cmd "test.add" ~arg:(Jsont.null ()) ~ok:(Jsont.null ()) ~err:Jsont.string

let done_ : (string, unit, string) Ipc.cmd =
  Ipc.cmd "test.done" ~arg:Jsont.string ~ok:(Jsont.null ()) ~err:Jsont.string

let test_script = {js|
window.addEventListener("DOMContentLoaded", async () => {
  const waitFor = async (test, label) => {
    for (let i = 0; i < 400; i++) {
      if (test()) return;
      await new Promise(resolve => setTimeout(resolve, 50));
    }
    throw new Error("timeout: " + label);
  };
  try {
    await waitFor(() => document.querySelectorAll(".card").length === 1, "initial catalog");
    const added = await window.__ocaml_ipc.call("test.add", null);
    if (added.status !== "ok") throw new Error("test.add failed");
    await waitFor(() => document.querySelectorAll(".card").length === 2, "refresh event");
    document.querySelector(".card").click();
    const image = document.querySelector("#preview-image");
    await waitFor(() => image.complete && image.naturalWidth === 2, "blob preview");
    if (!document.querySelector("#preview").open) throw new Error("preview not open");
    const missing = await fetch("/api/image?id=missing.svg");
    if (missing.status !== 404) throw new Error("missing image status " + missing.status);
    await window.__ocaml_ipc.call("test.done", "");
  } catch (e) {
    await window.__ocaml_ipc.call("test.done", String(e));
  }
  window.__test_exit();
});
|js}

let () =
  let root = Filename.temp_dir "gallery-selftest" "" in
  Fun.protect
    ~finally:(fun () ->
        Array.iter (fun name -> Sys.remove (Filename.concat root name)) (Sys.readdir root);
        Sys.rmdir root)
    (fun () ->
      write root "first.svg";
      let state = Gallery.create root in
      let result = ref 1 in
      Scheme.prepare ();
      let webview = Webview.create ~debug:false () in
      let runner = Runner_eio.create () in
      let host =
        Ipc_owebview.create ~allowed_origins:[ Scheme.origin ] ~runner webview
      in
      Webview.dispatch webview (fun w ->
          Webview_desktop.Menu.set w [
            ("File", [ Webview_desktop.Menu.item "Refresh" (fun () ->
                 Ipc_owebview.emit host Gallery.changed ()) ])
          ]);
      Ipc_owebview.handle host Gallery.list_assets (Gallery.catalog_for state);
      Ipc_owebview.handle host add (fun () ->
          write root "second.svg";
          Ipc_owebview.emit host Gallery.changed ();
          Ok ());
      Ipc_owebview.handle host done_ (fun error ->
          if error = "" then (print_endline "gallery self-test passed"; result := 0)
          else prerr_endline error;
          Ok ());
      Webview.bind webview "__test_exit" (fun _ _ -> Webview.terminate webview);
      let csp = Router.default_csp ^ "; img-src 'self' blob:" in
      let router = Router.create ~csp Assets.files in
      Router.add_dynamic router "/api/image" (Gallery.image_handler runner state);
      Scheme.register webview (Router.handler router);
      Scheme.guard_navigation webview;
      Webview.init webview test_script;
      ignore (Thread.create (fun () ->
          Thread.delay 40.;
          prerr_endline "gallery self-test timeout";
          Webview.dispatch webview Webview.terminate) ());
      Webview.navigate webview (Scheme.origin ^ "/");
      Webview.run webview;
      Ipc_owebview.close host;
      Webview.destroy webview;
      if !result <> 0 then failwith "gallery self-test failed")
