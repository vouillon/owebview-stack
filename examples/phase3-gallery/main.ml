open Owebview_scheme

let () =
  let path =
    if Array.length Sys.argv > 1 then Sys.argv.(1)
    else Option.value (Sys.getenv_opt "TAURI_LITE_IMAGE_DIR") ~default:"."
  in
  let gallery = Gallery.create (Gallery.resolve_root path) in
  Scheme.prepare ();
  let webview = Webview.create ~debug:true () in
  let runner = Runner_eio.create () in
  let host =
    Ipc_owebview.create ~allowed_origins:[ Scheme.origin ] ~runner webview
  in
  let choose_directory () =
    match Webview_desktop.Dialog.open_directory webview ~title:"Choose image folder" () with
    | None -> ()
    | Some path ->
        runner.Ipc_host.Runner.submit (fun () ->
            match Gallery.set_root gallery path with
            | Ok () -> Ipc_owebview.emit host Gallery.changed ()
            | Error message -> Ipc_owebview.emit host Gallery.error message)
  in
  Ipc_owebview.handle host Gallery.list_assets (Gallery.catalog_for gallery);
  Ipc_owebview.handle host Gallery.choose_directory (fun () ->
      Webview.dispatch webview (fun _ -> choose_directory ());
      Ok ());
  let open Webview_desktop.Menu in
  let menus = [
    ("Asset Atlas", [ item ~key:'q' ~modifiers:[ Cmd ] "Quit"
                        (fun () -> Webview.terminate webview) ]);
    ("File", [
        item ~key:'o' ~modifiers:[ Cmd ] "Open folder..." choose_directory;
        item ~key:'r' ~modifiers:[ Cmd ] "Refresh"
          (fun () -> Ipc_owebview.emit host Gallery.changed ())
      ])
  ] in
  Webview.dispatch webview (fun w -> set w menus);
  Webview.set_title webview "Asset Atlas";
  Webview.set_size webview ~width:1000 ~height:720 Webview.Hint_none;
  let csp = Router.default_csp ^ "; img-src 'self' blob:" in
  let router = Router.create ~csp Assets.files in
  Router.add_dynamic router "/api/image" (Gallery.image_handler runner gallery);
  Scheme.register webview (Router.handler router);
  Scheme.guard_navigation webview;
  Webview.navigate webview (Scheme.origin ^ "/");
  Webview.run webview;
  Ipc_owebview.close host;
  Webview.destroy webview
