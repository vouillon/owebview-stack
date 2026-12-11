(* Tier-2 style self-terminating integration test: exits 0 on success. *)
open Owebview_scheme

type result = { esm : bool; wasm : bool; len : int; sum : int; csp : bool; err : string }
let result_jsont : result Jsont.t =
  Jsont.Object.map (fun esm wasm len sum csp err -> { esm; wasm; len; sum; csp; err })
  |> Jsont.Object.mem "esm" Jsont.bool ~enc:(fun r -> r.esm)
  |> Jsont.Object.mem "wasm" Jsont.bool ~enc:(fun r -> r.wasm)
  |> Jsont.Object.mem "len" Jsont.int ~enc:(fun r -> r.len)
  |> Jsont.Object.mem "sum" Jsont.int ~enc:(fun r -> r.sum)
  |> Jsont.Object.mem "csp" Jsont.bool ~enc:(fun r -> r.csp)
  |> Jsont.Object.mem "err" Jsont.string ~enc:(fun r -> r.err)
  |> Jsont.Object.finish

let test_done : (result, unit, string) Ipc.cmd =
  Ipc.cmd "test.done" ~arg:result_jsont ~ok:(Jsont.null ()) ~err:Jsont.string

let size = 8 * 1024 * 1024
let blob =
  let a = Bigarray.Array1.create Bigarray.char Bigarray.c_layout size in
  for i = 0 to size - 1 do Bigarray.Array1.unsafe_set a i (Char.unsafe_chr (i land 255)) done;
  a
let expected_sum = (size / 256) * (255 * 256 / 2)

let () =
  let exit_code = ref 1 in
  Scheme.prepare ();
  let w = Webview.create ~debug:false () in
  let runner = Runner_threads.create () in
  let h = Ipc_owebview.create ~allowed_origins:[ Scheme.origin ] ~runner w in
  Ipc_owebview.handle h test_done (fun r ->
      Printf.printf "result: esm=%b wasm=%b len=%d sum=%d csp_blocked=%b err=%S\n%!"
        r.esm r.wasm r.len r.sum r.csp r.err;
      if r.esm && r.wasm && r.len = size && r.sum = expected_sum && r.csp && r.err = ""
      then exit_code := 0;
      Webview.dispatch w Webview.terminate;
      Ok ());
  let router = Router.create Assets.files in
  Router.add_dynamic router "/api/blob" (fun _req respond ->
      respond { Scheme.status = 200; content_type = "application/octet-stream";
                headers = []; body = Scheme.Bigstring blob });
  Scheme.register w (Router.handler router);
  Scheme.guard_navigation w;
  ignore (Thread.create (fun () -> Thread.delay 40.;
      prerr_endline "timeout"; Webview.dispatch w Webview.terminate) ());
  Webview.navigate w (Scheme.origin ^ "/");
  Webview.run w;
  Ipc_owebview.close h;
  Webview.destroy w;
  exit !exit_code
