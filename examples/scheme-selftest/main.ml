(* Tier-2 style self-terminating integration test: exits 0 on success. *)
open Owebview_scheme

type result = { esm : bool; wasm : bool; len : int; sum : int; csp : bool;
                blob_image : bool; spoof_blocked : bool; frame_blocked : bool;
                frame_sent : bool; frame_denied : bool; err : string }
let result_jsont : result Jsont.t =
  Jsont.Object.map (fun esm wasm len sum csp blob_image spoof_blocked frame_blocked
                         frame_sent frame_denied err ->
      { esm; wasm; len; sum; csp; blob_image; spoof_blocked; frame_blocked;
        frame_sent; frame_denied; err })
  |> Jsont.Object.mem "esm" Jsont.bool ~enc:(fun r -> r.esm)
  |> Jsont.Object.mem "wasm" Jsont.bool ~enc:(fun r -> r.wasm)
  |> Jsont.Object.mem "len" Jsont.int ~enc:(fun r -> r.len)
  |> Jsont.Object.mem "sum" Jsont.int ~enc:(fun r -> r.sum)
  |> Jsont.Object.mem "csp" Jsont.bool ~enc:(fun r -> r.csp)
  |> Jsont.Object.mem "blob_image" Jsont.bool ~enc:(fun r -> r.blob_image)
  |> Jsont.Object.mem "spoof_blocked" Jsont.bool ~enc:(fun r -> r.spoof_blocked)
  |> Jsont.Object.mem "frame_blocked" Jsont.bool ~enc:(fun r -> r.frame_blocked)
  |> Jsont.Object.mem "frame_sent" Jsont.bool ~enc:(fun r -> r.frame_sent)
  |> Jsont.Object.mem "frame_denied" Jsont.bool ~enc:(fun r -> r.frame_denied)
  |> Jsont.Object.mem "err" Jsont.string ~enc:(fun r -> r.err)
  |> Jsont.Object.finish

let test_done : (result, unit, string) Ipc.cmd =
  Ipc.cmd "test.done" ~arg:result_jsont ~ok:(Jsont.null ()) ~err:Jsont.string

let protected : (unit, unit, string) Ipc.cmd =
  Ipc.cmd "test.protected" ~arg:(Jsont.null ()) ~ok:(Jsont.null ()) ~err:Jsont.string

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
  let protected_calls = Atomic.make 0 in
  Ipc_owebview.handle h protected (fun () ->
      Atomic.incr protected_calls;
      Ok ());
  Ipc_owebview.handle h test_done (fun r ->
      Printf.printf "result: esm=%b wasm=%b len=%d sum=%d csp_blocked=%b blob_image=%b spoof_blocked=%b frame_blocked=%b frame_sent=%b frame_denied=%b err=%S\n%!"
        r.esm r.wasm r.len r.sum r.csp r.blob_image r.spoof_blocked r.frame_blocked
        r.frame_sent r.frame_denied r.err;
      if r.esm && r.wasm && r.len = size && r.sum = expected_sum && r.csp
         && r.blob_image && r.spoof_blocked && r.frame_blocked
         && Atomic.get protected_calls = 0 && r.err = ""
      then exit_code := 0;
      Ok ());
  Webview.bind w "__test_exit" (fun _ _ -> Webview.terminate w);
  let csp =
    Printf.sprintf
      "default-src 'self'; script-src 'self' %s 'wasm-unsafe-eval'; object-src 'none'; \
       base-uri 'none'; frame-src 'self'; img-src 'self' blob:" Scheme.origin
  in
  let router = Router.create ~csp Assets.files in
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
