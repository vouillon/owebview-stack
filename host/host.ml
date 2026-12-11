(** Native side of the IPC bridge, abstract over the WebView binding so it
    works with [owebview] (or any webview-like module) and with test doubles. *)

module type WEBVIEW = sig
  type t
  val init : t -> string -> unit
  val bind : t -> string -> (string -> string -> unit) -> unit
      (* [bind w name f]: [f id req] where [req] is the JSON array of args. *)
  val return : t -> string -> int -> string -> unit
      (* [return w id status json_result] *)
  val eval : t -> string -> unit
  val dispatch : t -> (unit -> unit) -> unit
      (* Run a closure on the GUI thread; thread-safe. *)
end

module Runner = Runner
module Bootstrap = Bootstrap

let json_string j =
  match Jsont_bytesrw.encode_string Jsont.json j with
  | Ok s -> s | Error e -> failwith e

let parse_json s = Jsont_bytesrw.decode_string Jsont.json s

(* [req] = ["<envelope json string>"] ; also tolerate an inline object *)
let envelope_of_req req : (Ipc.call, string) result =
  let ( let* ) = Result.bind in
  let* j = parse_json req in
  match j with
  | Jsont.Array ([ Jsont.String (s, _) ], _) ->
      let* j = parse_json s in Ipc.decode_call j
  | Jsont.Array ([ (Jsont.Object _ as o) ], _) -> Ipc.decode_call o
  | _ -> Error "malformed request"

module Make (W : WEBVIEW) = struct
  type t = {
    w : W.t;
    router : Ipc.Router.t;
    runner : Runner.t;
    closing : bool Atomic.t;
    allowed_origins : string list option;
  }

  (** Run [f] on the GUI thread unless the window is closing. *)
  let post t f = if not (Atomic.get t.closing) then W.dispatch t.w (fun () ->
      if not (Atomic.get t.closing) then f ())

  let reply t id status j = post t (fun () -> W.return t.w id status (json_string j))

  let create ?allowed_origins ~runner w =
    let t = { w; router = Ipc.Router.create (); runner;
              closing = Atomic.make false; allowed_origins } in
    W.init w Bootstrap.js;
    W.bind w "__ocaml_ipc_call" (fun id req ->
        match envelope_of_req req with
        | Error m -> reply t id 1 (Ipc.reply_proto_err (-1) m)
        | Ok call ->
            let origin_ok = match t.allowed_origins, call.origin with
              | None, _ -> true
              | Some l, Some o -> List.mem o l
              | Some _, None -> false in
            if not origin_ok then
              reply t id 0 (Ipc.reply_proto_err call.id "origin not allowed")
            else
              runner.submit (fun () ->
                  let r = try Ipc.Router.dispatch t.router call
                    with ex -> Ipc.reply_proto_err call.id (Printexc.to_string ex) in
                  reply t id 0 r));
    t

  let handle t c f = Ipc.Router.handle t.router c f

  (** Push a typed event to the UI. Safe from any thread. *)
  let emit t ev v =
    match Ipc.encode_event ev v with
    | Error m -> invalid_arg ("Host.emit: " ^ m)
    | Ok j ->
        let name = json_string (Jsont.Json.string ev.Ipc.ev_name) in
        let payload = json_string j in
        let js = Printf.sprintf "window.__ocaml_ipc_recv_event(%s,%s)" name payload in
        post t (fun () -> W.eval t.w js)

  (** Call when the last window closes: stops dispatching, then the runner. *)
  let close t =
    if not (Atomic.exchange t.closing true) then t.runner.shutdown ()
end
