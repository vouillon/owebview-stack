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
let capability_jsont =
  Jsont.Object.map Fun.id
  |> Jsont.Object.opt_mem "capability" Jsont.string ~enc:Fun.id
  |> Jsont.Object.finish

let envelope_of_req req : (Ipc.call * string option, string) result =
  let ( let* ) = Result.bind in
  let decode j =
    let* call = Ipc.decode_call j in
    let* capability = Jsont.Json.decode capability_jsont j in
    Ok (call, capability)
  in
  let* j = parse_json req in
  match j with
  | Jsont.Array ([ Jsont.String (s, _) ], _) ->
      let* j = parse_json s in decode j
  | Jsont.Array ([ (Jsont.Object _ as o) ], _) -> decode o
  | _ -> Error "malformed request"

let fresh_capability () =
  let bytes = Mirage_crypto_rng_unix.getrandom 32 in
  let hex = "0123456789abcdef" in
  String.init 64 (fun i ->
      let byte = Char.code bytes.[i / 2] in
      hex.[if i mod 2 = 0 then byte lsr 4 else byte land 15])

let capability_matches expected actual =
  match actual with
  | None -> false
  | Some actual ->
      let n = String.length expected in
      if String.length actual <> n then false
      else
        let diff = ref 0 in
        for i = 0 to n - 1 do
          diff := !diff lor (Char.code expected.[i] lxor Char.code actual.[i])
        done;
        !diff = 0

module Make (W : WEBVIEW) = struct
  type t = {
    w : W.t;
    router : Ipc.Router.t;
    runner : Runner.t;
    closing : bool Atomic.t;
    allowed_origins : string list option;
    capability : string;
  }

  (** Run [f] on the GUI thread unless the window is closing. *)
  let post t f = if not (Atomic.get t.closing) then W.dispatch t.w (fun () ->
      if not (Atomic.get t.closing) then f ())

  let reply t id status j = post t (fun () -> W.return t.w id status (json_string j))

  let create ?allowed_origins ?(unsafe_allow_any_origin = false) ~runner w =
    (match allowed_origins, unsafe_allow_any_origin with
     | None, false ->
         invalid_arg "Host.create: specify allowed_origins or explicitly enable unsafe_allow_any_origin"
     | Some _, true ->
         invalid_arg "Host.create: allowed_origins and unsafe_allow_any_origin are mutually exclusive"
     | Some [], _ ->
         invalid_arg "Host.create: allowed_origins must not be empty"
     | Some origins, _ when List.mem "null" origins ->
         invalid_arg "Host.create: opaque origins cannot be authenticated"
     | _ -> ());
    let capability = fresh_capability () in
    let t = { w; router = Ipc.Router.create (); runner;
              closing = Atomic.make false; allowed_origins; capability } in
    let allowed_origins_json =
      match allowed_origins with
      | None -> "null"
      | Some origins -> json_string (Jsont.Json.list (List.map Jsont.Json.string origins))
    in
    W.init w (Bootstrap.js
        ~capability_json:(json_string (Jsont.Json.string capability)) ~allowed_origins_json);
    W.bind w "__ocaml_ipc_call" (fun id req ->
        match envelope_of_req req with
        | Error m -> reply t id 1 (Ipc.reply_proto_err (-1) m)
        | Ok (call, capability) ->
            let origin_ok = match t.allowed_origins, call.origin with
              | None, _ -> true
              | Some l, Some o -> List.mem o l
              | Some _, None -> false in
            if not (capability_matches t.capability capability) then
              reply t id 0 (Ipc.reply_proto_err call.id "unauthorized")
            else if not origin_ok then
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
