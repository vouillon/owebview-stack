(* Shared, pure contract: compiles natively, to js_of_ocaml and wasm_of_ocaml.
   Everything here works on [Jsont.json] values; string (de)serialisation is
   left to the host (jsont.bytesrw) and to the client (browser JSON). *)

type ('a, 'b, 'e) cmd = {
  name : string;
  arg : 'a Jsont.t;
  ok : 'b Jsont.t;
  err : 'e Jsont.t;
}

type 'a event = { ev_name : string; payload : 'a Jsont.t }

let cmd name ~arg ~ok ~err = { name; arg; ok; err }
let event ev_name ~payload = { ev_name; payload }

type failure = App of Jsont.json | Proto of string
(** A raw failure as it travels on the wire. *)

type 'e error = App_error of 'e | Proto_error of string

(* ---- wire helpers ------------------------------------------------------ *)

let obj l =
  Jsont.Json.object' (List.map (fun (k, v) -> Jsont.Json.mem (Jsont.Json.name k) v) l)

let jint i = Jsont.Json.int i
let jstr s = Jsont.Json.string s

type call = { id : int; cmd : string; arg : Jsont.json; origin : string option }

let call_jsont : call Jsont.t =
  Jsont.Object.map ~kind:"ipc call" (fun id cmd arg origin -> { id; cmd; arg; origin })
  |> Jsont.Object.mem "id" Jsont.int ~enc:(fun c -> c.id)
  |> Jsont.Object.mem "cmd" Jsont.string ~enc:(fun c -> c.cmd)
  |> Jsont.Object.mem "arg" Jsont.json ~dec_absent:(Jsont.Json.null ()) ~enc:(fun c -> c.arg)
  |> Jsont.Object.opt_mem "origin" Jsont.string ~enc:(fun c -> c.origin)
  |> Jsont.Object.finish

type reply = {
  rid : int;
  status : string;
  value : Jsont.json option;
  error : Jsont.json option;
  message : string option;
}

let reply_jsont : reply Jsont.t =
  Jsont.Object.map ~kind:"ipc reply" (fun rid status value error message ->
      { rid; status; value; error; message })
  |> Jsont.Object.mem "id" Jsont.int ~enc:(fun r -> r.rid)
  |> Jsont.Object.mem "status" Jsont.string ~enc:(fun r -> r.status)
  |> Jsont.Object.opt_mem "value" Jsont.json ~enc:(fun r -> r.value)
  |> Jsont.Object.opt_mem "error" Jsont.json ~enc:(fun r -> r.error)
  |> Jsont.Object.opt_mem "message" Jsont.string ~enc:(fun r -> r.message)
  |> Jsont.Object.finish

let ( let* ) = Result.bind

(* ---- UI -> host: calls ------------------------------------------------- *)

let encode_call ?origin ~id (c : (_, _, _) cmd) a : (Jsont.json, string) result =
  let* arg = Jsont.Json.encode c.arg a in
  Jsont.Json.encode call_jsont { id; cmd = c.name; arg; origin }

let decode_call j = Jsont.Json.decode call_jsont j

(* ---- host -> UI: replies ----------------------------------------------- *)

let reply_ok id v =
  obj [ ("id", jint id); ("status", jstr "ok"); ("value", v) ]
let reply_app_err id e =
  obj [ ("id", jint id); ("status", jstr "app_err"); ("error", e) ]
let reply_proto_err id msg =
  obj [ ("id", jint id); ("status", jstr "proto_err"); ("message", jstr msg) ]

let decode_reply (c : (_, _, _) cmd) j : (int * ('b, 'e error) result, string) result =
  let* r = Jsont.Json.decode reply_jsont j in
  let null = Jsont.Json.null () in
  match r.status with
  | "ok" ->
      let* v = Jsont.Json.decode c.ok (Option.value r.value ~default:null) in
      Ok (r.rid, Ok v)
  | "app_err" ->
      let* e = Jsont.Json.decode c.err (Option.value r.error ~default:null) in
      Ok (r.rid, Error (App_error e))
  | "proto_err" -> Ok (r.rid, Error (Proto_error (Option.value r.message ~default:"")))
  | s -> Error ("unknown reply status " ^ s)

(* ---- host -> UI: events ------------------------------------------------ *)

let encode_event ev v = Jsont.Json.encode ev.payload v
let decode_event ev j = Jsont.Json.decode ev.payload j

(* ---- host-side routing ------------------------------------------------- *)

module Router = struct
  type t = (string, int -> Jsont.json -> Jsont.json) Hashtbl.t

  let create () : t = Hashtbl.create 32

  let handle (t : t) (c : (_, _, _) cmd) (f : 'a -> ('b, 'e) result) =
    if Hashtbl.mem t c.name then invalid_arg ("Ipc.Router.handle: duplicate " ^ c.name);
    Hashtbl.replace t c.name (fun id arg_json ->
        match Jsont.Json.decode c.arg arg_json with
        | Error m -> reply_proto_err id ("bad argument: " ^ m)
        | Ok a -> (
            match f a with
            | Ok v -> (
                match Jsont.Json.encode c.ok v with
                | Ok j -> reply_ok id j
                | Error m -> reply_proto_err id ("cannot encode result: " ^ m))
            | Error e -> (
                match Jsont.Json.encode c.err e with
                | Ok j -> reply_app_err id j
                | Error m -> reply_proto_err id ("cannot encode error: " ^ m))
            | exception ex -> reply_proto_err id ("handler raised: " ^ Printexc.to_string ex)))

  (* [Ok] when the call was well formed; its id is then known. *)
  let dispatch (t : t) (c : call) =
    match Hashtbl.find_opt t c.cmd with
    | None -> reply_proto_err c.id ("unknown command " ^ c.cmd)
    | Some h -> h c.id c.arg
end
