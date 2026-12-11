(** Custom [app://] URI scheme: serve embedded assets and raw binary bodies to
    the WebView without a TCP port and without base64. *)

type request = {
  meth : string;
  path : string;  (** percent-decoded, query stripped *)
  query : (string * string) list;
  headers : (string * string) list;
  body : bytes;  (** request bodies are not supported yet: always empty *)
}

type body =
  | Bytes of bytes
  | Bigstring of (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t

type response = {
  status : int;
  content_type : string;
  headers : (string * string) list;
  body : body;
}

type handler = request -> (response -> unit) -> unit

let scheme = "app"

(** Origin the UI is served from. Frontend code should use relative URLs. *)
let origin = if Sys.win32 then "https://app.localhost" else "app://localhost"

let uri_origin uri =
  match String.index_opt uri ':' with
  | None -> None
  | Some i when i + 2 < String.length uri
                && String.sub uri (i + 1) 2 = "//" ->
      let scheme = String.sub uri 0 i |> String.lowercase_ascii in
      let authority_start = i + 3 in
      let rec authority_end j =
        if j = String.length uri || uri.[j] = '/' || uri.[j] = '?'
           || uri.[j] = '#' then j
        else authority_end (j + 1)
      in
      let j = authority_end authority_start in
      if j = authority_start then None
      else
        let authority =
          String.sub uri authority_start (j - authority_start)
          |> String.lowercase_ascii
        in
        let authority =
          let suffix = if scheme = "https" then ":443" else if scheme = "http" then ":80" else "" in
          let n = String.length authority and m = String.length suffix in
          if m > 0 && n >= m && String.sub authority (n - m) m = suffix
          then String.sub authority 0 (n - m) else authority
        in
        Some (scheme ^ "://" ^ authority)
  | Some _ -> None

let uri_matches_origin uri =
  match uri_origin uri with
  | Some request_origin -> request_origin = String.lowercase_ascii origin
  | None -> false

external c_prepare : string -> unit = "owebview_scheme_prepare"
external c_register : nativeint -> string -> (int -> string -> string -> string -> unit) -> unit
  = "owebview_scheme_register"
external c_finish : int -> int -> string -> string -> string -> unit = "owebview_scheme_finish"
external c_finish_ba :
  int -> int -> string -> string ->
  (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t -> unit
  = "owebview_scheme_finish_ba"
external c_guard : nativeint -> string -> unit = "owebview_scheme_guard"

let hex c = match c with
  | '0'..'9' -> Char.code c - 48 | 'a'..'f' -> Char.code c - 87
  | 'A'..'F' -> Char.code c - 55 | _ -> -1

let percent_decode s =
  let b = Buffer.create (String.length s) in
  let n = String.length s in
  let i = ref 0 in
  while !i < n do
    (if s.[!i] = '%' && !i + 2 < n + 0 && hex s.[!i + 1] >= 0 && hex s.[!i + 2] >= 0 then begin
       Buffer.add_char b (Char.chr ((hex s.[!i + 1] * 16) + hex s.[!i + 2]));
       i := !i + 2
     end else Buffer.add_char b s.[!i]);
    incr i
  done;
  Buffer.contents b

let parse_query q =
  if q = "" then [] else
  String.split_on_char '&' q |> List.filter_map (fun kv ->
      if kv = "" then None else
      match String.index_opt kv '=' with
      | Some i -> Some (percent_decode (String.sub kv 0 i),
                        percent_decode (String.sub kv (i + 1) (String.length kv - i - 1)))
      | None -> Some (percent_decode kv, ""))

(* "app://localhost/a/b?x=1#f" -> ("/a/b", "x=1") *)
let split_uri uri =
  let rest = match String.index_opt uri ':' with
    | Some i -> String.sub uri (i + 1) (String.length uri - i - 1) | None -> uri in
  let rest = if String.length rest >= 2 && String.sub rest 0 2 = "//" then
      let r = String.sub rest 2 (String.length rest - 2) in
      (match String.index_opt r '/' with Some i -> String.sub r i (String.length r - i) | None -> "/")
    else rest in
  let rest = match String.index_opt rest '#' with Some i -> String.sub rest 0 i | None -> rest in
  match String.index_opt rest '?' with
  | Some i -> (String.sub rest 0 i, String.sub rest (i + 1) (String.length rest - i - 1))
  | None -> (rest, "")

let parse_headers s =
  String.split_on_char '\n' s |> List.filter_map (fun l ->
      match Str_util.split_once l ": " with Some kv -> Some kv | None -> None)

let encode_headers h = String.concat "" (List.map (fun (k, v) -> k ^ ": " ^ v ^ "\n") h)

(** Must be called {b before} [Webview.create] (required on macOS, where the
    handler has to be attached to the WKWebViewConfiguration; no-op elsewhere). *)
let prepare () = c_prepare scheme

(** Register the handler on [w]. Call before navigating to {!origin}. The
    handler runs on the GUI thread; it may answer later from any thread. *)
let register (w : Webview.t) (h : handler) =
  let native = Webview.get_native_handle w Webview.Browser_controller in
  let respond id (r : response) =
    (* answers must happen on the GUI thread; dispatch is thread-safe *)
    Webview.dispatch w (fun _ ->
        let hdrs = encode_headers r.headers in
        match r.body with
        | Bytes b -> c_finish id r.status r.content_type hdrs (Bytes.unsafe_to_string b)
        | Bigstring ba -> c_finish_ba id r.status r.content_type hdrs ba)
  in
  c_register native scheme (fun id meth uri hdrs ->
      let path, q = split_uri uri in
      let req = { meth; path = percent_decode path; query = parse_query q;
                  headers = parse_headers hdrs; body = Bytes.empty } in
      let answered = Atomic.make false in
      let once r = if not (Atomic.exchange answered true) then respond id r in
      if not (uri_matches_origin uri) then
        once { status = 403; content_type = "text/plain; charset=utf-8";
               headers = []; body = Bytes (Bytes.of_string "origin not allowed") }
      else
        try h req once with ex ->
          once { status = 500; content_type = "text/plain; charset=utf-8";
                 headers = []; body = Bytes (Bytes.of_string (Printexc.to_string ex)) })

(** Keep the privileged view on {!origin}: external http(s)/mailto links open
    in the OS browser, other navigations are dropped. *)
let guard_navigation (w : Webview.t) =
  c_guard (Webview.get_native_handle w Webview.Browser_controller) origin
