(** Pure asset router: embedded assets, optional on-disk dev override,
    dynamic binary endpoints, path-traversal protection, CSP. *)

type req = Scheme.request
type resp = Scheme.response

let default_csp =
  "default-src 'self'; script-src 'self' 'wasm-unsafe-eval'; object-src 'none'; base-uri 'none'; frame-src 'none'"

let mime_of path =
  match String.lowercase_ascii (Filename.extension path) with
  | ".html" | ".htm" -> "text/html; charset=utf-8"
  | ".js" | ".mjs" -> "text/javascript; charset=utf-8"
  | ".css" -> "text/css; charset=utf-8"
  | ".json" | ".map" -> "application/json"
  | ".wasm" -> "application/wasm"
  | ".svg" -> "image/svg+xml"
  | ".png" -> "image/png" | ".jpg" | ".jpeg" -> "image/jpeg"
  | ".gif" -> "image/gif" | ".webp" -> "image/webp" | ".ico" -> "image/x-icon"
  | ".txt" -> "text/plain; charset=utf-8"
  | ".woff2" -> "font/woff2" | ".woff" -> "font/woff" | ".ttf" -> "font/ttf"
  | ".mp3" -> "audio/mpeg" | ".mp4" -> "video/mp4"
  | _ -> "application/octet-stream"

(** [Some segments] for a safe absolute path; [None] on traversal / NUL /
    backslash tricks. *)
let safe_segments path =
  if String.contains path '\000' || String.contains path '\\' then None
  else
    let segs = String.split_on_char '/' path |> List.filter (fun s -> s <> "" && s <> ".") in
    if List.mem ".." segs then None else Some segs

type t = {
  assets : (string, string) Hashtbl.t;  (* "/index.html" -> contents *)
  dev_dir : string option;
  csp : string;
  mutable dynamic : (string * Scheme.handler) list;  (* prefix, handler *)
}

let env_dev_dir () =
  match Sys.getenv_opt "TAURI_LITE_DEV_DIR" with Some "" | None -> None | d -> d

let create ?dev_dir ?(csp = default_csp) assets =
  let dev_dir = match dev_dir with Some _ -> dev_dir | None -> env_dev_dir () in
  let tbl = Hashtbl.create 64 in
  List.iter (fun (p, c) -> Hashtbl.replace tbl p c) assets;
  { assets = tbl; dev_dir; csp; dynamic = [] }

(** Route [prefix ^ "/..."] to a dynamic handler (e.g. ["/api/blob"]). *)
let add_dynamic t prefix h = t.dynamic <- (prefix, h) :: t.dynamic

let read_file p =
  try Some (In_channel.with_open_bin p In_channel.input_all) with Sys_error _ -> None

let text status msg : resp =
  { status; content_type = "text/plain; charset=utf-8"; headers = [];
    body = Scheme.Bytes (Bytes.of_string msg) }

let static_headers t =
  let cc = if t.dev_dir <> None then "no-store" else "public, max-age=3600" in
  [ ("Content-Security-Policy", t.csp); ("Cache-Control", cc);
    ("X-Content-Type-Options", "nosniff");
    ("Access-Control-Allow-Origin", Scheme.origin) ]

let has_prefix ~prefix s =
  let n = String.length prefix in
  String.length s >= n && String.sub s 0 n = prefix
  && (String.length s = n || s.[n] = '/')

let lookup t segs =
  let key = "/" ^ String.concat "/" segs in
  let key = if segs = [] then "/index.html" else key in
  match t.dev_dir with
  | Some d -> (match read_file (Filename.concat d (String.sub key 1 (String.length key - 1))) with
      | Some c -> Some (key, c) | None -> None)
  | None -> Option.map (fun c -> (key, c)) (Hashtbl.find_opt t.assets key)

let handler t : Scheme.handler = fun req respond ->
  match safe_segments req.path with
  | None -> respond (text 400 "bad path")
  | Some segs -> (
      let norm = "/" ^ String.concat "/" segs in
      match List.find_opt (fun (p, _) -> has_prefix ~prefix:p norm) t.dynamic with
      | Some (_, h) -> h req respond
      | None ->
          if req.meth <> "GET" && req.meth <> "HEAD" then respond (text 405 "method not allowed")
          else
            match lookup t segs with
            | Some (key, c) ->
                respond { status = 200; content_type = mime_of key;
                          headers = static_headers t;
                          body = Scheme.Bytes
                              (Bytes.of_string (if req.meth = "HEAD" then "" else c)) }
            | None -> respond (text 404 "not found"))
