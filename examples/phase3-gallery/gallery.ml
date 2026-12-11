open Owebview_scheme

type asset = {
  id : string;
  name : string;
  size : int64;
  content_type : string;
}

type catalog = {
  root : string;
  assets : asset list;
}

let asset_jsont : asset Jsont.t =
  Jsont.Object.map
    (fun id name size content_type -> { id; name; size; content_type })
  |> Jsont.Object.mem "id" Jsont.string ~enc:(fun a -> a.id)
  |> Jsont.Object.mem "name" Jsont.string ~enc:(fun a -> a.name)
  |> Jsont.Object.mem "size" Jsont.int64 ~enc:(fun a -> a.size)
  |> Jsont.Object.mem "content_type" Jsont.string ~enc:(fun a -> a.content_type)
  |> Jsont.Object.finish

let catalog_jsont : catalog Jsont.t =
  Jsont.Object.map (fun root assets -> { root; assets })
  |> Jsont.Object.mem "root" Jsont.string ~enc:(fun c -> c.root)
  |> Jsont.Object.mem "assets" (Jsont.list asset_jsont) ~enc:(fun c -> c.assets)
  |> Jsont.Object.finish

let list_assets : (unit, catalog, string) Ipc.cmd =
  Ipc.cmd "assets.list" ~arg:(Jsont.null ()) ~ok:catalog_jsont ~err:Jsont.string

let choose_directory : (unit, unit, string) Ipc.cmd =
  Ipc.cmd "assets.choose_directory" ~arg:(Jsont.null ()) ~ok:(Jsont.null ())
    ~err:Jsont.string

let changed : unit Ipc.event = Ipc.event "assets.changed" ~payload:(Jsont.null ())
let error : string Ipc.event = Ipc.event "assets.error" ~payload:Jsont.string

type state = {
  mutex : Mutex.t;
  mutable root : string;
  mutable generation : int;
  mutable indexed_assets : (string, string) Hashtbl.t;
}

let create root =
  { mutex = Mutex.create (); root; generation = 0;
    indexed_assets = Hashtbl.create 64 }

let with_lock t f =
  Mutex.lock t.mutex;
  Fun.protect ~finally:(fun () -> Mutex.unlock t.mutex) f

let is_image name =
  match String.lowercase_ascii (Filename.extension name) with
  | ".gif" | ".ico" | ".jpeg" | ".jpg" | ".png" | ".svg" | ".webp" -> true
  | _ -> false

let image_size_limit = 128 * 1024 * 1024

let text_response status message : Scheme.response =
  { status; content_type = "text/plain; charset=utf-8";
    headers = [ ("Cache-Control", "no-store") ];
    body = Scheme.Bytes (Bytes.of_string message) }

let bigstring_of_string s =
  let len = String.length s in
  let b = Bigarray.Array1.create Bigarray.char Bigarray.c_layout len in
  for i = 0 to len - 1 do
    Bigarray.Array1.unsafe_set b i s.[i]
  done;
  b

let resolve_root path =
  let root =
    try Unix.realpath path
    with Unix.Unix_error (err, op, _) ->
      failwith (Printf.sprintf "%s: %s" op (Unix.error_message err))
  in
  if not (Sys.is_directory root) then failwith (root ^ " is not a directory");
  root

let set_root t path =
  try
    let root = resolve_root path in
    with_lock t (fun () ->
        t.root <- root;
        t.generation <- t.generation + 1;
        Hashtbl.clear t.indexed_assets);
    Ok ()
  with Failure message | Sys_error message -> Error message

let rec catalog_for t () =
  let root, generation = with_lock t (fun () -> t.root, t.generation) in
  try
    let assets =
      Sys.readdir root
      |> Array.to_list
      |> List.filter_map (fun name ->
          let path = Filename.concat root name in
          try
            let stat = Unix.lstat path in
            if stat.Unix.st_kind = Unix.S_REG && is_image name then
              Some { id = name; name; size = Int64.of_int stat.Unix.st_size;
                     content_type = Router.mime_of name }
            else None
          with Unix.Unix_error _ -> None)
      |> List.sort (fun a b -> String.compare (String.lowercase_ascii a.name)
                                      (String.lowercase_ascii b.name))
    in
    let indexed_assets = Hashtbl.create (List.length assets) in
    List.iter
      (fun asset -> Hashtbl.replace indexed_assets asset.id
          (Filename.concat root asset.id))
      assets;
    let committed = with_lock t (fun () ->
        if t.generation <> generation then false
        else (t.indexed_assets <- indexed_assets; true)) in
    if committed then Ok { root; assets } else catalog_for t ()
  with Sys_error message -> Error message

let image_handler runner t : Scheme.handler =
  fun req respond ->
    if req.meth <> "GET" then respond (text_response 405 "method not allowed")
    else
      match List.assoc_opt "id" req.query with
      | None -> respond (text_response 400 "missing image id")
      | Some id ->
          runner.Ipc_host.Runner.submit (fun () ->
              match with_lock t (fun () -> Hashtbl.find_opt t.indexed_assets id) with
              | None -> respond (text_response 404 "image not found")
              | Some path ->
                  try
                    let stat = Unix.lstat path in
                    if stat.Unix.st_kind <> Unix.S_REG then
                      respond (text_response 404 "image not found")
                    else if stat.Unix.st_size > image_size_limit then
                      respond (text_response 413 "image exceeds the 128 MiB limit")
                    else
                      let data = In_channel.with_open_bin path In_channel.input_all in
                      respond {
                        status = 200;
                        content_type = Router.mime_of path;
                        headers =
                          [ ("Cache-Control", "no-store");
                            ("X-Content-Type-Options", "nosniff") ];
                        body = Scheme.Bigstring (bigstring_of_string data);
                      }
                  with
                  | Sys_error message -> respond (text_response 404 message)
                  | Unix.Unix_error (err, op, _) ->
                      respond (text_response 404
                          (Printf.sprintf "%s: %s" op (Unix.error_message err))))
