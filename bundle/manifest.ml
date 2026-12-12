open Sexplib.Sexp

type linux = {
  maintainer : string;
  depends : string list;
  copyright : string option;
  changelog : string option;
  manpage : string option;
  strip : bool;
}

type macos = {
  min_version : string;
  icon : string option;
  entitlements : string option;
}

type t = {
  name : string;
  bundle_id : string;
  version : string;
  executable : string;
  icon : string option;
  description : string;
  long_description : string option;
  categories : string list;
  linux : linux option;
  macos : macos option;
  windows : bool;
  windows_webview2_bootstrapper : string option;
}

let error fmt = Printf.ksprintf (fun s -> invalid_arg s) fmt

let fields context = function
  | List xs ->
      List.map
        (function
          | List (Atom ("linux" | "macos" | "windows" as key) :: values) -> (key, List values)
          | List [ Atom key; value ] -> (key, value)
          | _ -> error "%s: expected (field value)" context)
        xs
  | _ -> error "%s: expected fields" context

let check_fields context allowed xs =
  let seen = Hashtbl.create 16 in
  List.iter
    (fun (key, _) ->
      if not (List.mem key allowed) then error "%s: unsupported field %s" context key;
      if Hashtbl.mem seen key then error "%s: duplicate field %s" context key;
      Hashtbl.add seen key ())
    xs

let required xs key =
  match List.assoc_opt key xs with
  | Some (Atom s) -> s
  | Some _ -> error "%s: expected a string" key
  | None -> error "missing field %s" key

let optional xs key =
  match List.assoc_opt key xs with
  | None -> None
  | Some (Atom s) -> Some s
  | Some _ -> error "%s: expected a string" key

let boolean xs key =
  match List.assoc_opt key xs with
  | None | Some (Atom "false") -> false
  | Some (Atom "true") -> true
  | Some _ -> error "%s: expected true or false" key

let strings xs key =
  match List.assoc_opt key xs with
  | None -> []
  | Some (List values) ->
      List.map (function Atom s -> s | _ -> error "%s: expected strings" key) values
  | Some _ -> error "%s: expected a list" key

let is_lower c = c >= 'a' && c <= 'z'
let is_digit c = c >= '0' && c <= '9'
let is_upper c = c >= 'A' && c <= 'Z'

let text key s =
  if String.trim s = "" ||
     String.exists (fun c -> Char.code c < 32 || Char.code c = 127) s
  then error "%s must be nonempty and contain no control characters" key

let long_text key s =
  if String.trim s = "" ||
     String.exists (fun c -> (Char.code c < 32 && c <> '\n') || Char.code c = 127) s
  then error "%s must be nonempty and contain no control characters except newlines" key

let validate_id id =
  let components = String.split_on_char '.' id in
  let valid_component s =
    let n = String.length s in
    n > 0 && is_lower s.[0] &&
    (is_lower s.[n - 1] || is_digit s.[n - 1]) &&
    String.for_all (fun c -> is_lower c || is_digit c || c = '-') s
  in
  if String.length id > 200 || List.length components < 2 ||
     not (List.for_all valid_component components)
  then error "bundle_id must be a lowercase reverse-DNS identifier"

let validate_version v =
  if v = "" || not (is_digit v.[0]) ||
     not (String.for_all
       (fun c -> is_lower c || is_upper c || is_digit c ||
                 List.mem c [ '.'; '+'; '-'; '~'; ':' ]) v)
  then error "invalid version"

let validate_dependency s =
  let n = String.length s in
  if n < 2 || not (is_lower s.[0] || is_digit s.[0]) ||
     not (String.for_all
       (fun c -> is_lower c || is_digit c || List.mem c [ '+'; '-'; '.' ]) s)
  then error "invalid Debian dependency %S" s

let validate_category s =
  if s = "" || not (String.for_all
      (fun c -> is_lower c || is_upper c || is_digit c || c = '-') s)
  then error "invalid desktop category %S" s

let validate_maintainer s =
  text "maintainer" s;
  match String.index_opt s '<', String.index_opt s '>' with
  | Some l, Some r when l > 1 && r = String.length s - 1 && r > l + 3 ->
      let address = String.sub s (l + 1) (r - l - 1) in
      if String.contains address ' ' || not (String.contains address '@') ||
         String.contains address '<' || String.contains address '>'
      then error "maintainer must be in the form Name <email>"
  | _ -> error "maintainer must be in the form Name <email>"

let numeric_version key s =
  let parts = String.split_on_char '.' s in
  if List.length parts > 3 ||
     not (List.for_all (fun part -> part <> "" && String.for_all is_digit part) parts)
  then error "%s must contain one to three numeric components" key

let of_sexp = function
  | List (Atom "app" :: raw_fields) ->
      let xs = fields "app" (List raw_fields) in
      check_fields "app"
        [ "name"; "bundle_id"; "version"; "executable"; "icon";
          "description"; "long_description"; "categories"; "linux"; "macos"; "windows" ] xs;
      let linux =
        match List.assoc_opt "linux" xs with
        | None -> None
        | Some x ->
            let values = fields "linux" x in
            check_fields "linux"
              [ "maintainer"; "depends"; "copyright"; "changelog"; "manpage"; "strip" ] values;
            let linux = {
              maintainer = required values "maintainer"; depends = strings values "depends";
              copyright = optional values "copyright"; changelog = optional values "changelog";
              manpage = optional values "manpage"; strip = boolean values "strip";
            } in
            validate_maintainer linux.maintainer;
            List.iter validate_dependency linux.depends;
            Option.iter (text "copyright") linux.copyright;
            Option.iter (text "changelog") linux.changelog;
            Option.iter (text "manpage") linux.manpage;
            Some linux
      in
      let macos =
        match List.assoc_opt "macos" xs with
        | None -> None
        | Some x ->
            let values = fields "macos" x in
            check_fields "macos" [ "min_version"; "icon"; "entitlements" ] values;
            let macos = {
              min_version = required values "min_version";
              icon = optional values "icon";
              entitlements = optional values "entitlements";
            } in
            numeric_version "min_version" macos.min_version;
            Option.iter (text "entitlements") macos.entitlements;
            Option.iter (fun s ->
              text "macos icon" s;
              if not (Filename.check_suffix s ".icns") then error "macos icon must be an .icns file"
            ) macos.icon;
            Some macos
      in
      let windows, windows_webview2_bootstrapper =
        match List.assoc_opt "windows" xs with
        | None -> false, None
        | Some x ->
            let values = fields "windows" x in
            check_fields "windows" [ "webview2_bootstrapper" ] values;
            let bootstrapper = optional values "webview2_bootstrapper" in
            Option.iter (text "webview2_bootstrapper") bootstrapper;
            true, bootstrapper
      in
      let m = {
        name = required xs "name"; bundle_id = required xs "bundle_id";
        version = required xs "version"; executable = required xs "executable";
        icon = optional xs "icon"; description = required xs "description";
        long_description = optional xs "long_description";
        categories = strings xs "categories";
        linux; macos; windows; windows_webview2_bootstrapper;
      } in
      text "name" m.name;
      text "description" m.description;
      Option.iter (long_text "long_description") m.long_description;
      text "executable" m.executable;
      Option.iter (fun s ->
        text "icon" s;
        if not (Filename.check_suffix s ".svg") then error "icon must be an SVG file"
      ) m.icon;
      validate_id m.bundle_id;
      validate_version m.version;
      List.iter validate_category m.categories;
      m
  | _ -> error "manifest must have an (app ...) root"

let load path = of_sexp (Sexplib.Sexp.load_sexp ~strict:true path)
