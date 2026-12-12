external set_native : string -> string -> bytes -> unit = "os_secrets_set"
external get_native : string -> string -> bytes option = "os_secrets_get"
external delete_native : string -> string -> unit = "os_secrets_delete"

let identifier name s =
  if String.length s = 0 || String.length s > 512 then
    invalid_arg ("os-secrets: invalid " ^ name);
  let hex = "0123456789abcdef" in
  String.init (2 * String.length s) (fun i ->
    let b = Char.code s.[i / 2] in
    hex.[if i mod 2 = 0 then b lsr 4 else b land 15])

let identifiers service account =
  identifier "service" service, identifier "account" account

let set ~service ~account secret =
  let service, account = identifiers service account in
  if Bytes.length secret > 2560 then invalid_arg "os-secrets: secret too long";
  set_native service account secret

let get ~service ~account =
  let service, account = identifiers service account in
  get_native service account

let delete ~service ~account =
  let service, account = identifiers service account in
  delete_native service account
