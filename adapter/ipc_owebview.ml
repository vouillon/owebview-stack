(** Binds [Ipc_host.Host.Make] to the real [owebview] ([Webview]) bindings. *)
module W = struct
  type t = Webview.t
  let init = Webview.init
  let bind = Webview.bind
  let return w id status result = Webview.return w id ~error:(status <> 0) ~result
  let eval = Webview.eval
  let dispatch w f = Webview.dispatch w (fun _ -> f ())
end
include Ipc_host.Host.Make (W)
