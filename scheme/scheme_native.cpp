// OCaml <-> native glue shared by all backends. The per-OS code lives in
// backend_{linux,macos,windows}.inc and implements:
//   backend_prepare()                       before Webview.create (macOS only)
//   backend_register(view, scheme, ctx)     view = Browser_controller handle
//   backend_finish(id, status, ctype, hdrs, data, len)   GUI thread; copies data
//   backend_guard(view, scheme)
// Every backend calls deliver_request() on the GUI thread for each request.
#define CAML_NAME_SPACE
extern "C" {
#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/alloc.h>
#include <caml/callback.h>
#include <caml/fail.h>
#include <caml/bigarray.h>
#include <caml/threads.h>
}
#include <string.h>
#include <stdlib.h>
#include <string>

struct ctx_t { value cb; };
static ctx_t *g_ctx = nullptr;

static void deliver_request(ctx_t *c, long id, const char *m, const char *uri,
                            const char *hdrs) {
  // The GUI loop (Webview.run) runs with the OCaml runtime lock released.
  caml_acquire_runtime_system();
  {
    CAMLparam0();
    CAMLlocal3(vmeth, vuri, vhdrs);
    vmeth = caml_copy_string(m ? m : "GET");
    vuri = caml_copy_string(uri);
    vhdrs = caml_copy_string(hdrs ? hdrs : "");
    value a[4] = {Val_long(id), vmeth, vuri, vhdrs};
    caml_callbackN_exn(c->cb, 4, a);
    CAMLdrop;
  }
  caml_release_runtime_system();
}

#if defined(__APPLE__)
#include "backend_macos.inc"
#elif defined(_WIN32)
#include "backend_windows.inc"
#else
#include "backend_linux.inc"
#endif

extern "C" {

CAMLprim value owebview_scheme_prepare(value vscheme) {
  backend_prepare(String_val(vscheme));
  return Val_unit;
}

CAMLprim value owebview_scheme_register(value vview, value vscheme, value vcb) {
  CAMLparam3(vview, vscheme, vcb);
  void *view = (void *)Nativeint_val(vview);
  if (!view) caml_failwith("Scheme.register: no native browser handle");
  ctx_t *c = (ctx_t *)malloc(sizeof *c);
  c->cb = vcb;
  caml_register_generational_global_root(&c->cb);
  g_ctx = c;
  std::string err;
  if (!backend_register(view, String_val(vscheme), c, err)) caml_failwith(err.c_str());
  CAMLreturn(Val_unit);
}

CAMLprim value owebview_scheme_finish(value vid, value vstatus, value vctype,
                                      value vhdrs, value vbody) {
  CAMLparam5(vid, vstatus, vctype, vhdrs, vbody);
  backend_finish(Long_val(vid), Int_val(vstatus), String_val(vctype), String_val(vhdrs),
                 String_val(vbody), caml_string_length(vbody));
  CAMLreturn(Val_unit);
}

CAMLprim value owebview_scheme_finish_ba(value vid, value vstatus, value vctype,
                                         value vhdrs, value vba) {
  CAMLparam5(vid, vstatus, vctype, vhdrs, vba);
  backend_finish(Long_val(vid), Int_val(vstatus), String_val(vctype), String_val(vhdrs),
                 Caml_ba_data_val(vba), Caml_ba_array_val(vba)->dim[0]);
  CAMLreturn(Val_unit);
}

CAMLprim value owebview_scheme_guard(value vview, value vscheme) {
  CAMLparam2(vview, vscheme);
  void *view = (void *)Nativeint_val(vview);
  if (!view) caml_failwith("Scheme.guard_navigation: no native browser handle");
  backend_guard(view, String_val(vscheme));
  CAMLreturn(Val_unit);
}

}
