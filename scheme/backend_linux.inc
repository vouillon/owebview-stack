// Linux: WebKitGTK 4.1 (webkit_web_context_register_uri_scheme).
#include <webkit2/webkit2.h>

/* Pending requests, only touched from the GTK main thread. */
static GHashTable *pending = NULL;
static long next_id = 1;

static void collect_header(const char *k, const char *v, gpointer ud) {
  g_string_append_printf((GString *)ud, "%s: %s\n", k, v);
}

static void on_request(WebKitURISchemeRequest *req, gpointer ud) {
  if (!pending) pending = g_hash_table_new(g_direct_hash, g_direct_equal);
  long id = next_id++;
  g_hash_table_insert(pending, GINT_TO_POINTER(id), g_object_ref(req));
  GString *h = g_string_new("");
  SoupMessageHeaders *hd = webkit_uri_scheme_request_get_http_headers(req);
  if (hd) soup_message_headers_foreach(hd, collect_header, h);
  deliver_request((ctx_t *)ud, id, webkit_uri_scheme_request_get_http_method(req),
                  webkit_uri_scheme_request_get_uri(req), h->str);
  g_string_free(h, TRUE);
}

static void backend_prepare(const char *) {}

static bool backend_register(void *view_, const char *scheme, ctx_t *c, std::string &) {
  WebKitWebView *view = (WebKitWebView *)view_;
  WebKitWebContext *wc = webkit_web_view_get_context(view);
  webkit_web_context_register_uri_scheme(wc, scheme, on_request, c, NULL);
  WebKitSecurityManager *sm = webkit_web_context_get_security_manager(wc);
  webkit_security_manager_register_uri_scheme_as_secure(sm, scheme);
  webkit_security_manager_register_uri_scheme_as_cors_enabled(sm, scheme);
  return true;
}

static void backend_finish(long id, int status, const char *ctype, const char *hdrs,
                           const void *data, size_t len) {
  WebKitURISchemeRequest *req =
      pending ? (WebKitURISchemeRequest *)g_hash_table_lookup(pending, GINT_TO_POINTER(id)) : NULL;
  if (!req) return; /* unknown / already answered */
  g_hash_table_remove(pending, GINT_TO_POINTER(id));
  gpointer copy = g_malloc(len ? len : 1);
  memcpy(copy, data, len);
  GInputStream *s = g_memory_input_stream_new_from_data(copy, len, g_free);
  WebKitURISchemeResponse *r = webkit_uri_scheme_response_new(s, len);
  webkit_uri_scheme_response_set_status(r, status, NULL);
  webkit_uri_scheme_response_set_content_type(r, ctype);
  SoupMessageHeaders *mh = soup_message_headers_new(SOUP_MESSAGE_HEADERS_RESPONSE);
  soup_message_headers_replace(mh, "Content-Type", ctype);
  gchar **lines = g_strsplit(hdrs, "\n", -1);
  for (gchar **l = lines; *l; l++) {
    gchar *sep = strstr(*l, ": ");
    if (!sep) continue;
    *sep = 0;
    soup_message_headers_append(mh, *l, sep + 2);
  }
  g_strfreev(lines);
  webkit_uri_scheme_response_set_http_headers(r, mh); /* takes ownership */
  webkit_uri_scheme_request_finish_with_response(req, r);
  g_object_unref(r); g_object_unref(s); g_object_unref(req);
}

static int effective_port(GUri *uri) {
  int port = g_uri_get_port(uri);
  if (port >= 0) return port;
  const char *scheme = g_uri_get_scheme(uri);
  if (scheme && !g_ascii_strcasecmp(scheme, "https")) return 443;
  if (scheme && !g_ascii_strcasecmp(scheme, "http")) return 80;
  return -1;
}

static bool same_origin(const char *uri, const char *expected) {
  GError *error = NULL;
  GUri *actual = g_uri_parse(uri, G_URI_FLAGS_NONE, &error);
  if (error) g_clear_error(&error);
  if (!actual) return false;
  GUri *target = g_uri_parse(expected, G_URI_FLAGS_NONE, &error);
  if (error) g_clear_error(&error);
  if (!target) { g_uri_unref(actual); return false; }
  const char *actual_scheme = g_uri_get_scheme(actual);
  const char *target_scheme = g_uri_get_scheme(target);
  const char *actual_host = g_uri_get_host(actual);
  const char *target_host = g_uri_get_host(target);
  bool allowed = actual_scheme && target_scheme && actual_host && target_host
      && !g_uri_get_userinfo(actual) && !g_uri_get_userinfo(target)
      && !g_ascii_strcasecmp(actual_scheme, target_scheme)
      && !g_ascii_strcasecmp(actual_host, target_host)
      && effective_port(actual) == effective_port(target);
  g_uri_unref(actual);
  g_uri_unref(target);
  return allowed;
}

static gboolean on_policy(WebKitWebView *, WebKitPolicyDecision *d,
                          WebKitPolicyDecisionType t, gpointer ud) {
  if (t != WEBKIT_POLICY_DECISION_TYPE_NAVIGATION_ACTION &&
      t != WEBKIT_POLICY_DECISION_TYPE_NEW_WINDOW_ACTION) return FALSE;
  WebKitNavigationAction *na =
      webkit_navigation_policy_decision_get_navigation_action(WEBKIT_NAVIGATION_POLICY_DECISION(d));
  const char *uri = webkit_uri_request_get_uri(webkit_navigation_action_get_request(na));
  gchar *sch = g_uri_parse_scheme(uri);
  gboolean allowed = same_origin(uri, (const char *)ud);
  if (!allowed) {
    if (sch && (!strcmp(sch, "http") || !strcmp(sch, "https") || !strcmp(sch, "mailto")))
      g_app_info_launch_default_for_uri(uri, NULL, NULL);
    webkit_policy_decision_ignore(d);
  } else if (t == WEBKIT_POLICY_DECISION_TYPE_NEW_WINDOW_ACTION) {
    webkit_policy_decision_ignore(d);
  }
  g_free(sch);
  return TRUE;
}

static void backend_guard(void *view, const char *origin) {
  g_signal_connect(view, "decide-policy", G_CALLBACK(on_policy), g_strdup(origin));
}
