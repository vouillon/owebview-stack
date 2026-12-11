// Windows: WebView2. The environment (and thus custom scheme registration) is
// created inside webview.h, so we use the virtual origin https://app.localhost
// instead: a WebResourceRequested filter answers it from memory, no network.
#include <windows.h>
#include <shellapi.h>
#include <shlwapi.h>
#include <objbase.h>
#include <WebView2.h>
#include <map>
#include <string>
#include <utility>

static const wchar_t *kFilter = L"https://app.localhost/*";

static std::string to_utf8(const wchar_t *w) {
  int n = WideCharToMultiByte(CP_UTF8, 0, w, -1, nullptr, 0, nullptr, nullptr);
  std::string s(n > 0 ? n - 1 : 0, '\0');
  if (n > 1) WideCharToMultiByte(CP_UTF8, 0, w, -1, &s[0], n, nullptr, nullptr);
  return s;
}
static std::wstring to_wide(const char *s) {
  int n = MultiByteToWideChar(CP_UTF8, 0, s, -1, nullptr, 0);
  std::wstring w(n > 0 ? n - 1 : 0, L'\0');
  if (n > 1) MultiByteToWideChar(CP_UTF8, 0, s, -1, &w[0], n);
  return w;
}

static bool same_origin(const std::wstring &uri, const std::wstring &origin) {
  if (uri.size() < origin.size() ||
      CompareStringOrdinal(uri.data(), (int)origin.size(), origin.data(),
                           (int)origin.size(), TRUE) != CSTR_EQUAL)
    return false;
  size_t end = origin.size();
  if (uri.size() > end && uri[end] == L':' &&
      ((origin.rfind(L"https://", 0) == 0 && uri.compare(end, 4, L":443") == 0) ||
       (origin.rfind(L"http://", 0) == 0 && uri.compare(end, 3, L":80") == 0)))
    end += origin.rfind(L"https://", 0) == 0 ? 4 : 3;
  return uri.size() == end || uri[end] == L'/' || uri[end] == L'?' || uri[end] == L'#';
}

// Minimal COM boilerplate for event handlers.
template <class I, const IID &IID_I>
struct Handler : I {
  ULONG refs = 1;
  HRESULT STDMETHODCALLTYPE QueryInterface(REFIID r, void **o) override {
    if (r == IID_IUnknown || r == IID_I) { *o = static_cast<I *>(this); AddRef(); return S_OK; }
    *o = nullptr; return E_NOINTERFACE;
  }
  ULONG STDMETHODCALLTYPE AddRef() override { return ++refs; }
  ULONG STDMETHODCALLTYPE Release() override { ULONG r = --refs; if (!r) delete this; return r; }
  virtual ~Handler() {}
};

struct Pending {
  ICoreWebView2WebResourceRequestedEventArgs *args;
  ICoreWebView2Deferral *deferral;
  ICoreWebView2Environment *env;
};
static std::map<long, Pending> g_pending;
static long g_next_id = 1;

struct ReqHandler : Handler<ICoreWebView2WebResourceRequestedEventHandler,
                            IID_ICoreWebView2WebResourceRequestedEventHandler> {
  ctx_t *ctx;
  ICoreWebView2Environment *env;
  HRESULT STDMETHODCALLTYPE Invoke(ICoreWebView2 *, ICoreWebView2WebResourceRequestedEventArgs *args) override {
    ICoreWebView2WebResourceRequest *req = nullptr;
    if (FAILED(args->get_Request(&req)) || !req) return S_OK;
    LPWSTR uri = nullptr, meth = nullptr;
    req->get_Uri(&uri); req->get_Method(&meth);
    std::string u = uri ? to_utf8(uri) : "", m = meth ? to_utf8(meth) : "GET";
    if (uri) CoTaskMemFree(uri);
    if (meth) CoTaskMemFree(meth);
    std::string hdrs;
    ICoreWebView2HttpRequestHeaders *rh = nullptr;
    if (SUCCEEDED(req->get_Headers(&rh)) && rh) {
      ICoreWebView2HttpHeadersCollectionIterator *it = nullptr;
      if (SUCCEEDED(rh->GetIterator(&it)) && it) {
        BOOL has = FALSE;
        it->get_HasCurrentHeader(&has);
        while (has) {
          LPWSTR k = nullptr, v = nullptr;
          it->GetCurrentHeader(&k, &v);
          if (k && v) hdrs += to_utf8(k) + ": " + to_utf8(v) + "\n";
          if (k) CoTaskMemFree(k);
          if (v) CoTaskMemFree(v);
          BOOL next = FALSE;
          it->MoveNext(&next);
          has = next;
        }
        it->Release();
      }
      rh->Release();
    }
    req->Release();
    ICoreWebView2Deferral *d = nullptr;
    args->GetDeferral(&d);
    args->AddRef();
    env->AddRef();
    long id = g_next_id++;
    g_pending[id] = Pending{args, d, env};
    deliver_request(ctx, id, m.c_str(), u.c_str(), hdrs.c_str());
    return S_OK;
  }
};

static bool backend_register(void *controller_, const char *, ctx_t *c, std::string &err) {
  auto *controller = (ICoreWebView2Controller *)controller_;
  ICoreWebView2 *wv = nullptr;
  if (FAILED(controller->get_CoreWebView2(&wv)) || !wv) { err = "no ICoreWebView2"; return false; }
  ICoreWebView2_2 *wv2 = nullptr;
  ICoreWebView2Environment *env = nullptr;
  if (FAILED(wv->QueryInterface(IID_ICoreWebView2_2, (void **)&wv2)) || !wv2 ||
      FAILED(wv2->get_Environment(&env)) || !env) {
    err = "WebView2 runtime too old (ICoreWebView2_2 required)";
    return false;
  }
  wv2->Release();
  auto *h = new ReqHandler();
  h->ctx = c;
  h->env = env;
  EventRegistrationToken tok;
  HRESULT filter_result;
#if defined(__ICoreWebView2_22_INTERFACE_DEFINED__)
  ICoreWebView2_22 *wv22 = nullptr;
  if (SUCCEEDED(wv->QueryInterface(IID_ICoreWebView2_22, (void **)&wv22)) && wv22) {
    filter_result = wv22->AddWebResourceRequestedFilterWithRequestSourceKinds(
        kFilter, COREWEBVIEW2_WEB_RESOURCE_CONTEXT_ALL,
        COREWEBVIEW2_WEB_RESOURCE_REQUEST_SOURCE_KINDS_DOCUMENT);
    wv22->Release();
  } else
#endif
  {
    filter_result = wv->AddWebResourceRequestedFilter(kFilter, COREWEBVIEW2_WEB_RESOURCE_CONTEXT_ALL);
  }
  if (FAILED(filter_result) ||
      FAILED(wv->add_WebResourceRequested(h, &tok))) {
    err = "cannot install WebResourceRequested handler";
    return false;
  }
  return true;
}

static void backend_prepare(const char *) {}

static void backend_finish(long id, int status, const char *ctype, const char *hdrs,
                           const void *data, size_t len) {
  auto it = g_pending.find(id);
  if (it == g_pending.end()) return;
  Pending p = it->second;
  g_pending.erase(it);
  IStream *stream = SHCreateMemStream((const BYTE *)data, (UINT)len);  // copies
  std::string h = std::string("Content-Type: ") + ctype + "\r\n";
  std::string rest(hdrs);
  size_t pos = 0;
  while (pos < rest.size()) {
    size_t nl = rest.find('\n', pos);
    if (nl == std::string::npos) nl = rest.size();
    if (nl > pos) h += rest.substr(pos, nl - pos) + "\r\n";
    pos = nl + 1;
  }
  ICoreWebView2WebResourceResponse *resp = nullptr;
  std::wstring wh = to_wide(h.c_str());
  p.env->CreateWebResourceResponse(stream, status, L"OK", wh.c_str(), &resp);
  if (resp) { p.args->put_Response(resp); resp->Release(); }
  if (p.deferral) { p.deferral->Complete(); p.deferral->Release(); }
  if (stream) stream->Release();
  p.args->Release();
  p.env->Release();
}

struct NavHandler : Handler<ICoreWebView2NavigationStartingEventHandler,
                            IID_ICoreWebView2NavigationStartingEventHandler> {
  explicit NavHandler(std::wstring origin) : origin(std::move(origin)) {}
  std::wstring origin;
  HRESULT STDMETHODCALLTYPE Invoke(ICoreWebView2 *, ICoreWebView2NavigationStartingEventArgs *a) override {
    LPWSTR uri = nullptr;
    a->get_Uri(&uri);
    std::wstring u = uri ? uri : L"";
    if (uri) CoTaskMemFree(uri);
    if (same_origin(u, origin)) return S_OK;
    if (u.rfind(L"http://", 0) == 0 || u.rfind(L"https://", 0) == 0 || u.rfind(L"mailto:", 0) == 0)
      ShellExecuteW(nullptr, L"open", u.c_str(), nullptr, nullptr, SW_SHOWNORMAL);
    a->put_Cancel(TRUE);
    return S_OK;
  }
};
struct NewWinHandler : Handler<ICoreWebView2NewWindowRequestedEventHandler,
                               IID_ICoreWebView2NewWindowRequestedEventHandler> {
  HRESULT STDMETHODCALLTYPE Invoke(ICoreWebView2 *, ICoreWebView2NewWindowRequestedEventArgs *a) override {
    LPWSTR uri = nullptr;
    a->get_Uri(&uri);
    std::wstring u = uri ? uri : L"";
    if (uri) CoTaskMemFree(uri);
    if (u.rfind(L"http://", 0) == 0 || u.rfind(L"https://", 0) == 0 || u.rfind(L"mailto:", 0) == 0)
      ShellExecuteW(nullptr, L"open", u.c_str(), nullptr, nullptr, SW_SHOWNORMAL);
    a->put_Handled(TRUE);
    return S_OK;
  }
};

static void backend_guard(void *controller_, const char *origin) {
  auto *controller = (ICoreWebView2Controller *)controller_;
  ICoreWebView2 *wv = nullptr;
  if (FAILED(controller->get_CoreWebView2(&wv)) || !wv) return;
  EventRegistrationToken t1, t2;
  wv->add_NavigationStarting(new NavHandler(to_wide(origin)), &t1);
  wv->add_NewWindowRequested(new NewWinHandler(), &t2);
}
