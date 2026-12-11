// macOS: WKURLSchemeHandler. The handler must be attached to the
// WKWebViewConfiguration *before* the WKWebView exists, but webview.h builds
// both internally; backend_prepare() therefore swizzles
// -[WKWebView initWithFrame:configuration:] to add our handler to every
// configuration. Call Scheme.prepare () before Webview.create ().
#import <Cocoa/Cocoa.h>
#import <WebKit/WebKit.h>
#import <objc/runtime.h>

static NSMutableDictionary *g_pending = nil;
static long g_next_id = 1;
static id g_handler = nil;
static id g_guard = nil;
static NSString *g_scheme = nil;
static NSString *g_origin = nil;
static ctx_t *g_handler_ctx = nullptr;

@interface OWSchemeHandler : NSObject <WKURLSchemeHandler>
@end
@implementation OWSchemeHandler
- (void)webView:(WKWebView *)webView startURLSchemeTask:(id<WKURLSchemeTask>)task {
  if (!g_handler_ctx) {
    [task didFailWithError:[NSError errorWithDomain:NSURLErrorDomain code:NSURLErrorCannotConnectToHost userInfo:nil]];
    return;
  }
  long id = g_next_id++;
  g_pending[@(id)] = task;  // retained by the dictionary
  NSURLRequest *r = task.request;
  NSMutableString *h = [NSMutableString string];
  NSDictionary *fields0 = r.allHTTPHeaderFields;
  for (NSString *k in fields0) [h appendFormat:@"%@: %@\n", k, fields0[k]];
  deliver_request(g_handler_ctx, id, r.HTTPMethod.UTF8String ?: "GET",
                  r.URL.absoluteString.UTF8String, h.UTF8String);
}
- (void)webView:(WKWebView *)webView stopURLSchemeTask:(id<WKURLSchemeTask>)task {
  // Cancelled by WebKit: forget it so a late finish becomes a no-op.
  for (NSNumber *k in [g_pending allKeysForObject:task]) [g_pending removeObjectForKey:k];
}
@end

static IMP g_orig_init = NULL;
static id swizzled_init(id self, SEL _cmd, CGRect frame, WKWebViewConfiguration *cfg) {
  if (g_handler && ![cfg urlSchemeHandlerForURLScheme:g_scheme])
    [cfg setURLSchemeHandler:g_handler forURLScheme:g_scheme];
  return ((id (*)(id, SEL, CGRect, id))g_orig_init)(self, _cmd, frame, cfg);
}

static void backend_prepare(const char *scheme) {
  if (g_handler) return;
  g_pending = [NSMutableDictionary new];
  g_scheme = [[NSString stringWithUTF8String:scheme] retain];
  g_handler = [OWSchemeHandler new];
  Method m = class_getInstanceMethod([WKWebView class], @selector(initWithFrame:configuration:));
  g_orig_init = method_setImplementation(m, (IMP)swizzled_init);
}

static bool backend_register(void *view, const char *, ctx_t *c, std::string &err) {
  if (!g_handler) {
    err = "Scheme.prepare () must be called before Webview.create () on macOS";
    return false;
  }
  g_handler_ctx = c;
  return true;
}

static void backend_finish(long request_id, int status, const char *ctype, const char *hdrs,
                           const void *data, size_t len) {
  NSNumber *key = @(request_id);
  id<WKURLSchemeTask> task = g_pending[key];
  if (!task) return;
  [[task retain] autorelease];
  [g_pending removeObjectForKey:key];
  NSMutableDictionary *fields = [NSMutableDictionary dictionary];
  fields[@"Content-Type"] = [NSString stringWithUTF8String:ctype];
  fields[@"Content-Length"] = [NSString stringWithFormat:@"%zu", len];
  for (NSString *line in [[NSString stringWithUTF8String:hdrs] componentsSeparatedByString:@"\n"]) {
    NSRange r = [line rangeOfString:@": "];
    if (r.location == NSNotFound) continue;
    fields[[line substringToIndex:r.location]] = [line substringFromIndex:r.location + 2];
  }
  NSHTTPURLResponse *resp = [[[NSHTTPURLResponse alloc] initWithURL:task.request.URL
                                                         statusCode:status
                                                        HTTPVersion:@"HTTP/1.1"
                                                       headerFields:fields] autorelease];
  @try {
    [task didReceiveResponse:resp];
    [task didReceiveData:[NSData dataWithBytes:data length:len]];
    [task didFinish];
  } @catch (NSException *e) {
    // task was stopped concurrently; nothing to do
  }
}

static NSInteger effective_port(NSURLComponents *components) {
  if (components.port) return components.port.integerValue;
  if ([components.scheme.lowercaseString isEqualToString:@"https"]) return 443;
  if ([components.scheme.lowercaseString isEqualToString:@"http"]) return 80;
  return -1;
}

static bool same_origin(NSString *uri, NSString *origin) {
  NSURLComponents *actual = [NSURLComponents componentsWithString:uri];
  NSURLComponents *expected = [NSURLComponents componentsWithString:origin];
  return actual && expected && !actual.user && !actual.password
      && !expected.user && !expected.password
      && [actual.scheme.lowercaseString isEqualToString:expected.scheme.lowercaseString]
      && [actual.host.lowercaseString isEqualToString:expected.host.lowercaseString]
      && effective_port(actual) == effective_port(expected);
}

@interface OWGuard : NSObject <WKNavigationDelegate>
@end
@implementation OWGuard
- (void)webView:(WKWebView *)wv decidePolicyForNavigationAction:(WKNavigationAction *)a
    decisionHandler:(void (^)(WKNavigationActionPolicy))done {
  NSString *s = a.request.URL.scheme.lowercaseString;
  if (same_origin(a.request.URL.absoluteString, g_origin)) {
    done(WKNavigationActionPolicyAllow);
    return;
  }
  if ([s isEqualToString:@"http"] || [s isEqualToString:@"https"] || [s isEqualToString:@"mailto"])
    [[NSWorkspace sharedWorkspace] openURL:a.request.URL];
  done(WKNavigationActionPolicyCancel);
}
@end

static void backend_guard(void *view, const char *origin) {
  [g_origin release];
  g_origin = [[NSString stringWithUTF8String:origin] retain];
  g_guard = [OWGuard new];
  ((WKWebView *)view).navigationDelegate = g_guard;
}
