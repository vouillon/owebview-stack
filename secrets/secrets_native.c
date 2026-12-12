#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/threads.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static void store_error(long code)
{
  char message[96];
  snprintf(message, sizeof(message), "os-secrets: credential store error (%ld)", code);
  caml_failwith(message);
}

#if defined(__APPLE__)

#include <CoreFoundation/CoreFoundation.h>
#include <Security/Security.h>

static CFMutableDictionaryRef query(value service, value account)
{
  CFMutableDictionaryRef q = CFDictionaryCreateMutable(NULL, 0,
      &kCFTypeDictionaryKeyCallBacks, &kCFTypeDictionaryValueCallBacks);
  if (!q) caml_raise_out_of_memory();
  CFStringRef s = CFStringCreateWithFormat(NULL, NULL, CFSTR("org.ocaml.os-secrets.%s"),
                                          String_val(service));
  CFStringRef a = CFStringCreateWithCString(NULL, String_val(account), kCFStringEncodingASCII);
  if (!s || !a) {
    if (s) CFRelease(s);
    if (a) CFRelease(a);
    CFRelease(q);
    caml_raise_out_of_memory();
  }
  CFDictionarySetValue(q, kSecClass, kSecClassGenericPassword);
  CFDictionarySetValue(q, kSecAttrService, s);
  CFDictionarySetValue(q, kSecAttrAccount, a);
  CFRelease(s);
  CFRelease(a);
  return q;
}

CAMLprim value os_secrets_set(value service, value account, value secret)
{
  CAMLparam3(service, account, secret);
  CFMutableDictionaryRef q = query(service, account);
  CFDataRef data = CFDataCreate(NULL, (const UInt8 *)Bytes_val(secret),
                                (CFIndex)caml_string_length(secret));
  if (!data) { CFRelease(q); caml_raise_out_of_memory(); }
  CFMutableDictionaryRef changes = CFDictionaryCreateMutable(NULL, 0,
      &kCFTypeDictionaryKeyCallBacks, &kCFTypeDictionaryValueCallBacks);
  if (!changes) { CFRelease(data); CFRelease(q); caml_raise_out_of_memory(); }
  CFDictionarySetValue(changes, kSecValueData, data);
  caml_enter_blocking_section();
  OSStatus status = SecItemUpdate(q, changes);
  if (status == errSecItemNotFound) {
    CFDictionarySetValue(q, kSecValueData, data);
    status = SecItemAdd(q, NULL);
    if (status == errSecDuplicateItem) {
      CFDictionaryRemoveValue(q, kSecValueData);
      status = SecItemUpdate(q, changes);
    }
  }
  caml_leave_blocking_section();
  CFRelease(changes);
  CFRelease(data);
  CFRelease(q);
  if (status != errSecSuccess) store_error(status);
  CAMLreturn(Val_unit);
}

CAMLprim value os_secrets_get(value service, value account)
{
  CAMLparam2(service, account);
  CAMLlocal2(data_value, result);
  CFMutableDictionaryRef q = query(service, account);
  CFDictionarySetValue(q, kSecReturnData, kCFBooleanTrue);
  CFDictionarySetValue(q, kSecMatchLimit, kSecMatchLimitOne);
  CFTypeRef found = NULL;
  caml_enter_blocking_section();
  OSStatus status = SecItemCopyMatching(q, &found);
  caml_leave_blocking_section();
  CFRelease(q);
  if (status == errSecItemNotFound) CAMLreturn(Val_none);
  if (status != errSecSuccess) store_error(status);
  if (!found || CFGetTypeID(found) != CFDataGetTypeID()) {
    if (found) CFRelease(found);
    caml_failwith("os-secrets: unexpected keychain response");
  }
  CFDataRef data = (CFDataRef)found;
  data_value = caml_alloc_initialized_string((mlsize_t)CFDataGetLength(data),
                                             (const char *)CFDataGetBytePtr(data));
  CFRelease(found);
  result = caml_alloc_small(1, 0);
  Field(result, 0) = data_value;
  CAMLreturn(result);
}

CAMLprim value os_secrets_delete(value service, value account)
{
  CAMLparam2(service, account);
  CFMutableDictionaryRef q = query(service, account);
  caml_enter_blocking_section();
  OSStatus status = SecItemDelete(q);
  caml_leave_blocking_section();
  CFRelease(q);
  if (status != errSecSuccess && status != errSecItemNotFound) store_error(status);
  CAMLreturn(Val_unit);
}

#elif defined(_WIN32)

#include <windows.h>
#include <wincred.h>

static wchar_t *target_name(value service, value account)
{
  const char *prefix = "org.ocaml.os-secrets:";
  size_t p = strlen(prefix), s = caml_string_length(service), a = caml_string_length(account);
  wchar_t *target = malloc((p + s + 1 + a + 1) * sizeof(*target));
  if (!target) caml_raise_out_of_memory();
  size_t i;
  for (i = 0; i < p; i++) target[i] = (unsigned char)prefix[i];
  for (i = 0; i < s; i++) target[p + i] = (unsigned char)String_val(service)[i];
  target[p + s] = L':';
  for (i = 0; i < a; i++) target[p + s + 1 + i] = (unsigned char)String_val(account)[i];
  target[p + s + 1 + a] = 0;
  return target;
}

CAMLprim value os_secrets_set(value service, value account, value secret)
{
  CAMLparam3(service, account, secret);
  wchar_t *target = target_name(service, account);
  size_t len = caml_string_length(secret);
  unsigned char *copy = malloc(len ? len : 1);
  if (!copy) { free(target); caml_raise_out_of_memory(); }
  memcpy(copy, Bytes_val(secret), len);
  CREDENTIALW cred = {0};
  cred.Type = CRED_TYPE_GENERIC;
  cred.TargetName = target;
  cred.CredentialBlobSize = (DWORD)len;
  cred.CredentialBlob = copy;
  cred.Persist = CRED_PERSIST_LOCAL_MACHINE;
  caml_enter_blocking_section();
  BOOL ok = CredWriteW(&cred, 0);
  DWORD error = ok ? 0 : GetLastError();
  caml_leave_blocking_section();
  SecureZeroMemory(copy, len);
  free(copy);
  free(target);
  if (!ok) store_error(error);
  CAMLreturn(Val_unit);
}

CAMLprim value os_secrets_get(value service, value account)
{
  CAMLparam2(service, account);
  CAMLlocal2(data, result);
  wchar_t *target = target_name(service, account);
  PCREDENTIALW cred = NULL;
  caml_enter_blocking_section();
  BOOL ok = CredReadW(target, CRED_TYPE_GENERIC, 0, &cred);
  DWORD error = ok ? 0 : GetLastError();
  caml_leave_blocking_section();
  free(target);
  if (!ok && error == ERROR_NOT_FOUND) CAMLreturn(Val_none);
  if (!ok) store_error(error);
  data = caml_alloc_initialized_string(cred->CredentialBlobSize, (char *)cred->CredentialBlob);
  CredFree(cred);
  result = caml_alloc_small(1, 0);
  Field(result, 0) = data;
  CAMLreturn(result);
}

CAMLprim value os_secrets_delete(value service, value account)
{
  CAMLparam2(service, account);
  wchar_t *target = target_name(service, account);
  caml_enter_blocking_section();
  BOOL ok = CredDeleteW(target, CRED_TYPE_GENERIC, 0);
  DWORD error = ok ? 0 : GetLastError();
  caml_leave_blocking_section();
  free(target);
  if (!ok && error != ERROR_NOT_FOUND) store_error(error);
  CAMLreturn(Val_unit);
}

#else

#include <libsecret/secret.h>

static const SecretSchema schema = {
  .name = "org.ocaml.os-secrets",
  .flags = SECRET_SCHEMA_NONE,
  .attributes = { { "service", SECRET_SCHEMA_ATTRIBUTE_STRING },
                  { "account", SECRET_SCHEMA_ATTRIBUTE_STRING },
                  { NULL, 0 } }
};

static GHashTable *attributes(value service, value account)
{
  return secret_attributes_build(&schema, "service", String_val(service),
                                 "account", String_val(account), NULL);
}

CAMLprim value os_secrets_set(value service, value account, value secret)
{
  CAMLparam3(service, account, secret);
  GHashTable *attrs = attributes(service, account);
  SecretValue *data = secret_value_new((const char *)Bytes_val(secret),
                                       caml_string_length(secret), "application/octet-stream");
  GError *error = NULL;
  caml_enter_blocking_section();
  gboolean ok = secret_service_store_sync(NULL, &schema, attrs, SECRET_COLLECTION_DEFAULT,
                                          "OCaml application credential", data, NULL, &error);
  caml_leave_blocking_section();
  g_hash_table_unref(attrs);
  secret_value_unref(data);
  long code = error ? error->code : -1;
  if (error) g_error_free(error);
  if (!ok) store_error(code);
  CAMLreturn(Val_unit);
}

CAMLprim value os_secrets_get(value service, value account)
{
  CAMLparam2(service, account);
  CAMLlocal2(data, result);
  GHashTable *attrs = attributes(service, account);
  GError *error = NULL;
  caml_enter_blocking_section();
  SecretValue *found = secret_service_lookup_sync(NULL, &schema, attrs, NULL, &error);
  caml_leave_blocking_section();
  g_hash_table_unref(attrs);
  if (error) {
    long code = error->code;
    g_error_free(error);
    store_error(code);
  }
  if (!found) CAMLreturn(Val_none);
  gsize len;
  const char *bytes = secret_value_get(found, &len);
  data = caml_alloc_initialized_string(len, bytes);
  secret_value_unref(found);
  result = caml_alloc_small(1, 0);
  Field(result, 0) = data;
  CAMLreturn(result);
}

CAMLprim value os_secrets_delete(value service, value account)
{
  CAMLparam2(service, account);
  GHashTable *attrs = attributes(service, account);
  GError *error = NULL;
  caml_enter_blocking_section();
  secret_service_clear_sync(NULL, &schema, attrs, NULL, &error);
  caml_leave_blocking_section();
  g_hash_table_unref(attrs);
  if (error) {
    long code = error->code;
    g_error_free(error);
    store_error(code);
  }
  CAMLreturn(Val_unit);
}

#endif
