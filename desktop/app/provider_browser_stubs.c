#include <caml/mlvalues.h>

#ifdef __APPLE__
#include <CoreFoundation/CoreFoundation.h>
#include <objc/message.h>
#include <objc/runtime.h>
#endif

CAMLprim value ochat_provider_open_https(value encoded) {
#ifdef __APPLE__
  CFURLRef url = CFURLCreateWithBytes(
      kCFAllocatorDefault, (const UInt8 *)String_val(encoded),
      caml_string_length(encoded), kCFStringEncodingUTF8, NULL);
  if (url == NULL) return Val_false;

  Class workspace_class = objc_getClass("NSWorkspace");
  id (*shared_workspace)(Class, SEL) = (void *)objc_msgSend;
  BOOL (*open_url)(id, SEL, CFURLRef) = (void *)objc_msgSend;
  id workspace = shared_workspace(workspace_class, sel_registerName("sharedWorkspace"));
  BOOL opened = open_url(workspace, sel_registerName("openURL:"), url);
  CFRelease(url);
  return Val_bool(opened);
#else
  (void)encoded;
  return Val_false;
#endif
}
