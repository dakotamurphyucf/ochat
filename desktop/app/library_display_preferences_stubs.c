#include <caml/mlvalues.h>

#ifdef __APPLE__
#include <dispatch/dispatch.h>
#include <errno.h>
#include <fcntl.h>
#include <objc/message.h>
#include <objc/runtime.h>
#include <pthread.h>
#include <unistd.h>

/* AppKit only calls native blocks. The OCaml UI domain owns and drains the
   pipe. Tokens prevent callbacks queued for a closed window from reaching
   a later app run. The pipe is a wakeup; read the latest flags separately. */
static pthread_mutex_t lock = PTHREAD_MUTEX_INITIALIZER;
static int writer = -1;
static int flags = -1;
static intnat generation;
static id notification_center;
static id notification_observer;
extern id const NSWorkspaceAccessibilityDisplayOptionsDidChangeNotification;

static id object_message(id object, const char *selector) {
  return ((id (*)(id, SEL))objc_msgSend)(object, sel_registerName(selector));
}

static void remove_observer(id center, id observer) {
  if (observer != nil) {
    ((void (*)(id, SEL, id))objc_msgSend)(
        center, sel_registerName("removeObserver:"), observer);
    ((void (*)(id, SEL))objc_msgSend)(observer, sel_registerName("release"));
  }
  ((void (*)(id, SEL))objc_msgSend)(center, sel_registerName("release"));
}

static int preferences(id workspace) {
  BOOL (*preference)(id, SEL) = (BOOL (*)(id, SEL))objc_msgSend;
  return
      (preference(workspace, sel_registerName("accessibilityDisplayShouldIncreaseContrast")) ? 1 : 0) |
      (preference(workspace, sel_registerName("accessibilityDisplayShouldReduceTransparency")) ? 2 : 0);
}

static void publish(intnat token, int current) {
  pthread_mutex_lock(&lock);
  if (writer != -1 && generation == token && flags != current) {
    flags = current;
    /* A full pipe already has a wakeup; F_SETNOSIGPIPE protects cancellation
       even if the pipe reader is torn down by another cleanup first. */
    char byte = 0;
    ssize_t written;
    do {
      written = write(writer, &byte, 1);
    } while (written < 0 && errno == EINTR);
  }
  pthread_mutex_unlock(&lock);
}

static void install(intnat token) {
  pthread_mutex_lock(&lock);
  int current = writer != -1 && generation == token;
  pthread_mutex_unlock(&lock);
  if (!current)
    return;

  id workspace = object_message((id)objc_getClass("NSWorkspace"), "sharedWorkspace");
  id center = object_message(object_message(workspace, "notificationCenter"), "retain");
  id main_queue = object_message((id)objc_getClass("NSOperationQueue"), "mainQueue");
  id observer = ((id (*)(id, SEL, id, id, id, void (^)(id)))objc_msgSend)(
      center, sel_registerName("addObserverForName:object:queue:usingBlock:"),
      NSWorkspaceAccessibilityDisplayOptionsDidChangeNotification, workspace, main_queue, ^(id notification) {
        (void)notification;
        publish(token, preferences(workspace));
      });
  if (observer == nil) {
    remove_observer(center, nil);
    publish(token, -2);
    return;
  }
  observer = object_message(observer, "retain");

  pthread_mutex_lock(&lock);
  current = writer != -1 && generation == token;
  if (current) {
    notification_center = center;
    notification_observer = observer;
  }
  pthread_mutex_unlock(&lock);
  if (current)
    publish(token, preferences(workspace));
  else
    remove_observer(center, observer);
}

CAMLprim value ochat_library_display_preferences_initial(value unit) {
  (void)unit;
  return Val_long(preferences(object_message((id)objc_getClass("NSWorkspace"), "sharedWorkspace")));
}

CAMLprim value ochat_library_display_preferences_start(value fd) {
  int owned = fcntl(Int_val(fd), F_DUPFD_CLOEXEC, 0);
  if (owned == -1)
    return Val_long(0);
  int status = fcntl(owned, F_GETFL);
  if (status == -1 || fcntl(owned, F_SETFL, status | O_NONBLOCK) == -1 ||
      fcntl(owned, F_SETNOSIGPIPE, 1) == -1) {
    close(owned);
    return Val_long(0);
  }

  pthread_mutex_lock(&lock);
  if (writer != -1 || generation == Max_long) {
    pthread_mutex_unlock(&lock);
    close(owned);
    return Val_long(0);
  }
  intnat token = ++generation;
  writer = owned;
  flags = -1;
  pthread_mutex_unlock(&lock);
  dispatch_async(dispatch_get_main_queue(), ^{ install(token); });
  return Val_long(token);
}

CAMLprim value ochat_library_display_preferences_read(value token) {
  pthread_mutex_lock(&lock);
  int current = (writer != -1 && generation == Long_val(token)) ? flags : -1;
  pthread_mutex_unlock(&lock);
  return Val_long(current);
}

CAMLprim value ochat_library_display_preferences_stop(value token) {
  id center = nil, observer = nil;
  pthread_mutex_lock(&lock);
  if (writer != -1 && generation == Long_val(token)) {
    close(writer);
    writer = -1;
    center = notification_center;
    observer = notification_observer;
    notification_center = nil;
    notification_observer = nil;
  }
  pthread_mutex_unlock(&lock);
  /* NSNotificationCenter removal is thread-safe. Never synchronously
     dispatch to a main loop that might already be shutting down. */
  remove_observer(center, observer);
  return Val_unit;
}

#else
CAMLprim value ochat_library_display_preferences_initial(value unit) {
  (void)unit;
  return Val_long(0);
}

CAMLprim value ochat_library_display_preferences_start(value fd) {
  (void)fd;
  return Val_long(-1);
}

CAMLprim value ochat_library_display_preferences_read(value token) {
  (void)token;
  return Val_long(-1);
}

CAMLprim value ochat_library_display_preferences_stop(value token) {
  (void)token;
  return Val_unit;
}
#endif
