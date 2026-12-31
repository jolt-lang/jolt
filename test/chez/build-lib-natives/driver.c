/* driver.c — call what a jolt --library links in itself, from a host that opens
 * it RTLD_LOCAL: none of the library's symbols are in the global scope then, so
 * its runtime has to know them some other way than by looking them up there.
 *   driver LIBRARY EXPORT... */
#include <stdio.h>
#include <dlfcn.h>
typedef int (*init_fn)(int, char**);
typedef void* (*lookup_fn)(const char*);
typedef long long (*nat_fn)(long long);

int main(int argc, char** argv) {
  void* h = argc > 1 ? dlopen(argv[1], RTLD_NOW | RTLD_LOCAL) : 0;
  if (!h) { fprintf(stderr, "dlopen failed: %s\n", dlerror()); return 1; }
  init_fn init = (init_fn)dlsym(h, "jolt_library_init");
  lookup_fn lookup = (lookup_fn)dlsym(h, "jolt_lookup");
  if (!init || !lookup || init(0, NULL) != 0) { fprintf(stderr, "init failed\n"); return 1; }
  for (int i = 2; i < argc; i++) {
    nat_fn f = (nat_fn)lookup(argv[i]);
    if (!f) { fprintf(stderr, "jolt_lookup(\"%s\") returned NULL\n", argv[i]); return 1; }
    printf("%s %lld\n", argv[i], f(3));
  }
  return 0;
}
