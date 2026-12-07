/* Mitigation for upstream postgresql-ocaml <= 5.4.0 bytecode C-stub ABI bug:
 * In postgresql_stubs.c, PQsendQueryParams_stub_bc is declared with 6 value
 * parameters instead of (value *argv, int argn) as required by the OCaml
 * bytecode interpreter for C primitives with > 5 arguments, causing immediate
 * SIGSEGV under ocamlrun and utop when executing async PostgreSQL queries. */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#define CAML_NAME_SPACE
#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/fail.h>
#include <string.h>

#ifdef _WIN32

CAMLprim value camavel_pg_bytecode_shim_init(value v_unit) {
  (void)v_unit;
  return Val_unit;
}

#else

#include <dlfcn.h>

#ifdef __APPLE__
#include <mach-o/dyld.h>
#endif

typedef intnat (*pq_send_query_params_native_fn)(
    value, value, value, value, value, value);

static pq_send_query_params_native_fn resolve_native_stub(void) {
  static pq_send_query_params_native_fn cached = NULL;
  if (cached != NULL) {
    return cached;
  }

  void *sym = dlsym(RTLD_DEFAULT, "PQsendQueryParams_stub");
  if (sym != NULL) {
    cached = (pq_send_query_params_native_fn)sym;
    return cached;
  }

#ifdef __APPLE__
  uint32_t count = _dyld_image_count();
  for (uint32_t i = 0; i < count; i++) {
    const char *name = _dyld_get_image_name(i);
    if (name != NULL && strstr(name, "dllpostgresql_stubs") != NULL) {
      void *h = dlopen(name, RTLD_LAZY | RTLD_NOLOAD);
      if (h != NULL) {
        sym = dlsym(h, "PQsendQueryParams_stub");
        if (sym != NULL) {
          cached = (pq_send_query_params_native_fn)sym;
          return cached;
        }
      }
    }
  }
#endif

  void *h_fallback = dlopen("dllpostgresql_stubs.so", RTLD_LAZY);
  if (h_fallback != NULL) {
    sym = dlsym(h_fallback, "PQsendQueryParams_stub");
    if (sym != NULL) {
      cached = (pq_send_query_params_native_fn)sym;
      return cached;
    }
  }

  caml_failwith("pg_bytecode_shim: unable to resolve PQsendQueryParams_stub");
}

CAMLprim value camavel_pg_bytecode_shim_init(value v_unit) {
  (void)v_unit;
  return Val_unit;
}

__attribute__((weak))
CAMLprim value PQsendQueryParams_stub_bc(value *argv, int argn) {
  (void)argn;
  pq_send_query_params_native_fn fn = resolve_native_stub();
  return Val_int(fn(argv[0], argv[1], argv[2], argv[3], argv[4], argv[5]));
}

#endif
