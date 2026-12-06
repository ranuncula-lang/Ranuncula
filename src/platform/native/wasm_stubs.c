/* stubs that call wasmhost (Rust; a wrapper over wasmtime) from OCaml */
#include <string.h>
#include <stdlib.h>
#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/memory.h>

typedef struct { unsigned char *ptr; size_t len; } RwBuf;
extern void *rw_load(const unsigned char *, size_t, RwBuf *);
extern RwBuf rw_imports(void *);
extern RwBuf rw_exports(void *);
extern void rw_free(RwBuf);
extern void rw_set_wasi(void *, const unsigned char *, size_t, const unsigned char *, size_t);
extern int rw_abi_version(void *, int *, RwBuf *);
extern int rw_call(void *, const unsigned char *, size_t, const unsigned char *, size_t, int, RwBuf *);

static value of_buf(RwBuf b) {
  value s = caml_alloc_initialized_string(b.len, (const char *)b.ptr);
  rw_free(b);
  return s;
}

/* string -> (nativeint, string) result */
value rana_wasm_load(value bytes) {
  CAMLparam1(bytes);
  CAMLlocal2(r, x);
  RwBuf err = { NULL, 0 };
  size_t n = caml_string_length(bytes);
  unsigned char *copy = (unsigned char *)malloc(n ? n : 1);
  memcpy(copy, String_val(bytes), n);
  void *h = rw_load(copy, n, &err);
  free(copy);
  if (h) {
    x = caml_copy_nativeint((intnat)h);
    r = caml_alloc(1, 0);
  } else {
    x = of_buf(err);
    r = caml_alloc(1, 1);
  }
  Store_field(r, 0, x);
  CAMLreturn(r);
}

value rana_wasm_imports(value h) {
  CAMLparam1(h);
  CAMLreturn(of_buf(rw_imports((void *)Nativeint_val(h))));
}

value rana_wasm_exports(value h) {
  CAMLparam1(h);
  CAMLreturn(of_buf(rw_exports((void *)Nativeint_val(h))));
}

/* nativeint -> string -> string -> int * string */
value rana_wasm_call(value h, value fname, value args, value io) {
  CAMLparam4(h, fname, args, io);
  CAMLlocal2(r, s);
  size_t fn = caml_string_length(fname), an = caml_string_length(args);
  unsigned char *f = (unsigned char *)malloc(fn ? fn : 1), *a = (unsigned char *)malloc(an ? an : 1);
  memcpy(f, String_val(fname), fn);
  memcpy(a, String_val(args), an);
  RwBuf out = { NULL, 0 };
  int code = rw_call((void *)Nativeint_val(h), f, fn, a, an, Bool_val(io), &out);
  free(f);
  free(a);
  s = of_buf(out);
  r = caml_alloc_tuple(2);
  Store_field(r, 0, Val_int(code));
  Store_field(r, 1, s);
  CAMLreturn(r);
}

/* nativeint -> string -> string -> unit (arguments and environment variables, NUL-separated) */
value rana_wasm_set_wasi(value h, value args, value env) {
  CAMLparam3(h, args, env);
  size_t an = caml_string_length(args), en = caml_string_length(env);
  unsigned char *a = (unsigned char *)malloc(an ? an : 1), *e = (unsigned char *)malloc(en ? en : 1);
  memcpy(a, String_val(args), an);
  memcpy(e, String_val(env), en);
  rw_set_wasi((void *)Nativeint_val(h), a, an, e, en);
  free(a);
  free(e);
  CAMLreturn(Val_unit);
}

/* nativeint -> int * int * string (status, version, description) */
value rana_wasm_abi_version(value h) {
  CAMLparam1(h);
  CAMLlocal2(r, s);
  RwBuf err = { NULL, 0 };
  int v = 0;
  int code = rw_abi_version((void *)Nativeint_val(h), &v, &err);
  s = of_buf(err);
  r = caml_alloc_tuple(3);
  Store_field(r, 0, Val_int(code));
  Store_field(r, 1, Val_int(v));
  Store_field(r, 2, s);
  CAMLreturn(r);
}
