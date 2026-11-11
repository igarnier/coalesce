/* argon2id password hashing (SPEC §1.2), through the system libargon2.
   Both functions copy their arguments and release the OCaml runtime while
   hashing, so they can run in a system thread without blocking the others. */

#include <stdlib.h>
#include <string.h>
#include <argon2.h>
#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/fail.h>
#include <caml/threads.h>

static char *copy_string(value s, size_t *len)
{
  *len = caml_string_length(s);
  char *p = malloc(*len + 1);
  if (p == NULL) caml_raise_out_of_memory();
  memcpy(p, String_val(s), *len);
  p[*len] = '\0';
  return p;
}

/* hash : t_cost -> m_cost_kib -> parallelism -> salt -> password -> string */
CAMLprim value coalesce_argon2id_hash(value t_cost, value m_cost, value par, value salt, value pwd)
{
  CAMLparam5(t_cost, m_cost, par, salt, pwd);
  CAMLlocal1(res);
  uint32_t t = Int_val(t_cost), m = Int_val(m_cost), p = Int_val(par);
  const size_t hashlen = 32;
  size_t saltlen, pwdlen;
  char *s = copy_string(salt, &saltlen);
  char *w = copy_string(pwd, &pwdlen);
  size_t enclen = argon2_encodedlen(t, m, p, saltlen, hashlen, Argon2_id);
  char *enc = malloc(enclen);
  if (enc == NULL) {
    free(s);
    free(w);
    caml_raise_out_of_memory();
  }
  caml_release_runtime_system();
  int rc = argon2id_hash_encoded(t, m, p, w, pwdlen, s, saltlen, hashlen, enc, enclen);
  caml_acquire_runtime_system();
  memset(w, 0, pwdlen);
  free(w);
  free(s);
  if (rc != ARGON2_OK) {
    free(enc);
    caml_failwith(argon2_error_message(rc));
  }
  res = caml_copy_string(enc);
  free(enc);
  CAMLreturn(res);
}

/* verify : encoded -> password -> bool. A malformed hash fails. */
CAMLprim value coalesce_argon2id_verify(value encoded, value pwd)
{
  CAMLparam2(encoded, pwd);
  size_t enclen, pwdlen;
  char *e = copy_string(encoded, &enclen);
  char *w = copy_string(pwd, &pwdlen);
  caml_release_runtime_system();
  int rc = argon2id_verify(e, w, pwdlen);
  caml_acquire_runtime_system();
  memset(w, 0, pwdlen);
  free(w);
  free(e);
  if (rc == ARGON2_OK) CAMLreturn(Val_true);
  if (rc == ARGON2_VERIFY_MISMATCH) CAMLreturn(Val_false);
  caml_failwith(argon2_error_message(rc));
}
