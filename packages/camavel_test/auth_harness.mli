(** Low-latency Argon2id cost profile and authenticated session helpers for fast
    feature test suites. *)

(** {1 API} *)

val fast_password_cost : Camavel.Auth.Password.cost
(** Deterministic low-latency Argon2id cost profile for feature suites:
    [{ m_cost_kib = 1_024; t_cost = 1; parallelism = 1; hash_len = 32; salt_len
     = 16 }]. Exercises the exact same PHC v19 parser,
    [Eio.Executor_pool.submit_exn] dispatch, and [Eqaf.equal] tag verification
    as [owasp_production]. *)

val acting_as :
  store:Camavel_http.Session.Store.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  ?remember_me:bool ->
  Camavel_http.Session.Principal.t ->
  Test_client.t ->
  Test_client.t
(** Creates and persists an authenticated session in [store] and seeds the
    resulting session and [XSRF-TOKEN] cookies into [Test_client.t]. *)

val extract_reset_token_from_mail :
  Camavel.Mail.message -> (string, string) result
(** Parses the [token=...] query parameter from a captured password-reset email
    body so end-to-end tests exercise the full reset flow without reading raw
    tokens from private memory. *)
