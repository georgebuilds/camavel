(** Atomic local development mail capture driver writing [.eml] and [.json]
    artifacts with link extraction. *)

(** {1 Types and operations} *)

type link_source = Html_anchor of { label : string } | Plain_text
type extracted_link = { url : string; source : link_source }

type captured_entry = {
  id : string;
  message_id : string;
  captured_at : string;
  captured_at_s : float;
  mailable_name : string option;
  message : Mail_mailable.message;
  extracted_links : extracted_link list;
  eml_filename : string;
  eml_bytes : int;
}

val is_valid_entry_id : string -> bool
(** Strict match against [^[0-9]{8}T[0-9]{9}Z-[0-9a-f]{32}$]. Rejects path
    separators, ['..'], whitespace, and arbitrary filenames. *)

val extract_links :
  html_body:string option -> text_body:string -> extracted_link list

val format_eml :
  entry_id:string ->
  message_id:string ->
  now:Ptime.t ->
  Mail_mailable.message ->
  string

val make :
  fs:Eio.Fs.dir_ty Eio.Path.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  ?max_entries:int ->
  dir:string ->
  unit ->
  Mail_mailable.t

val list :
  fs:Eio.Fs.dir_ty Eio.Path.t ->
  dir:string ->
  (captured_entry list, string) result

val get :
  fs:Eio.Fs.dir_ty Eio.Path.t ->
  dir:string ->
  id:string ->
  (captured_entry option, string) result

val read_eml :
  fs:Eio.Fs.dir_ty Eio.Path.t ->
  dir:string ->
  id:string ->
  (string option, string) result

val clear : fs:Eio.Fs.dir_ty Eio.Path.t -> dir:string -> (int, string) result
