type language_range = { tag : string; wildcard : bool; q : float; index : int }

type candidate = {
  locale : string;
  q : float;
  range_index : int;
  specificity : int;
  supported_index : int;
}

let supported_locales = [ "en_US"; "es"; "fr" ]

let normalize_tag raw =
  String.trim raw
  |> String.map (fun c -> if c = '_' then '-' else c)
  |> String.lowercase_ascii

let primary_subtag tag =
  match String.index_opt tag '-' with
  | None -> tag
  | Some i -> String.sub tag 0 i

let is_ascii_letter = function 'a' .. 'z' | 'A' .. 'Z' -> true | _ -> false

let is_ascii_alnum = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' -> true
  | _ -> false

let valid_subtag ~primary s =
  let len = String.length s in
  len >= 1 && len <= 8
  && (if primary then is_ascii_letter s.[0] else true)
  && String.for_all (if primary then is_ascii_letter else is_ascii_alnum) s

let valid_language_tag raw =
  match String.split_on_char '-' (normalize_tag raw) with
  | [] | [ "" ] -> false
  | primary :: rest ->
      valid_subtag ~primary:true primary
      && List.for_all (valid_subtag ~primary:false) rest

let parse_qvalue raw =
  let raw = String.trim raw in
  let len = String.length raw in
  let rec digits_only i =
    i >= len
    || (match raw.[i] with '0' .. '9' -> true | _ -> false)
       && digits_only (i + 1)
  in
  match String.index_opt raw '.' with
  | None ->
      if String.equal raw "0" then Some 0.0
      else if String.equal raw "1" then Some 1.0
      else None
  | Some dot ->
      let whole = String.sub raw 0 dot in
      let fraction_len = len - dot - 1 in
      if
        (not (String.equal whole "0" || String.equal whole "1"))
        || fraction_len > 3
        || not (digits_only (dot + 1))
      then None
      else if
        String.equal whole "1"
        && not
             (String.for_all (Char.equal '0')
                (String.sub raw (dot + 1) fraction_len))
      then None
      else float_of_string_opt raw

let parse_q_params params =
  let rec loop = function
    | [] -> Some 1.0
    | param :: rest -> (
        match String.index_opt param '=' with
        | Some eq
          when String.equal
                 (String.lowercase_ascii (String.trim (String.sub param 0 eq)))
                 "q" ->
            let value =
              String.sub param (eq + 1) (String.length param - eq - 1)
            in
            parse_qvalue value
        | _ -> loop rest)
  in
  loop params

let parse_range index raw =
  match String.split_on_char ';' raw with
  | [] -> None
  | raw_tag :: params ->
      let tag = normalize_tag raw_tag in
      let wildcard = String.equal tag "*" in
      if (not wildcard) && not (valid_language_tag tag) then None
      else
        Option.map
          (fun q -> { tag; wildcard; q; index })
          (parse_q_params params)

let parse_header header =
  let rec loop index = function
    | [] -> []
    | raw :: rest -> (
        match parse_range index raw with
        | Some range -> range :: loop (index + 1) rest
        | None -> loop (index + 1) rest)
  in
  String.split_on_char ',' header |> loop 0

let match_specificity ~range_tag supported_tag =
  if String.equal range_tag supported_tag then Some 2
  else if String.equal (primary_subtag range_tag) (primary_subtag supported_tag)
  then Some 1
  else None

let candidate_for_range ~supported_index ~locale range =
  let specificity_opt =
    if range.wildcard then Some 0
    else match_specificity ~range_tag:range.tag (normalize_tag locale)
  in
  Option.map
    (fun specificity ->
      {
        locale;
        q = range.q;
        range_index = range.index;
        specificity;
        supported_index;
      })
    specificity_opt

let better_local a b =
  a.specificity > b.specificity
  || a.specificity = b.specificity
     && (a.q > b.q || (a.q = b.q && a.range_index < b.range_index))

let better_candidate a b =
  let a_explicit = a.specificity > 0 in
  let b_explicit = b.specificity > 0 in
  a.q > b.q
  || a.q = b.q
     && ((a_explicit && not b_explicit)
        || Bool.equal a_explicit b_explicit
           && (a.range_index < b.range_index
              || a.range_index = b.range_index
                 && (a.specificity > b.specificity
                    || a.specificity = b.specificity
                       && a.supported_index < b.supported_index)))

let choose_best better items =
  List.fold_left
    (fun best item ->
      match best with
      | None -> Some item
      | Some current -> if better item current then Some item else best)
    None items

let negotiate ?(supported = supported_locales) ?fallback header =
  if supported = [] then
    invalid_arg "Accept_language.negotiate: supported is empty";
  let canonical_or_none raw =
    let normalized = normalize_tag raw in
    List.find_opt
      (fun item -> String.equal (normalize_tag item) normalized)
      supported
  in
  let fallback_locale =
    match fallback with
    | Some raw -> (
        match canonical_or_none raw with
        | Some locale -> locale
        | None ->
            invalid_arg "Accept_language.negotiate: fallback is not supported")
    | None -> (
        match canonical_or_none "en_US" with
        | Some locale -> locale
        | None -> List.hd supported)
  in
  match header with
  | None -> fallback_locale
  | Some raw when String.trim raw = "" -> fallback_locale
  | Some raw -> (
      let ranges = parse_header raw in
      supported
      |> List.mapi (fun supported_index locale -> (supported_index, locale))
      |> List.filter_map (fun (supported_index, locale) ->
          ranges
          |> List.filter_map (candidate_for_range ~supported_index ~locale)
          |> choose_best better_local)
      |> List.filter (fun candidate -> candidate.q > 0.0)
      |> choose_best better_candidate
      |> function
      | Some candidate -> candidate.locale
      | None -> fallback_locale)
