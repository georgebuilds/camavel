module Timezone = struct
  type t =
    | Utc
    | Fixed_offset of { name : string; offset_minutes : int }
    | Iana of {
        name : string;
        transitions : (int64 * int) array;
        default_offset_s : int;
      }

  let utc = Utc

  let format_offset_minutes mins =
    let sign = if mins < 0 then '-' else '+' in
    let abs_m = abs mins in
    Printf.sprintf "%c%02d:%02d" sign (abs_m / 60) (abs_m mod 60)

  let fixed_offset_minutes mins =
    if mins < -840 || mins > 840 then
      Error
        (Printf.sprintf
           "Timezone offset %d minutes is outside [-840..840] (-14:00..+14:00)"
           mins)
    else if mins = 0 then
      Ok (Fixed_offset { name = "+00:00"; offset_minutes = 0 })
    else
      Ok
        (Fixed_offset
           { name = format_offset_minutes mins; offset_minutes = mins })

  let read_be_u32 s off =
    let b0 = Char.code s.[off] in
    let b1 = Char.code s.[off + 1] in
    let b2 = Char.code s.[off + 2] in
    let b3 = Char.code s.[off + 3] in
    (b0 lsl 24) lor (b1 lsl 16) lor (b2 lsl 8) lor b3

  let read_be_i32 s off =
    let b0 = Int32.of_int (Char.code s.[off]) in
    let b1 = Int32.of_int (Char.code s.[off + 1]) in
    let b2 = Int32.of_int (Char.code s.[off + 2]) in
    let b3 = Int32.of_int (Char.code s.[off + 3]) in
    Int32.logor (Int32.shift_left b0 24)
      (Int32.logor (Int32.shift_left b1 16)
         (Int32.logor (Int32.shift_left b2 8) b3))

  let read_be_i64 s off =
    let hi = Int64.logand (Int64.of_int32 (read_be_i32 s off)) 0xFFFFFFFFL in
    let lo =
      Int64.logand (Int64.of_int32 (read_be_i32 s (off + 4))) 0xFFFFFFFFL
    in
    Int64.logor (Int64.shift_left hi 32) lo

  let parse_tzif_block ~is_64bit data off =
    let len = String.length data in
    if off + 44 > len then Error "TZif header truncated"
    else if String.sub data off 4 <> "TZif" then
      Error "Invalid TZif magic header"
    else
      let version = data.[off + 4] in
      let isutcnt = read_be_u32 data (off + 20) in
      let isstdcnt = read_be_u32 data (off + 24) in
      let leapcnt = read_be_u32 data (off + 28) in
      let timecnt = read_be_u32 data (off + 32) in
      let typecnt = read_be_u32 data (off + 36) in
      let charcnt = read_be_u32 data (off + 40) in
      if typecnt < 1 then Error "TZif file has zero local time type records"
      else
        let time_width = if is_64bit then 8 else 4 in
        let leap_width = if is_64bit then 12 else 8 in
        let times_off = off + 44 in
        let type_idx_off = times_off + (timecnt * time_width) in
        let ttinfo_off = type_idx_off + timecnt in
        let abbrev_off = ttinfo_off + (typecnt * 6) in
        let leap_off = abbrev_off + charcnt in
        let isstd_off = leap_off + (leapcnt * leap_width) in
        let isut_off = isstd_off + isstdcnt in
        let block_end = isut_off + isutcnt in
        if block_end > len then Error "TZif data block truncated"
        else
          let ttinfos =
            Array.init typecnt (fun i ->
                let p = ttinfo_off + (i * 6) in
                let utoff = Int32.to_int (read_be_i32 data p) in
                let isdst = Char.code data.[p + 4] <> 0 in
                (utoff, isdst))
          in
          let default_offset_s =
            let found = ref None in
            Array.iter
              (fun (utoff, isdst) ->
                if Option.is_none !found && not isdst then found := Some utoff)
              ttinfos;
            match !found with Some u -> u | None -> fst ttinfos.(0)
          in
          let ok = ref true in
          let transitions =
            Array.init timecnt (fun i ->
                let ts =
                  if is_64bit then read_be_i64 data (times_off + (i * 8))
                  else Int64.of_int32 (read_be_i32 data (times_off + (i * 4)))
                in
                let idx = Char.code data.[type_idx_off + i] in
                if idx >= typecnt then (
                  ok := false;
                  (ts, default_offset_s))
                else (ts, fst ttinfos.(idx)))
          in
          if not !ok then Error "TZif transition index out of range"
          else Ok (version, transitions, default_offset_s, block_end)

  (* Expand recurring TZif rules into the same ordered transition table used
     for historical offsets and for cron's skipped-hour checks. *)
  let extend_transitions transitions footer =
    let invalid () = invalid_arg "unsupported TZif footer" in
    let seconds text =
      let sign = if text.[0] = '-' then -1 else 1 in
      let start = if text.[0] = '-' || text.[0] = '+' then 1 else 0 in
      let parts =
        String.sub text start (String.length text - start)
        |> String.split_on_char ':' |> List.map int_of_string
      in
      sign
      *
      match parts with
      | [ h ] -> h * 3600
      | [ h; m ] when m < 60 -> (h * 3600) + (m * 60)
      | [ h; m; s ] when m < 60 && s < 60 -> (h * 3600) + (m * 60) + s
      | _ -> invalid ()
    in
    let rule text =
      let date, at =
        match String.split_on_char '/' text with
        | [ d ] -> (d, 7200)
        | [ d; t ] -> (d, seconds t)
        | _ -> invalid ()
      in
      let month, week, weekday =
        Scanf.sscanf date "M%d.%d.%d%!" (fun m w d -> (m, w, d))
      in
      if
        month < 1 || month > 12 || week < 1 || week > 5 || weekday < 0
        || weekday > 6
      then invalid ();
      fun year offset ->
        let first = Option.get (Ptime.of_date (year, month, 1)) in
        let day =
          match Ptime.weekday first with
          | `Sun -> 0
          | `Mon -> 1
          | `Tue -> 2
          | `Wed -> 3
          | `Thu -> 4
          | `Fri -> 5
          | `Sat -> 6
        in
        let d = ((weekday + 7 - day) mod 7) + ((week - 1) * 7) in
        let d =
          if Option.is_none (Ptime.of_date (year, month, d + 1)) then d - 7
          else d
        in
        Int64.add
          (Int64.of_float (Ptime.to_float_s first))
          (Int64.of_int ((d * 86400) + at - offset))
    in
    try
      match String.split_on_char ',' footer with
      | [ "" ] -> Ok transitions
      | zone :: rules ->
          let i = ref 0 and n = String.length zone in
          let take pred =
            let start = !i in
            while !i < n && pred zone.[!i] do
              incr i
            done;
            if !i = start then invalid ();
            String.sub zone start (!i - start)
          in
          let name () =
            if zone.[!i] = '<' then i := String.index_from zone !i '>' + 1
            else
              ignore
                (take (function 'a' .. 'z' | 'A' .. 'Z' -> true | _ -> false))
          in
          let offset () =
            -seconds
               (take (function
                 | '0' .. '9' | '+' | '-' | ':' -> true
                 | _ -> false))
          in
          name ();
          let standard = offset () in
          if !i = n && rules = [] then Ok transitions
          else (
            name ();
            let summer = if !i = n then standard + 3600 else offset () in
            if !i <> n then invalid ();
            let start, finish =
              match rules with [ a; b ] -> (rule a, rule b) | _ -> invalid ()
            in
            let last =
              if Array.length transitions = 0 then Int64.min_int
              else fst transitions.(Array.length transitions - 1)
            in
            let first_year =
              match Ptime.of_float_s (Int64.to_float last) with
              | Some pt ->
                  let y, _, _ = Ptime.to_date pt in
                  max 0 (y - 1)
              | None -> if last < 0L then 0 else 10000
            in
            let extra = ref [] in
            let add t offset =
              if t > last then extra := (t, offset) :: !extra
            in
            for y = first_year to 9999 do
              add (start y standard) summer;
              add (finish y summer) standard
            done;
            Ok
              (Array.append transitions
                 (Array.of_list (List.sort compare !extra))))
      | [] -> invalid ()
    with
    | Invalid_argument _ | Failure _ | Not_found | End_of_file
    | Scanf.Scan_failure _
    ->
      Error "Unsupported TZif footer rule"

  let parse_tzif_bytes ~name data =
    match parse_tzif_block ~is_64bit:false data 0 with
    | Error _ as e -> e
    | Ok (version, v1_transitions, v1_default, v1_end) -> (
        match version with
        | '\x00' ->
            Ok
              (Iana
                 {
                   name;
                   transitions = v1_transitions;
                   default_offset_s = v1_default;
                 })
        | '2' | '3' | '4' -> (
            match parse_tzif_block ~is_64bit:true data v1_end with
            | Error _ as e -> e
            | Ok (_, transitions, default_offset_s, stop) ->
                let footer =
                  String.sub data stop (String.length data - stop)
                  |> String.trim
                in
                Result.map
                  (fun transitions ->
                    Iana { name; transitions; default_offset_s })
                  (extend_transitions transitions footer))
        | other ->
            Error
              (Printf.sprintf "Unsupported TZif version byte 0x%02x in %s"
                 (Char.code other) name))

  let parse_fixed_offset raw =
    if String.length raw <> 6 then None
    else
      match (raw.[0], raw.[3]) with
      | ('+' | '-'), ':' -> (
          let sign = if raw.[0] = '-' then -1 else 1 in
          match
            ( int_of_string_opt (String.sub raw 1 2),
              int_of_string_opt (String.sub raw 4 2) )
          with
          | Some hh, Some mm
            when hh >= 0 && hh <= 14 && mm >= 0 && mm <= 59
                 && not (hh = 14 && mm > 0) ->
              let total = sign * ((hh * 60) + mm) in
              Some (fixed_offset_minutes total)
          | _ ->
              Some
                (Error
                   (Printf.sprintf
                      "Invalid fixed timezone offset %S (expected +HH:MM or \
                       -HH:MM in -14:00..+14:00)"
                      raw)))
      | _ -> None

  let validate_iana_name raw =
    let len = String.length raw in
    if len = 0 || len > 128 then
      Error (Printf.sprintf "Invalid timezone identifier %S" raw)
    else if
      raw.[0] = '/' || String.contains raw '\x00' || String.contains raw '\\'
    then
      Error
        (Printf.sprintf
           "Timezone identifier %S cannot start with '/' or contain NUL or '\\'"
           raw)
    else
      let segments = String.split_on_char '/' raw in
      let bad_seg =
        List.exists
          (fun seg ->
            seg = "" || seg = "." || seg = ".."
            ||
            let ok = ref true in
            String.iter
              (function
                | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' | '-' | '+' | '.'
                  ->
                    ()
                | _ -> ok := false)
              seg;
            not !ok)
          segments
      in
      if bad_seg then
        Error (Printf.sprintf "Invalid IANA timezone identifier %S" raw)
      else Ok raw

  let of_string ?(zoneinfo_dir = "/usr/share/zoneinfo") raw =
    let trimmed = String.trim raw in
    if trimmed = "" then Error "Timezone cannot be empty"
    else if String.equal trimmed "UTC" || String.equal trimmed "Z" then Ok Utc
    else
      match parse_fixed_offset trimmed with
      | Some res -> res
      | None -> (
          match validate_iana_name trimmed with
          | Error _ as e -> e
          | Ok iana_name -> (
              let path = Filename.concat zoneinfo_dir iana_name in
              if not (Sys.file_exists path) then
                Error
                  (Printf.sprintf
                     "Unknown timezone %S (zoneinfo file not found at %s)"
                     iana_name path)
              else if Sys.is_directory path then
                Error
                  (Printf.sprintf
                     "Timezone %S resolved to a directory rather than a TZif \
                      file"
                     iana_name)
              else
                try
                  let data =
                    In_channel.with_open_bin path In_channel.input_all
                  in
                  parse_tzif_bytes ~name:iana_name data
                with Sys_error msg ->
                  Error
                    (Printf.sprintf "Could not read zoneinfo file %s: %s" path
                       msg)))

  let name = function
    | Utc -> "UTC"
    | Fixed_offset { name; _ } -> name
    | Iana { name; _ } -> name

  let offset_seconds_at tz ~utc_epoch_s =
    match tz with
    | Utc -> 0
    | Fixed_offset { offset_minutes; _ } -> offset_minutes * 60
    | Iana { transitions; default_offset_s; _ } ->
        let n = Array.length transitions in
        if n = 0 || Int64.compare utc_epoch_s (fst transitions.(0)) < 0 then
          default_offset_s
        else
          let lo = ref 0 in
          let hi = ref (n - 1) in
          while !lo < !hi do
            let mid = !lo + ((!hi - !lo + 1) / 2) in
            if Int64.compare (fst transitions.(mid)) utc_epoch_s <= 0 then
              lo := mid
            else hi := mid - 1
          done;
          snd transitions.(!lo)

  let has_transition_between tz ~from_s ~to_s =
    match tz with
    | Utc | Fixed_offset _ -> false
    | Iana { transitions; _ } ->
        let n = Array.length transitions in
        if n = 0 then false
        else
          let lo = ref 0 in
          let hi = ref n in
          while !lo < !hi do
            let mid = !lo + ((!hi - !lo) / 2) in
            if Int64.compare (fst transitions.(mid)) from_s <= 0 then
              lo := mid + 1
            else hi := mid
          done;
          !lo < n && Int64.compare (fst transitions.(!lo)) to_s <= 0

  let to_local_date_time tz pt =
    let utc_epoch_s = Int64.of_float (Float.floor (Ptime.to_float_s pt)) in
    let offset_s = offset_seconds_at tz ~utc_epoch_s in
    Ptime.to_date_time ~tz_offset_s:offset_s pt

  let equal a b =
    match (a, b) with
    | Utc, Utc -> true
    | Fixed_offset x, Fixed_offset y -> x.offset_minutes = y.offset_minutes
    | Iana x, Iana y ->
        String.equal x.name y.name
        && x.default_offset_s = y.default_offset_s
        && x.transitions = y.transitions
    | _ -> false

  let pp fmt tz = Format.pp_print_string fmt (name tz)
end

module Cron = struct
  type field_kind =
    [ `Field_count | `Minute | `Hour | `Day_of_month | `Month | `Day_of_week ]

  type parse_error = {
    raw : string;
    field : field_kind;
    token : string;
    reason : string;
  }

  type t = {
    raw : string;
    minutes : bool array;
    hours : bool array;
    doms : bool array;
    months : bool array;
    dows : bool array;
    hour_restricted : bool;
    dom_restricted : bool;
    dow_restricted : bool;
  }

  let field_kind_to_string = function
    | `Field_count -> "field_count"
    | `Minute -> "minute"
    | `Hour -> "hour"
    | `Day_of_month -> "day_of_month"
    | `Month -> "month"
    | `Day_of_week -> "day_of_week"

  let parse_error_to_string (err : parse_error) =
    Printf.sprintf "Invalid cron expression %S (%s token %S): %s" err.raw
      (field_kind_to_string err.field)
      err.token err.reason

  let pp_parse_error fmt err =
    Format.pp_print_string fmt (parse_error_to_string err)

  let month_names =
    [
      ("JAN", 1);
      ("FEB", 2);
      ("MAR", 3);
      ("APR", 4);
      ("MAY", 5);
      ("JUN", 6);
      ("JUL", 7);
      ("AUG", 8);
      ("SEP", 9);
      ("OCT", 10);
      ("NOV", 11);
      ("DEC", 12);
    ]

  let dow_names =
    [
      ("SUN", 0);
      ("MON", 1);
      ("TUE", 2);
      ("WED", 3);
      ("THU", 4);
      ("FRI", 5);
      ("SAT", 6);
    ]

  let is_ascii_digits s =
    let len = String.length s in
    if len = 0 then false
    else
      let ok = ref true in
      for i = 0 to len - 1 do
        match s.[i] with '0' .. '9' -> () | _ -> ok := false
      done;
      !ok

  let parse_atom ~raw ~field ~min_v ~max_v ~names tok =
    let up = String.uppercase_ascii tok in
    match List.assoc_opt up names with
    | Some n -> Ok n
    | None -> (
        if not (is_ascii_digits tok) then
          Error
            {
              raw;
              field;
              token = tok;
              reason = Printf.sprintf "expected integer in [%d..%d]" min_v max_v;
            }
        else
          match int_of_string_opt tok with
          | Some n when n >= min_v && n <= max_v -> Ok n
          | _ ->
              Error
                {
                  raw;
                  field;
                  token = tok;
                  reason =
                    Printf.sprintf "value %S is outside [%d..%d]" tok min_v
                      max_v;
                })

  let parse_field ~raw ~field ~min_v ~max_v ~size ~normalize ~names token =
    let bits = Array.make size false in
    let err reason = Error { raw; field; token; reason } in
    if String.length token = 0 then err "field cannot be empty"
    else
      let parts = String.split_on_char ',' token in
      let rec parse_parts = function
        | [] -> Ok bits
        | part :: rest -> (
            if String.length part = 0 then
              err "empty item in comma-separated list"
            else
              let base_part, step_res =
                match String.split_on_char '/' part with
                | [ b ] -> (b, Ok 1)
                | [ b; s ] -> (
                    if not (is_ascii_digits s) then
                      ( b,
                        Error
                          {
                            raw;
                            field;
                            token = part;
                            reason = "step must be a positive integer";
                          } )
                    else
                      match int_of_string_opt s with
                      | Some n when n >= 1 -> (b, Ok n)
                      | _ ->
                          ( b,
                            Error
                              {
                                raw;
                                field;
                                token = part;
                                reason = "step must be >= 1";
                              } ))
                | _ ->
                    ( part,
                      Error
                        {
                          raw;
                          field;
                          token = part;
                          reason = "multiple '/' step separators";
                        } )
              in
              match step_res with
              | Error _ as e -> e
              | Ok step -> (
                  let range_res =
                    if String.equal base_part "*" then Ok (min_v, max_v)
                    else
                      match String.split_on_char '-' base_part with
                      | [ single ] -> (
                          match
                            parse_atom ~raw ~field ~min_v ~max_v ~names single
                          with
                          | Error _ as e -> e
                          | Ok v ->
                              if String.contains part '/' then Ok (v, max_v)
                              else Ok (v, v))
                      | [ lo_s; hi_s ] -> (
                          match
                            ( parse_atom ~raw ~field ~min_v ~max_v ~names lo_s,
                              parse_atom ~raw ~field ~min_v ~max_v ~names hi_s
                            )
                          with
                          | (Error _ as e), _ -> e
                          | _, (Error _ as e) -> e
                          | Ok lo, Ok hi ->
                              if lo > hi then
                                Error
                                  {
                                    raw;
                                    field;
                                    token = part;
                                    reason =
                                      Printf.sprintf
                                        "range start %d exceeds end %d" lo hi;
                                  }
                              else Ok (lo, hi))
                      | _ ->
                          Error
                            {
                              raw;
                              field;
                              token = part;
                              reason = "malformed range syntax";
                            }
                  in
                  match range_res with
                  | Error _ as e -> e
                  | Ok (lo, hi) ->
                      for v = lo to hi do
                        if (v - lo) mod step = 0 then bits.(normalize v) <- true
                      done;
                      parse_parts rest))
      in
      parse_parts parts

  let is_unrestricted_token tok = String.equal tok "*" || String.equal tok "*/1"

  let split_whitespace s =
    let len = String.length s in
    let rec loop i acc =
      if i >= len then List.rev acc
      else if s.[i] = ' ' || s.[i] = '\t' || s.[i] = '\n' || s.[i] = '\r' then
        loop (i + 1) acc
      else
        let j = ref i in
        while
          !j < len
          && s.[!j] <> ' '
          && s.[!j] <> '\t'
          && s.[!j] <> '\n'
          && s.[!j] <> '\r'
        do
          incr j
        done;
        loop !j (String.sub s i (!j - i) :: acc)
    in
    loop 0 []

  let parse raw =
    let fields = split_whitespace raw in
    match fields with
    | [ min_t; hr_t; dom_t; mon_t; dow_t ] ->
        let ( let* ) = Result.bind in
        let* minutes =
          parse_field ~raw ~field:`Minute ~min_v:0 ~max_v:59 ~size:60
            ~normalize:(fun x -> x)
            ~names:[] min_t
        in
        let* hours =
          parse_field ~raw ~field:`Hour ~min_v:0 ~max_v:23 ~size:24
            ~normalize:(fun x -> x)
            ~names:[] hr_t
        in
        let* doms =
          parse_field ~raw ~field:`Day_of_month ~min_v:1 ~max_v:31 ~size:32
            ~normalize:(fun x -> x)
            ~names:[] dom_t
        in
        let* months =
          parse_field ~raw ~field:`Month ~min_v:1 ~max_v:12 ~size:13
            ~normalize:(fun x -> x)
            ~names:month_names mon_t
        in
        let* dows =
          parse_field ~raw ~field:`Day_of_week ~min_v:0 ~max_v:7 ~size:7
            ~normalize:(fun x -> if x = 7 then 0 else x)
            ~names:dow_names dow_t
        in
        Ok
          {
            raw;
            minutes;
            hours;
            doms;
            months;
            dows;
            hour_restricted = not (is_unrestricted_token hr_t);
            dom_restricted = not (is_unrestricted_token dom_t);
            dow_restricted = not (is_unrestricted_token dow_t);
          }
    | _ ->
        Error
          {
            raw;
            field = `Field_count;
            token = raw;
            reason =
              Printf.sprintf
                "expected exactly 5 whitespace-separated fields (got %d)"
                (List.length fields);
          }

  let parse_exn raw =
    match parse raw with
    | Ok t -> t
    | Error err -> invalid_arg (parse_error_to_string err)

  let every_minute = parse_exn "* * * * *"
  let every_five_minutes = parse_exn "*/5 * * * *"
  let every_fifteen_minutes = parse_exn "*/15 * * * *"
  let hourly_at_top = parse_exn "0 * * * *"
  let hourly ?(minute = 0) () = parse (Printf.sprintf "%d * * * *" minute)
  let daily_midnight = parse_exn "0 0 * * *"
  let daily_at ~hour ~minute = parse (Printf.sprintf "%d %d * * *" minute hour)

  let weekly_on ~weekday ~hour ~minute =
    parse (Printf.sprintf "%d %d * * %d" minute hour weekday)

  let format_field ~min_v ~max_v ?(restricted = false) bits =
    let vals = ref [] in
    for v = max_v downto min_v do
      if bits.(v) then vals := v :: !vals
    done;
    let total = max_v - min_v + 1 in
    let xs = !vals in
    if List.length xs = total then
      if restricted then Printf.sprintf "%d-%d" min_v max_v else "*"
    else
      let uniform_step () =
        match xs with
        | a :: b :: _ when a = min_v ->
            let step = b - a in
            if step < 2 then None
            else
              let expected = ref [] in
              let cur = ref min_v in
              while !cur <= max_v do
                expected := !cur :: !expected;
                cur := !cur + step
              done;
              if List.rev !expected = xs then Some step else None
        | _ -> None
      in
      match uniform_step () with
      | Some step -> Printf.sprintf "*/%d" step
      | None ->
          let rec group_runs acc = function
            | [] -> List.rev acc
            | x :: rest -> (
                match acc with
                | (lo, hi) :: tl when x = hi + 1 ->
                    group_runs ((lo, x) :: tl) rest
                | _ -> group_runs ((x, x) :: acc) rest)
          in
          group_runs [] xs
          |> List.map (fun (lo, hi) ->
              if lo = hi then string_of_int lo
              else if hi = lo + 1 then Printf.sprintf "%d,%d" lo hi
              else Printf.sprintf "%d-%d" lo hi)
          |> String.concat ","

  let to_canonical_string t =
    Printf.sprintf "%s %s %s %s %s"
      (format_field ~min_v:0 ~max_v:59 t.minutes)
      (format_field ~min_v:0 ~max_v:23 ~restricted:t.hour_restricted t.hours)
      (format_field ~min_v:1 ~max_v:31 ~restricted:t.dom_restricted t.doms)
      (format_field ~min_v:1 ~max_v:12 t.months)
      (format_field ~min_v:0 ~max_v:6 ~restricted:t.dow_restricted t.dows)

  let raw_source t = t.raw

  let minute_slot_epoch_s pt =
    let s = Int64.of_float (Float.floor (Ptime.to_float_s pt)) in
    let rem = Int64.rem s 60L in
    let rem = if Int64.compare rem 0L < 0 then Int64.add rem 60L else rem in
    Int64.sub s rem

  let ptime_of_epoch_s s =
    match Ptime.of_float_s (Int64.to_float s) with
    | Some pt -> pt
    | None -> Ptime.epoch

  let minute_slot pt = ptime_of_epoch_s (minute_slot_epoch_s pt)

  let day_of_week ~year ~month ~day =
    (* Sakamoto's algorithm: 0 = Sunday .. 6 = Saturday *)
    let offsets = [| 0; 3; 2; 5; 0; 3; 5; 1; 4; 6; 2; 4 |] in
    let y = if month < 3 then year - 1 else year in
    let dow =
      (y + (y / 4) - (y / 100) + (y / 400) + offsets.(month - 1) + day) mod 7
    in
    if dow < 0 then dow + 7 else dow

  let local_ymdhms_of_epoch ~tz utc_epoch_s =
    let pt = ptime_of_epoch_s utc_epoch_s in
    let (year, month, day), ((hour, minute, _), _) =
      Timezone.to_local_date_time tz pt
    in
    (year, month, day, hour, minute)

  let is_second_dst_occurrence ~tz utc_epoch_s =
    match tz with
    | Timezone.Utc | Timezone.Fixed_offset _ -> false
    | Timezone.Iana _ ->
        let off_now = Timezone.offset_seconds_at tz ~utc_epoch_s in
        let off_prev =
          Timezone.offset_seconds_at tz
            ~utc_epoch_s:(Int64.sub utc_epoch_s 3600L)
        in
        if off_prev > off_now then
          let shift = Int64.of_int (off_prev - off_now) in
          let earlier = Int64.sub utc_epoch_s shift in
          let y1, m1, d1, h1, min1 = local_ymdhms_of_epoch ~tz utc_epoch_s in
          let y0, m0, d0, h0, min0 = local_ymdhms_of_epoch ~tz earlier in
          y1 = y0 && m1 = m0 && d1 = d0 && h1 = h0 && min1 = min0
        else false

  let matches_day t ~dom ~dow =
    let dom_ok = dom >= 1 && dom <= 31 && t.doms.(dom) in
    let dow_ok = dow >= 0 && dow <= 6 && t.dows.(dow) in
    if t.dom_restricted && t.dow_restricted then dom_ok || dow_ok
    else dom_ok && dow_ok

  let is_due_epoch t ~tz slot_s =
    let year, month, day, hour, minute = local_ymdhms_of_epoch ~tz slot_s in
    let dow = day_of_week ~year ~month ~day in
    if not (month >= 1 && month <= 12 && t.months.(month)) then false
    else if not (matches_day t ~dom:day ~dow) then false
    else if not (hour >= 0 && hour <= 23 && t.hours.(hour)) then false
    else if not (minute >= 0 && minute <= 59 && t.minutes.(minute)) then false
    else if t.hour_restricted && is_second_dst_occurrence ~tz slot_s then false
    else true

  let is_due t ~tz ~now =
    let slot_s = minute_slot_epoch_s now in
    is_due_epoch t ~tz slot_s

  let max_search_minutes = 2_103_840

  let next_due_after t ~tz ~after =
    let start_s = Int64.add (minute_slot_epoch_s after) 60L in
    let end_s =
      Int64.add start_s (Int64.mul (Int64.of_int max_search_minutes) 60L)
    in
    let rec search cur_s =
      if Int64.compare cur_s end_s >= 0 then None
      else if is_due_epoch t ~tz cur_s then Some (ptime_of_epoch_s cur_s)
      else
        let year, month, day, hour, minute = local_ymdhms_of_epoch ~tz cur_s in
        let dow = day_of_week ~year ~month ~day in
        let step_s =
          if
            hour = 0 && minute = 0
            && ((not t.months.(month)) || not (matches_day t ~dom:day ~dow))
            && not
                 (Timezone.has_transition_between tz ~from_s:cur_s
                    ~to_s:(Int64.add cur_s 86_400L))
          then 86_400L
          else if
            minute = 0
            && (not t.hours.(hour))
            && not
                 (Timezone.has_transition_between tz ~from_s:cur_s
                    ~to_s:(Int64.add cur_s 3_600L))
          then 3_600L
          else 60L
        in
        search (Int64.add cur_s step_s)
    in
    search start_s

  let equal a b =
    a.minutes = b.minutes && a.hours = b.hours && a.doms = b.doms
    && a.months = b.months && a.dows = b.dows
    && a.hour_restricted = b.hour_restricted
    && a.dom_restricted = b.dom_restricted
    && a.dow_restricted = b.dow_restricted

  let pp fmt t = Format.pp_print_string fmt (to_canonical_string t)
end
