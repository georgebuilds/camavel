(** Five-field cron expression parser, next-run evaluator, and IANA timezone
    offset helpers. *)

(** {1 Modules and types} *)

module Timezone : sig
  type t = private
    | Utc
    | Fixed_offset of { name : string; offset_minutes : int }
    | Iana of {
        name : string;
        transitions : (int64 * int) array;
        default_offset_s : int;
      }

  val utc : t

  val fixed_offset_minutes : int -> (t, string) result
  (** Accepts offsets in [-840..840] minutes ([-14:00] through [+14:00]) and
      formats canonical ISO names such as ["+02:00"] or ["-06:00"]. *)

  val of_string : ?zoneinfo_dir:string -> string -> (t, string) result
  (** Parses ["UTC"] / ["Z"], fixed ISO offsets (["+HH:MM"], ["-HH:MM"]), or an
      IANA timezone identifier (validated free of ['..'], leading ['/'], and NUL
      bytes) loaded from [zoneinfo_dir] (default ["/usr/share/zoneinfo"]) via a
      pure RFC 8536 TZif v1/v2/v3 binary parser. *)

  val name : t -> string
  val offset_seconds_at : t -> utc_epoch_s:int64 -> int
  val to_local_date_time : t -> Ptime.t -> Ptime.date * Ptime.time
  val equal : t -> t -> bool
  val pp : Format.formatter -> t -> unit
end

module Cron : sig
  type field_kind =
    [ `Field_count | `Minute | `Hour | `Day_of_month | `Month | `Day_of_week ]

  type parse_error = {
    raw : string;
    field : field_kind;
    token : string;
    reason : string;
  }

  type t
  (** Parsed 5-field cron schedule:
      [<minute: 0..59> <hour: 0..23> <dom: 1..31> <month: 1..12> <dow: 0..7>],
      recording whether [day_of_month] and [day_of_week] were restricted
      (neither ["*"] nor ["*/1"]) so POSIX union-when-both-restricted vs.
      intersection semantics hold exactly. Both [0] and [7] map to Sunday ([0]).
  *)

  val parse : string -> (t, parse_error) result

  val parse_exn : string -> t
  (** Raises [Invalid_argument] with [parse_error_to_string] on invalid syntax.
  *)

  val every_minute : t
  val every_five_minutes : t
  val every_fifteen_minutes : t
  val hourly_at_top : t
  val hourly : ?minute:int -> unit -> (t, parse_error) result
  val daily_midnight : t
  val daily_at : hour:int -> minute:int -> (t, parse_error) result

  val weekly_on :
    weekday:int -> hour:int -> minute:int -> (t, parse_error) result

  val to_canonical_string : t -> string
  (** Deterministic normalized 5-field string (for example, ["*/5 * * * *"]). *)

  val raw_source : t -> string

  val minute_slot : Ptime.t -> Ptime.t
  (** Truncates [Ptime.t] down to the exact start of its UTC minute
      ([:00.000Z]). *)

  val is_due : t -> tz:Timezone.t -> now:Ptime.t -> bool
  (** Evaluates whether [minute_slot now] converted via [tz] satisfies [t].
      During spring-forward DST gaps, nonexistent local wall minutes do not
      arise from real UTC instants; during fall-back repeated hours, only the
      first occurrence (pre-transition offset) fires when a specific hour is
      targeted unless the expression repeats every hour (["*"]). *)

  val next_due_after : t -> tz:Timezone.t -> after:Ptime.t -> Ptime.t option
  (** Computes the earliest UTC minute slot strictly greater than
      [minute_slot after] within a 4-year horizon ([2_103_840] minutes, covering
      leap-year February 29 schedules). *)

  val equal : t -> t -> bool
  val pp : Format.formatter -> t -> unit
  val parse_error_to_string : parse_error -> string
  val pp_parse_error : Format.formatter -> parse_error -> unit
end
