(** Top-level full-stack Camavel facade re-exporting all core libraries
    alongside [Env], [Config], [Auth], [Validation], [Gate], [Storage], [Mail],
    [Cache], [Schedule], and [Telemetry]. *)

(** {1 Modules and types} *)

module Shared = Camavel_shared
module Db = Camavel_db
module Migrations = Camavel_migrations
module Http = Camavel_http
module Html = Camavel_html
module Inertia = Camavel_inertia
module Version = Version
module Application = Application
module Secret = Secret
module Crypto = Crypto
module Validation = Validation
module Form_request = Form_request
module Gate = Gate
module Telemetry = Telemetry
module Error_boundary = Error_boundary
module Health = Health
module Dotenv = Dotenv
module Config = Config
module Tls_pem_check = Tls_pem_check
module Config_check = Config_check
module Mail = Mail
module Mail_dev_inspector = Mail_dev_inspector
module Storage = Storage
module Cache = Cache
module Schedule_cron = Schedule_cron
module Schedule = Schedule
module Schedule_cli = Schedule_cli
module Shutdown = Shutdown
module Env = Env
module Dev = Dev
module Auth = Auth
module Uuid_v7 = Uuid_v7
module Worker_cli = Worker_cli
module Workflow = Workflow

val ensure_runtime_shims : unit -> unit
