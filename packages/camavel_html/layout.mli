(** Reusable HTML5 document shell layouts with navigation, flash banners, and
    Vite or static stylesheet links. *)

(** {1 Types and operations} *)

type nav_link = { label : string; href_attr : Html.attr; active : bool }

type shell_props = {
  lang : string;
  title : string;
  stylesheets : string list;
  scripts_defer : string list;
  brand_title : string;
  brand_href : Html.attr;
  badge : string option;
  principal_email : string option;
  nav_links : nav_link list;
  flash_success : string option;
  flash_error : string option;
}

val document_shell : shell_props -> Html.node list -> string
