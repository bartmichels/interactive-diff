type browser
type page
type rectangle = { left : float; top : float; width : float; height : float }
type 'a attempt = ('a, string) Fut.result

val launch_chromium : unit -> browser attempt
val close_browser : browser -> unit attempt
val open_page : browser -> width:int -> height:int -> page attempt
val close_page : page -> unit attempt
val reported_page_errors : page -> string list
val go_to : page -> url:string -> unit attempt
val reload : page -> unit attempt
val resize : page -> width:int -> height:int -> unit attempt
val pause : page -> milliseconds:int -> unit attempt
val wait_until : page -> condition:string -> timeout_milliseconds:int -> unit attempt

val choose_file :
  page -> selector:string -> name:string -> media_type:string -> contents:string -> unit attempt

val click : page -> selector:string -> unit attempt
val hover : page -> selector:string -> unit attempt
val select_option : page -> selector:string -> value:string -> unit attempt
val move_pointer : page -> x:float -> y:float -> unit attempt
val count : page -> selector:string -> int attempt
val inner_text : page -> selector:string -> string attempt
val attribute : page -> selector:string -> name:string -> string option attempt
val bounding_box : page -> selector:string -> rectangle option attempt
val evaluate_float : page -> string -> float attempt
val evaluate_string : page -> string -> string attempt
val evaluate_boolean : page -> string -> bool attempt
val evaluate_unit : page -> string -> unit attempt
