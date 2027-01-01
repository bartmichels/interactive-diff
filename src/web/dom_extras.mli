type rectangle = { top : float; bottom : float; left : float; width : float; height : float }

val set_scroll_top : Brr.El.t -> float -> unit
val scroll_to_top : Brr.El.t -> top:float -> smooth:bool -> unit
val set_inner_html : Brr.El.t -> string -> unit
val closest : Brr.El.t -> string -> Brr.El.t option
val data_attribute : Brr.El.t -> string -> string option
val set_data_attribute : Brr.El.t -> string -> string -> unit
val remove_data_attribute : Brr.El.t -> string -> unit
val comes_before : Brr.El.t -> Brr.El.t -> bool
val is_rendered : Brr.El.t -> bool
val bounding_rectangle : Brr.El.t -> rectangle
val range_rectangle : Brr.Range.t -> rectangle
val computed_padding_top : Brr.El.t -> float
val matches_media_query : string -> bool
val request_animation_frame : (unit -> unit) -> unit
val set_timeout : milliseconds:int -> (unit -> unit) -> unit
val performance_now : unit -> float
val window_inner_height : unit -> float
val force_reflow : Brr.El.t -> unit
val location_hash : unit -> string
val replace_location_hash : string -> unit
val clone_template_content : Brr.El.t -> Brr.El.t
val caret_at_point : x:float -> y:float -> (Brr.El.t * int) option
val text_node_length : Brr.El.t -> int
val contains : Brr.El.t -> Brr.El.t -> bool

val scroll_top : Brr.El.t -> float
val scroll_height : Brr.El.t -> float
val client_height : Brr.El.t -> float
val offset_height : Brr.El.t -> float
val first_element_child : Brr.El.t -> Brr.El.t option
val first_child_node : Brr.El.t -> Brr.El.t option
val next_sibling_node : Brr.El.t -> Brr.El.t option
val event_target_element : 'a Brr.Ev.t -> Brr.El.t
val event_related_target_element : 'a Brr.Ev.t -> Brr.El.t option
val first_dropped_file : 'a Brr.Ev.t -> Brr.File.t option
val all_by_selector : root:Brr.El.t -> Jstr.t -> Brr.El.t list
val select_value : Brr.El.t -> string
val set_select_value : Brr.El.t -> string -> unit
val select_option_values : Brr.El.t -> string list

val event_client_x : 'a Brr.Ev.t -> float
val event_client_y : 'a Brr.Ev.t -> float
val locale_number : int -> string
val set_text_content : Brr.El.t -> string -> unit
val remove_attribute : Brr.El.t -> string -> unit
