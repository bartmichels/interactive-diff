val set_enabled : Page_elements.t -> bool -> unit
val refresh_indicator : Page_elements.t -> unit
val position_indicator : Page_elements.t -> unit
val build_pane_line_pairs : Page_elements.t -> unit

val follow_with_synchronised_scroll :
  Page_elements.t -> Brr.El.t -> animate_follower:bool -> unit
