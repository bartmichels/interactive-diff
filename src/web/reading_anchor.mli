type t

val rendered_new_side_container : Page_elements.t -> Brr.El.t option
val capture : Page_elements.t -> t option
val restore : Page_elements.t -> t option -> unit
