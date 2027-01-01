val set_hidden : bool -> unit
val reveal : unit -> unit
val container_drives_reveal : Page_elements.t -> Brr.El.t -> bool
val sync_scroll_baselines : Page_elements.t -> unit
val update_reveal_from_scroll : Brr.El.t -> unit
val remember_scroll_top : Brr.El.t -> unit
