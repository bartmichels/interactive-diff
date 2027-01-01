val comparison_is_rendered : unit -> bool
val set_comparison_is_rendered : bool -> unit

val scroll_sync_is_enabled : unit -> bool
val set_scroll_sync_is_enabled : bool -> unit

val hovered_pane : unit -> Brr.El.t option
val hovered_pointer_y : unit -> float option
val remember_hovered_pane : Brr.El.t -> pointer_y:float -> unit
val forget_hovered_pane : Brr.El.t -> unit
val set_hovered_pointer_y : float -> unit

val follower_adjustment_deadline : unit -> float
val delay_follower_adjustment : milliseconds:float -> unit

val chrome_updates_are_suspended : unit -> bool
val set_chrome_updates_suspended : bool -> unit
