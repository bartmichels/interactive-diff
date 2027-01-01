val segmented_value : string -> string option
val current_view_is_split : unit -> bool
val read_diff_settings : Page_elements.t -> Diff_engine.Diff_settings.t
val select_segment : group:Brr.El.t -> segment:Brr.El.t -> unit
val set_segmented_value : group_id:string -> value:string -> bool
val apply_dim_unchanged : unit -> unit
val apply_split_view_class : unit -> unit
val segment_under : Brr.El.t -> Brr.El.t option
val is_selected : Brr.El.t -> bool
