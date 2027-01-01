let comparison_is_rendered_flag = ref false
let scroll_sync_is_enabled_flag = ref true
let hovered_pane_reference = ref None
let hovered_pointer_y_reference = ref None
let follower_adjustment_deadline_reference = ref 0.
let chrome_updates_suspended_flag = ref false

let comparison_is_rendered () = !comparison_is_rendered_flag
let set_comparison_is_rendered rendered = comparison_is_rendered_flag := rendered
let scroll_sync_is_enabled () = !scroll_sync_is_enabled_flag
let set_scroll_sync_is_enabled enabled = scroll_sync_is_enabled_flag := enabled
let hovered_pane () = !hovered_pane_reference
let hovered_pointer_y () = !hovered_pointer_y_reference

let remember_hovered_pane pane ~pointer_y =
  hovered_pane_reference := Some pane;
  hovered_pointer_y_reference := Some pointer_y

let forget_hovered_pane pane =
  match !hovered_pane_reference with
  | Some currently_hovered when Jv.strict_equal (Brr.El.to_jv currently_hovered) (Brr.El.to_jv pane)
    ->
    hovered_pane_reference := None;
    hovered_pointer_y_reference := None
  | _ -> ()

let set_hovered_pointer_y pointer_y = hovered_pointer_y_reference := Some pointer_y
let follower_adjustment_deadline () = !follower_adjustment_deadline_reference

let delay_follower_adjustment ~milliseconds =
  follower_adjustment_deadline_reference := Dom_extras.performance_now () +. milliseconds

let chrome_updates_are_suspended () = !chrome_updates_suspended_flag
let set_chrome_updates_suspended suspended = chrome_updates_suspended_flag := suspended
