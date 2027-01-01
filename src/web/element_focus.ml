let target_class = Jstr.v "is-target"
let flash_duration_milliseconds = 2000

let scroll_within_container ~container ~element =
  let maximum_scroll = Dom_extras.scroll_height container -. Dom_extras.client_height container in
  if maximum_scroll <= 0. then ()
  else (
    let container_rectangle = Dom_extras.bounding_rectangle container in
    let element_rectangle = Dom_extras.bounding_rectangle element in
    let offset =
      element_rectangle.Dom_extras.top -. container_rectangle.Dom_extras.top
      -. ((Dom_extras.client_height container -. element_rectangle.Dom_extras.height) /. 2.)
    in
    let target =
      Float.max 0. (Float.min (Dom_extras.scroll_top container +. offset) maximum_scroll)
    in
    Dom_extras.scroll_to_top container ~top:target ~smooth:(Motion.scrolling_should_be_smooth ()))

let flash element =
  Brr.El.set_class target_class false element;
  Dom_extras.force_reflow element;
  Brr.El.set_class target_class true element;
  Dom_extras.set_timeout ~milliseconds:flash_duration_milliseconds (fun () ->
      Brr.El.set_class target_class false element)
