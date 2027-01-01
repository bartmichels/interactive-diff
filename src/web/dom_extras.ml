open Brr

type rectangle = { top : float; bottom : float; left : float; width : float; height : float }

let element_object element = El.to_jv element

let set_scroll_top element value = Jv.Float.set (element_object element) "scrollTop" value

let scroll_to_top element ~top ~smooth =
  let behavior = if smooth then "smooth" else "auto" in
  let options = Jv.obj [| ("top", Jv.of_float top); ("behavior", Jv.of_string behavior) |] in
  ignore (Jv.call (element_object element) "scrollTo" [| options |])

let set_inner_html element markup =
  Jv.set (element_object element) "innerHTML" (Jv.of_string markup)

let closest element selector =
  Jv.to_option El.of_jv (Jv.call (element_object element) "closest" [| Jv.of_string selector |])

let dataset element = Jv.get (element_object element) "dataset"
let data_attribute element name = Jv.find_map Jv.to_string (dataset element) name

let set_data_attribute element name value =
  Jv.set (dataset element) name (Jv.of_string value)

let remove_data_attribute element name = Jv.delete (dataset element) name

let document_position_following = 0x04

let comes_before reference element =
  let relation =
    Jv.to_int
      (Jv.call (element_object reference) "compareDocumentPosition" [| element_object element |])
  in
  relation land document_position_following <> 0

let is_rendered element = Option.is_some (El.offset_parent element)

let rectangle_of_object rectangle_object =
  {
    top = Jv.Float.get rectangle_object "top";
    bottom = Jv.Float.get rectangle_object "bottom";
    left = Jv.Float.get rectangle_object "left";
    width = Jv.Float.get rectangle_object "width";
    height = Jv.Float.get rectangle_object "height";
  }

let bounding_rectangle element =
  rectangle_of_object (Jv.call (element_object element) "getBoundingClientRect" [||])

let range_rectangle range =
  rectangle_of_object (Jv.call (Range.to_jv range) "getBoundingClientRect" [||])

let float_of_css_length text =
  let text_length = String.length text in
  let rec numeric_prefix_end index =
    if index >= text_length then index
    else
      match text.[index] with
      | '0' .. '9' | '.' | '-' | '+' -> numeric_prefix_end (index + 1)
      | _ -> index
  in
  match float_of_string_opt (String.sub text 0 (numeric_prefix_end 0)) with
  | Some value -> value
  | None -> 0.

let computed_padding_top element =
  let style = Jv.call Jv.global "getComputedStyle" [| element_object element |] in
  float_of_css_length (Jstr.to_string (Jv.Jstr.get style "paddingTop"))

let matches_media_query query =
  let result = Jv.call Jv.global "matchMedia" [| Jv.of_string query |] in
  Jv.Bool.get result "matches"

let request_animation_frame callback =
  ignore (Jv.call Jv.global "requestAnimationFrame" [| Jv.callback ~arity:1 (fun _ -> callback ()) |])

let set_timeout ~milliseconds callback =
  ignore
    (Jv.call Jv.global "setTimeout"
       [| Jv.callback ~arity:1 (fun _ -> callback ()); Jv.of_int milliseconds |])

let performance_now () = Jv.to_float (Jv.call (Jv.get Jv.global "performance") "now" [||])
let window_inner_height () = Jv.Float.get Jv.global "innerHeight"
let force_reflow element = ignore (Jv.Int.get (element_object element) "offsetWidth")

let location_hash () =
  let hash = Jv.Jstr.get (Jv.get Jv.global "location") "hash" in
  let text = Jstr.to_string hash in
  if String.length text > 0 && Char.equal text.[0] '#' then
    String.sub text 1 (String.length text - 1)
  else text

let replace_location_hash parameters =
  let history = Jv.get Jv.global "history" in
  ignore
    (Jv.call history "replaceState"
       [| Jv.null; Jv.of_string ""; Jv.of_string ("#" ^ parameters) |])

let clone_template_content template =
  let content = Jv.get (element_object template) "content" in
  let first = Jv.get content "firstElementChild" in
  El.of_jv (Jv.call first "cloneNode" [| Jv.true' |])

let caret_at_point ~x ~y =
  let document_object = Document.to_jv G.document in
  let from_range () =
    match Jv.find document_object "caretRangeFromPoint" with
    | None -> None
    | Some _ ->
      Jv.to_option
        (fun range ->
          (El.of_jv (Jv.get range "startContainer"), Jv.Int.get range "startOffset"))
        (Jv.call document_object "caretRangeFromPoint" [| Jv.of_float x; Jv.of_float y |])
  in
  let from_position () =
    match Jv.find document_object "caretPositionFromPoint" with
    | None -> None
    | Some _ ->
      Jv.to_option
        (fun position -> (El.of_jv (Jv.get position "offsetNode"), Jv.Int.get position "offset"))
        (Jv.call document_object "caretPositionFromPoint" [| Jv.of_float x; Jv.of_float y |])
  in
  match from_range () with Some caret -> Some caret | None -> from_position ()

let text_node_length node = Jstr.length (El.txt_text node)

let contains ancestor element =
  Jv.to_bool (Jv.call (element_object ancestor) "contains" [| element_object element |])

let scroll_top element = Jv.Float.get (element_object element) "scrollTop"
let scroll_height element = Jv.Float.get (element_object element) "scrollHeight"
let client_height element = Jv.Float.get (element_object element) "clientHeight"
let offset_height element = Jv.Float.get (element_object element) "offsetHeight"

let first_element_child element =
  Jv.to_option El.of_jv (Jv.get (element_object element) "firstElementChild")

let first_child_node element = Option.map El.of_jv (Jv.find (element_object element) "firstChild")

let next_sibling_node node = Option.map El.of_jv (Jv.find (element_object node) "nextSibling")

let event_target_element event = El.of_jv (Ev.target_to_jv (Ev.target event))

let event_related_target_element event =
  Jv.to_option El.of_jv (Jv.get (Ev.to_jv event) "relatedTarget")

let first_dropped_file event =
  match Jv.find (Ev.to_jv event) "dataTransfer" with
  | None -> None
  | Some data_transfer -> (
    match Jv.find data_transfer "files" with
    | None -> None
    | Some files -> Jv.to_option File.of_jv (Jv.call files "item" [| Jv.of_int 0 |]))

let all_by_selector ~root selector =
  List.rev (El.fold_find_by_selector ~root (fun element found -> element :: found) selector [])

let select_value element = Jstr.to_string (El.prop El.Prop.value element)
let set_select_value element value = El.set_prop El.Prop.value (Jstr.v value) element

let select_option_values element =
  let options = Jv.get (element_object element) "options" in
  let count = Jv.Int.get options "length" in
  List.init count (fun index ->
      Jstr.to_string (Jv.Jstr.get (Jv.call options "item" [| Jv.of_int index |]) "value"))

let event_client_x event = Jv.Float.get (Ev.to_jv event) "clientX"
let event_client_y event = Jv.Float.get (Ev.to_jv event) "clientY"

let locale_number value =
  Jstr.to_string (Jv.to_jstr (Jv.call (Jv.of_int value) "toLocaleString" [||]))

let set_text_content element text = El.set_children element [ El.txt' text ]
let remove_attribute element name = El.set_at (Jstr.v name) None element
