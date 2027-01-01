let minimum_sync_line_similarity = 0.5
let follower_adjustment_grace_milliseconds = 150.
let ignored_follower_adjustment_pixels = 2.

type line_pair = { new_offset : float; old_offset : float }
type index_pair = { new_index : int; old_index : int }

let pane_line_pairs : line_pair array ref = ref [||]
let pane_line_pairs_are_current = ref false

let line_top_within_pane pane (line : Text_positions.sync_line) =
  let start_position = line.start_position in
  let end_position = line.end_position in
  let range = Brr.Range.create () in
  Brr.Range.set_start range start_position.Text_positions.node
    start_position.Text_positions.offset;
  let end_node = end_position.Text_positions.node in
  let end_offset =
    Int.min (end_position.Text_positions.offset + 1) (Dom_extras.text_node_length end_node)
  in
  Brr.Range.set_end range end_node end_offset;
  let line_rectangle = Dom_extras.range_rectangle range in
  let pane_top =
    (Dom_extras.bounding_rectangle pane).Dom_extras.top -. Dom_extras.scroll_top pane
  in
  Javascript_math.round (line_rectangle.Dom_extras.top -. pane_top)

let longest_increasing_subsequence values =
  let value_count = Array.length values in
  let previous_in_chain = Array.make value_count (-1) in
  let smallest_tail_index = Dynarray.create () in
  for index = 0 to value_count - 1 do
    let low = ref 0 in
    let high = ref (Dynarray.length smallest_tail_index) in
    while !low < !high do
      let middle = (!low + !high) / 2 in
      if values.(Dynarray.get smallest_tail_index middle) < values.(index) then low := middle + 1
      else high := middle
    done;
    if !low > 0 then previous_in_chain.(index) <- Dynarray.get smallest_tail_index (!low - 1);
    if !low = Dynarray.length smallest_tail_index then
      Dynarray.add_last smallest_tail_index index
    else Dynarray.set smallest_tail_index !low index
  done;
  let chain = Dynarray.create () in
  let cursor =
    ref
      (if Dynarray.is_empty smallest_tail_index then -1
       else Dynarray.get smallest_tail_index (Dynarray.length smallest_tail_index - 1))
  in
  while !cursor <> -1 do
    Dynarray.add_last chain !cursor;
    cursor := previous_in_chain.(!cursor)
  done;
  List.rev (Dynarray.to_list chain)

let duplicated_text_marker = -1

let text_of (line : Text_positions.sync_line) = Jstr.to_string line.text

let unique_line_index_by_text lines =
  let index_by_text = Hashtbl.create (Array.length lines * 2) in
  Array.iteri
    (fun index line ->
      let key = text_of line in
      match Hashtbl.find_opt index_by_text key with
      | None -> Hashtbl.replace index_by_text key index
      | Some _ -> Hashtbl.replace index_by_text key duplicated_text_marker)
    lines;
  index_by_text

let match_edited_lines ~new_lines ~old_lines ~new_start ~new_end ~old_start ~old_end ~collected =
  let old_cursor = ref old_start in
  for new_index = new_start to new_end - 1 do
    let best_index = ref (-1) in
    let best_score = ref minimum_sync_line_similarity in
    for old_index = !old_cursor to old_end - 1 do
      let score =
        Text_similarity.word_overlap_ratio (text_of new_lines.(new_index))
          (text_of old_lines.(old_index))
      in
      if score > !best_score then (
        best_score := score;
        best_index := old_index)
    done;
    if !best_index <> -1 then (
      Dynarray.add_last collected { new_index; old_index = !best_index };
      old_cursor := !best_index + 1)
  done

let match_lines_in_order ~new_lines ~old_lines =
  let unique_old = unique_line_index_by_text old_lines in
  let unique_new = unique_line_index_by_text new_lines in
  let identical = Dynarray.create () in
  Array.iteri
    (fun new_index line ->
      let key = text_of line in
      if Hashtbl.find_opt unique_new key = Some new_index then
        match Hashtbl.find_opt unique_old key with
        | None -> ()
        | Some old_index ->
          if old_index <> duplicated_text_marker then
            Dynarray.add_last identical { new_index; old_index })
    new_lines;
  let identical = Dynarray.to_array identical in
  let ordered =
    List.map
      (fun position -> identical.(position))
      (longest_increasing_subsequence (Array.map (fun pair -> pair.old_index) identical))
  in
  let pairs = Dynarray.create () in
  let previous_new_index = ref (-1) in
  let previous_old_index = ref (-1) in
  let beyond_last_line =
    { new_index = Array.length new_lines; old_index = Array.length old_lines }
  in
  List.iter
    (fun anchor ->
      match_edited_lines ~new_lines ~old_lines
        ~new_start:(!previous_new_index + 1)
        ~new_end:anchor.new_index
        ~old_start:(!previous_old_index + 1)
        ~old_end:anchor.old_index ~collected:pairs;
      if anchor.new_index < Array.length new_lines then Dynarray.add_last pairs anchor;
      previous_new_index := anchor.new_index;
      previous_old_index := anchor.old_index)
    (ordered @ [ beyond_last_line ]);
  Dynarray.to_list pairs

let build_pane_line_pairs (elements : Page_elements.t) =
  pane_line_pairs := [||];
  pane_line_pairs_are_current := false;
  let new_pane = elements.pane_new in
  let old_pane = elements.pane_old in
  if
    Option.is_none (Dom_extras.first_element_child new_pane)
    || Option.is_none (Dom_extras.first_element_child old_pane)
  then ()
  else if not (Dom_extras.is_rendered new_pane) then ()
  else (
    pane_line_pairs_are_current := true;
    let new_lines = Array.of_list (Text_positions.collect_sync_lines ~root:new_pane) in
    let old_lines = Array.of_list (Text_positions.collect_sync_lines ~root:old_pane) in
    pane_line_pairs :=
      Array.of_list
        (List.map
           (fun pair ->
             {
               new_offset = line_top_within_pane new_pane new_lines.(pair.new_index);
               old_offset = line_top_within_pane old_pane old_lines.(pair.old_index);
             })
           (match_lines_in_order ~new_lines ~old_lines)))

let ensure_pane_line_pairs elements =
  if Array.length !pane_line_pairs > 0 || !pane_line_pairs_are_current then ()
  else build_pane_line_pairs elements

let anchor_pair_nearest_offset ~source_offset_of ~focus_offset =
  let pairs = !pane_line_pairs in
  if Array.length pairs = 0 then None
  else (
    let low = ref 0 in
    let high = ref (Array.length pairs) in
    while !low < !high do
      let middle = (!low + !high) / 2 in
      if source_offset_of pairs.(middle) < focus_offset then low := middle + 1
      else high := middle
    done;
    let first_below_focus = if !low < Array.length pairs then Some pairs.(!low) else None in
    let last_above_focus = if !low > 0 then Some pairs.(!low - 1) else None in
    match (first_below_focus, last_above_focus) with
    | None, _ -> last_above_focus
    | _, None -> first_below_focus
    | Some below_focus, Some above_focus ->
      if
        focus_offset -. source_offset_of above_focus
        <= source_offset_of below_focus -. focus_offset
      then Some above_focus
      else Some below_focus)

let focus_offset_within_pane pane =
  let pane_scroll_top = Dom_extras.scroll_top pane in
  match Ui_state.hovered_pointer_y () with
  | None -> pane_scroll_top
  | Some pointer_y ->
    let offset_within_content =
      pointer_y -. (Dom_extras.bounding_rectangle pane).Dom_extras.top +. pane_scroll_top
    in
    Float.max pane_scroll_top
      (Float.min offset_within_content (pane_scroll_top +. Dom_extras.client_height pane))

let follow_with_synchronised_scroll (elements : Page_elements.t) source_pane ~animate_follower =
  ensure_pane_line_pairs elements;
  let source_is_the_old_pane =
    Jv.strict_equal (Brr.El.to_jv source_pane) (Brr.El.to_jv elements.pane_old)
  in
  let target_pane = if source_is_the_old_pane then elements.pane_new else elements.pane_old in
  let source_offset_of pair =
    if source_is_the_old_pane then pair.old_offset else pair.new_offset
  in
  let target_offset_of pair =
    if source_is_the_old_pane then pair.new_offset else pair.old_offset
  in
  let source_scroll_top = Dom_extras.scroll_top source_pane in
  let desired =
    match
      anchor_pair_nearest_offset ~source_offset_of
        ~focus_offset:(focus_offset_within_pane source_pane)
    with
    | None -> 0.
    | Some anchor -> target_offset_of anchor -. (source_offset_of anchor -. source_scroll_top)
  in
  let maximum_scroll =
    Dom_extras.scroll_height target_pane -. Dom_extras.client_height target_pane
  in
  let clamped = Float.max 0. (Float.min (Javascript_math.round desired) maximum_scroll) in
  if Float.abs (clamped -. Dom_extras.scroll_top target_pane) < ignored_follower_adjustment_pixels
  then ()
  else (
    Ui_state.delay_follower_adjustment ~milliseconds:follower_adjustment_grace_milliseconds;
    if animate_follower then
      Dom_extras.scroll_to_top target_pane ~top:clamped
        ~smooth:(Motion.scrolling_should_be_smooth ())
    else Dom_extras.set_scroll_top target_pane clamped)

let position_indicator (elements : Page_elements.t) =
  if Brr.El.class' (Jstr.v "is-hidden") elements.panes then ()
  else (
    let panes_rectangle = Dom_extras.bounding_rectangle elements.panes in
    let visible_top = Float.max panes_rectangle.Dom_extras.top 0. in
    let visible_bottom =
      Float.min panes_rectangle.Dom_extras.bottom (Dom_extras.window_inner_height ())
    in
    if visible_bottom <= visible_top then ()
    else (
      let centre_within_panes =
        ((visible_top +. visible_bottom) /. 2.) -. panes_rectangle.Dom_extras.top
      in
      let indicator_top =
        Javascript_math.round
          (centre_within_panes -. (Dom_extras.offset_height elements.pane_link /. 2.))
      in
      Brr.El.set_inline_style Brr.El.Style.top
        (Jstr.v (string_of_int (int_of_float indicator_top) ^ "px"))
        elements.pane_link))

let refresh_indicator (elements : Page_elements.t) =
  let linked = Ui_state.scroll_sync_is_enabled () in
  Brr.El.set_class (Jstr.v "is-linked") linked elements.pane_link;
  Brr.El.set_at (Jstr.v "aria-pressed") (Some (Jstr.v (Bool.to_string linked))) elements.pane_link;
  Brr.El.set_at (Jstr.v "title")
    (Some (Jstr.v (if linked then "Scroll sync on" else "Scroll sync off")))
    elements.pane_link

let set_enabled elements enabled =
  if Bool.equal (Ui_state.scroll_sync_is_enabled ()) enabled then ()
  else (
    Ui_state.set_scroll_sync_is_enabled enabled;
    refresh_indicator elements;
    Url_state.write elements)
