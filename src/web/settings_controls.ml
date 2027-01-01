let segmented_value group_id =
  let selector = Jstr.v ("#" ^ group_id ^ " .segment.is-selected") in
  match Brr.El.find_first_by_selector selector with
  | None -> None
  | Some element -> Dom_extras.data_attribute element "value"

let current_view_is_split () =
  segmented_value "settingView" = Some "split"

let read_diff_settings elements =
  let detail_level =
    match segmented_value "settingDetail" with
    | Some "character" -> Diff_engine.Diff_settings.Character
    | _ -> Diff_engine.Diff_settings.Word
  in
  let scope =
    match segmented_value "settingScope" with
    | Some "full" -> Diff_engine.Diff_settings.Whole_document
    | _ -> Diff_engine.Diff_settings.Changed_sections
  in
  let sensitivity_value = Dom_extras.select_value (elements : Page_elements.t).sensitivity in
  let block_minimum_length =
    Option.value (int_of_string_opt sensitivity_value) ~default:0
  in
  Diff_engine.Diff_settings.create ~detail_level ~scope ~block_minimum_length

let select_segment ~group ~segment =
  let all_segments = Dom_extras.all_by_selector ~root:group (Jstr.v ".segment") in
  List.iter (fun segment_option ->
    let is_target_segment = Jv.strict_equal (Brr.El.to_jv segment_option) (Brr.El.to_jv segment) in
    Brr.El.set_class (Jstr.v "is-selected") is_target_segment segment_option;
    let aria_checked_value = Jstr.v (Bool.to_string is_target_segment) in
    Brr.El.set_at (Jstr.v "aria-checked") (Some aria_checked_value) segment_option
  ) all_segments

let set_segmented_value ~group_id ~value =
  match Brr.Document.find_el_by_id Brr.G.document (Jstr.v group_id) with
  | None -> false
  | Some group ->
    let selector = Jstr.v (".segment[data-value=\"" ^ value ^ "\"]") in
    match Brr.El.find_first_by_selector ~root:group selector with
    | None -> false
    | Some segment ->
      if Brr.El.class' (Jstr.v "is-selected") segment then
        false
      else (
        select_segment ~group ~segment;
        true
      )

let apply_dim_unchanged () =
  let should_dim = segmented_value "settingUnchanged" = Some "dim" in
  Brr.El.set_class (Jstr.v "dim-unchanged") should_dim (Brr.Document.body Brr.G.document)

let apply_split_view_class () =
  Brr.El.set_class (Jstr.v "split-view") (current_view_is_split ()) (Brr.Document.body Brr.G.document)

let segment_under element =
  Dom_extras.closest element ".segment"

let is_selected element =
  Brr.El.class' (Jstr.v "is-selected") element
