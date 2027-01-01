let url_state_fields =
  [
    ("view", "settingView");
    ("scope", "settingScope");
    ("unchanged", "settingUnchanged");
    ("detail", "settingDetail");
  ]

let write elements =
  let sensitivity = (elements : Page_elements.t).sensitivity in

  let state_parameter_pairs = List.map (fun (key, group_id) ->
    let value = match Settings_controls.segmented_value group_id with
      | Some segmented_value -> segmented_value
      | None -> "null"
    in
    (Jstr.v key, Jstr.v value)
  ) url_state_fields in

  let scroll_sync_value = if Ui_state.scroll_sync_is_enabled () then "on" else "off" in
  let state_with_sync = state_parameter_pairs @ [(Jstr.v "sync", Jstr.v scroll_sync_value)] in

  let sensitivity_value = Dom_extras.select_value sensitivity in
  let all_parameters = state_with_sync @ [(Jstr.v "min", Jstr.v sensitivity_value)] in

  let parameters = Brr.Uri.Params.of_assoc all_parameters in
  let hash_string = Jstr.to_string (Brr.Uri.Params.to_jstr parameters) in
  Dom_extras.replace_location_hash hash_string

let apply elements ~refresh_scroll_sync_indicator =
  let sensitivity = (elements : Page_elements.t).sensitivity in
  let hash = Dom_extras.location_hash () in
  let parameters = Brr.Uri.Params.of_jstr (Jstr.v hash) in

  let apply_url_field (key, group_id) =
    match Brr.Uri.Params.find (Jstr.v key) parameters with
    | None -> ()
    | Some value ->
        match Brr.Document.find_el_by_id Brr.G.document (Jstr.v group_id) with
        | None -> ()
        | Some group ->
            let selector = Jstr.concat [
              Jstr.v ".segment[data-value=\"";
              value;
              Jstr.v "\"]"
            ] in
            (match Brr.El.find_first_by_selector ~root:group selector with
            | None -> ()
            | Some segment -> Settings_controls.select_segment ~group ~segment)
  in

  List.iter apply_url_field url_state_fields;

  Settings_controls.apply_split_view_class ();

  let scroll_sync_enabled = match Brr.Uri.Params.find (Jstr.v "sync") parameters with
    | None -> true
    | Some sync_value -> Jstr.to_string sync_value <> "off"
  in
  Ui_state.set_scroll_sync_is_enabled scroll_sync_enabled;

  refresh_scroll_sync_indicator ();

  (match Brr.Uri.Params.find (Jstr.v "min") parameters with
  | None -> ()
  | Some minimum ->
      let minimum_string = Jstr.to_string minimum in
      let available_values = Dom_extras.select_option_values sensitivity in
      if List.exists (String.equal minimum_string) available_values then
        Dom_extras.set_select_value sensitivity minimum_string);

  Settings_controls.apply_dim_unchanged ()
