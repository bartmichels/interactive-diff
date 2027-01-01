open Brr

type loaded_document = { name : string; text : string; word_count : int }
type picker_appearance = Awaiting_file | Failed | Holding_file

let empty_picker_label = "Select or drop a file"
let resume_chrome_updates_delay_milliseconds = 120
let next_paint_timeout_milliseconds = 150

let old_document : loaded_document option ref = ref None
let new_document : loaded_document option ref = ref None

let document_for = function
  | Page_elements.Old_version -> !old_document
  | Page_elements.New_version -> !new_document

let set_document role value =
  match role with
  | Page_elements.Old_version -> old_document := value
  | Page_elements.New_version -> new_document := value

let documents_are_complete () =
  Option.is_some !old_document && Option.is_some !new_document

let count_words text = Text_similarity.word_count text

let label_picker elements role text appearance =
  let picker = Page_elements.picker elements role in
  Dom_extras.set_text_content picker.Page_elements.name_label text;
  El.set_class (Jstr.v "is-empty")
    (match appearance with Awaiting_file -> true | _ -> false)
    picker.Page_elements.name_label;
  El.set_class (Jstr.v "is-error")
    (match appearance with Failed -> true | _ -> false)
    picker.Page_elements.name_label;
  El.set_class (Jstr.v "has-file")
    (match appearance with Holding_file -> true | _ -> false)
    picker.Page_elements.names_half

let describe_picker elements role =
  match document_for role with
  | None -> label_picker elements role empty_picker_label Awaiting_file
  | Some entry -> label_picker elements role entry.name Holding_file

let active_containers (elements : Page_elements.t) =
  if Settings_controls.current_view_is_split () then [ elements.pane_old; elements.pane_new ]
  else [ elements.diff_output ]

let build_busy_indicator (elements : Page_elements.t) message ~failed =
  let indicator = Dom_extras.clone_template_content elements.busy_template in
  El.set_class (Jstr.v "is-error") failed indicator;
  (match El.find_first_by_selector ~root:indicator (Jstr.v ".busy-text") with
  | None -> ()
  | Some text_element -> Dom_extras.set_text_content text_element message);
  indicator

let fill_active_containers_with elements build_content =
  List.iter (fun container -> El.set_children container [ build_content () ]) (active_containers elements)

let show_busy_indicator (elements : Page_elements.t) message =
  let split_view = Settings_controls.current_view_is_split () in
  El.set_class (Jstr.v "split-view") split_view (Document.body G.document);
  El.set_class (Jstr.v "is-hidden") (not split_view) elements.panes;
  El.set_class (Jstr.v "is-hidden") split_view elements.unified;
  El.set_class (Jstr.v "is-picking") true elements.panes;
  El.set_class (Jstr.v "is-picking") false elements.diff_output;
  fill_active_containers_with elements (fun () -> build_busy_indicator elements message ~failed:false)

let set_busy_message message =
  List.iter
    (fun text_element -> Dom_extras.set_text_content text_element message)
    (El.fold_find_by_selector (fun element found -> element :: found) (Jstr.v ".busy-text") [])

let show_error (elements : Page_elements.t) message =
  El.set_class (Jstr.v "is-picking") false elements.diff_output;
  fill_active_containers_with elements (fun () -> build_busy_indicator elements message ~failed:true)

let next_paint () =
  let future, settle = Fut.create () in
  let already_settled = ref false in
  let finish () =
    if not !already_settled then (
      already_settled := true;
      settle ())
  in
  Dom_extras.request_animation_frame (fun () -> Dom_extras.request_animation_frame finish);
  Dom_extras.set_timeout ~milliseconds:next_paint_timeout_milliseconds finish;
  future

let build_picker_placeholder (elements : Page_elements.t) role text =
  let placeholder = Dom_extras.clone_template_content elements.placeholder_template in
  let input = (Page_elements.picker elements role).Page_elements.input in
  (match El.at (Jstr.v "id") input with
  | None -> ()
  | Some input_id -> El.set_at (Jstr.v "for") (Some input_id) placeholder);
  (match El.find_first_by_selector ~root:placeholder (Jstr.v ".pane-placeholder-text") with
  | None -> ()
  | Some text_element -> Dom_extras.set_text_content text_element text);
  placeholder

let build_unchanged_document text =
  let fragment = El.div [] in
  El.set_class (Jstr.v "wikEdDiffFragment") true fragment;
  Dom_extras.set_text_content fragment text;
  fragment

let show_picker_state (elements : Page_elements.t) =
  Ui_state.set_comparison_is_rendered false;
  Chrome.reveal ();
  let split_view = Settings_controls.current_view_is_split () in
  El.set_class (Jstr.v "split-view") split_view (Document.body G.document);
  El.set_class (Jstr.v "is-hidden") (not split_view) elements.panes;
  El.set_class (Jstr.v "is-picking") true elements.panes;
  El.set_class (Jstr.v "is-hidden") split_view elements.unified;
  if not split_view then (
    El.set_children elements.pane_old [];
    El.set_children elements.pane_new [];
    El.set_class (Jstr.v "is-picking") true elements.diff_output;
    let pickers = El.div [] in
    El.set_class (Jstr.v "unified-pickers") true pickers;
    List.iter
      (fun role ->
        let text =
          match document_for role with None -> empty_picker_label | Some entry -> entry.name
        in
        El.append_children pickers [ build_picker_placeholder elements role text ])
      Page_elements.both_roles;
    El.set_children elements.diff_output [ pickers ])
  else (
    El.set_children elements.diff_output [];
    List.iter
      (fun role ->
        let pane = Page_elements.pane_of_role elements role in
        match document_for role with
        | None -> El.set_children pane [ build_picker_placeholder elements role empty_picker_label ]
        | Some entry -> El.set_children pane [ build_unchanged_document entry.text ])
      Page_elements.both_roles)

let remove_inline_handlers container =
  List.iter
    (fun element -> Dom_extras.remove_attribute element "onmouseover")
    (Dom_extras.all_by_selector ~root:container (Jstr.v "[onmouseover]"))

let members_of_move elements position =
  let selector = Jstr.v ("[data-move=\"" ^ position ^ "\"]") in
  List.concat_map
    (fun container -> Dom_extras.all_by_selector ~root:container selector)
    (active_containers elements)

let set_move_active elements position ~active =
  List.iter
    (fun member -> El.set_class (Jstr.v "is-active") active member)
    (members_of_move elements position)

let wire_move_hovering elements container =
  List.iter
    (fun member ->
      match Dom_extras.data_attribute member "move" with
      | None -> ()
      | Some position ->
        let activate _ = set_move_active elements position ~active:true in
        let deactivate _ = set_move_active elements position ~active:false in
        let target = El.as_target member in
        ignore (Ev.listen Ev.mouseenter activate target);
        ignore (Ev.listen Ev.mouseleave deactivate target);
        ignore (Ev.listen Ev.focus activate target);
        ignore (Ev.listen Ev.blur deactivate target))
    (Dom_extras.all_by_selector ~root:container (Jstr.v "[data-move-role]"))

let render_split_comparison (elements : Page_elements.t) ~old_entry ~new_entry ~markup
    ~reverse_markup ~block_minimum_length =
  El.set_children elements.diff_output [];
  El.set_class (Jstr.v "is-hidden") true elements.unified;
  (match (markup, reverse_markup) with
  | None, _ | _, None ->
    El.set_children elements.pane_old [ build_unchanged_document old_entry.text ];
    El.set_children elements.pane_new [ build_unchanged_document new_entry.text ]
  | Some forward_markup, Some backward_markup ->
    Dom_extras.set_inner_html elements.pane_new forward_markup;
    Dom_extras.set_inner_html elements.pane_old backward_markup;
    remove_inline_handlers elements.pane_new;
    remove_inline_handlers elements.pane_old;
    let move_entries =
      Move_annotation.annotate ~root:elements.pane_new ~minimum_words:block_minimum_length
    in
    Move_annotation.annotate_counterparts ~root:elements.pane_old
      ~minimum_words:block_minimum_length ~canonical:move_entries;
    wire_move_hovering elements elements.pane_new;
    wire_move_hovering elements elements.pane_old);
  El.set_class (Jstr.v "is-hidden") false elements.panes;
  El.set_class (Jstr.v "is-picking") false elements.panes

let render_unified_comparison (elements : Page_elements.t) ~new_entry ~markup ~block_minimum_length
    =
  El.set_children elements.pane_old [];
  El.set_children elements.pane_new [];
  El.set_class (Jstr.v "is-hidden") true elements.panes;
  El.set_class (Jstr.v "is-picking") false elements.panes;
  El.set_class (Jstr.v "is-hidden") false elements.unified;
  El.set_class (Jstr.v "is-picking") false elements.diff_output;
  match markup with
  | None -> El.set_children elements.diff_output [ build_unchanged_document new_entry.text ]
  | Some forward_markup ->
    Dom_extras.set_inner_html elements.diff_output forward_markup;
    remove_inline_handlers elements.diff_output;
    ignore
      (Move_annotation.annotate ~root:elements.diff_output ~minimum_words:block_minimum_length);
    wire_move_hovering elements elements.diff_output

let resume_chrome_updates elements =
  Chrome.sync_scroll_baselines elements;
  Ui_state.set_chrome_updates_suspended false

let finish_comparison elements =
  Chrome.sync_scroll_baselines elements;
  Dom_extras.request_animation_frame (fun () -> resume_chrome_updates elements);
  Dom_extras.set_timeout ~milliseconds:resume_chrome_updates_delay_milliseconds (fun () ->
      resume_chrome_updates elements)

let compare_when_ready elements =
  if not (documents_are_complete ()) then (
    show_picker_state elements;
    Fut.return ())
  else (
    match (!old_document, !new_document) with
    | None, _ | _, None -> Fut.return ()
    | Some old_entry, Some new_entry ->
      let reading_anchor = Reading_anchor.capture elements in
      let split_view = Settings_controls.current_view_is_split () in
      Ui_state.set_chrome_updates_suspended true;
      show_busy_indicator elements
        ("Comparing "
        ^ Dom_extras.locale_number old_entry.word_count
        ^ " words against "
        ^ Dom_extras.locale_number new_entry.word_count
        ^ "\xe2\x80\xa6");
      Fut.bind (next_paint ()) (fun () ->
          let settings = Settings_controls.read_diff_settings elements in
          let block_minimum_length = Diff_engine.Diff_settings.(settings.block_minimum_length) in
          let everything_is_unchanged =
            Diff_engine.Diff_settings.(settings.scope) = Diff_engine.Diff_settings.Whole_document
            && String.equal old_entry.text new_entry.text
          in
          let run_diff first second =
            Diff_engine.Engine.diff ~settings ~old_text:first ~new_text:second
          in
          let markup_pair () =
            if everything_is_unchanged then (None, None)
            else (
              let forward = run_diff old_entry.text new_entry.text in
              let backward =
                if split_view then Some (run_diff new_entry.text old_entry.text) else None
              in
              (Some forward, backward))
          in
          match
            match markup_pair () with
            | pair -> Ok pair
            | exception Failure message -> Error message
            | exception Invalid_argument message -> Error message
            | exception Stack_overflow -> Error "This comparison is too large to render."
          with
          | Error message ->
            show_picker_state elements;
            show_error elements message;
            finish_comparison elements;
            Fut.return ()
          | Ok (markup, reverse_markup) ->
            set_busy_message "Rendering\xe2\x80\xa6";
            Fut.bind (next_paint ()) (fun () ->
                El.set_class (Jstr.v "split-view") split_view (Document.body G.document);
                if split_view then
                  render_split_comparison elements ~old_entry ~new_entry ~markup ~reverse_markup
                    ~block_minimum_length
                else render_unified_comparison elements ~new_entry ~markup ~block_minimum_length;
                Ui_state.set_comparison_is_rendered true;
                if split_view then (
                  Scroll_sync.build_pane_line_pairs elements;
                  Scroll_sync.position_indicator elements);
                Reading_anchor.restore elements reading_anchor;
                Url_state.write elements;
                finish_comparison elements;
                Fut.return ())))

let load_file_into_role elements role file =
  let name = Jstr.to_string (File.name file) in
  label_picker elements role ("Reading " ^ name ^ "\xe2\x80\xa6") Holding_file;
  Fut.bind (File_text.extract file) (function
    | Error message ->
      set_document role None;
      label_picker elements role message Failed;
      show_picker_state elements;
      Fut.return ()
    | Ok text ->
      set_document role (Some { name; text; word_count = count_words text });
      describe_picker elements role;
      compare_when_ready elements)

let swap_document_roles elements =
  let previous_old = !old_document in
  old_document := !new_document;
  new_document := previous_old;
  describe_picker elements Page_elements.Old_version;
  describe_picker elements Page_elements.New_version;
  compare_when_ready elements

let role_for_drop_position (elements : Page_elements.t) event =
  let bounds = Dom_extras.bounding_rectangle elements.document_area in
  if
    Dom_extras.event_client_x event
    < bounds.Dom_extras.left +. (bounds.Dom_extras.width /. 2.)
  then Page_elements.Old_version
  else Page_elements.New_version

let highlight_drop_target (elements : Page_elements.t) target_role =
  List.iter
    (fun role ->
      let is_target = match target_role with Some chosen -> chosen = role | None -> false in
      let picker = Page_elements.picker elements role in
      El.set_class (Jstr.v "is-dragover") is_target picker.Page_elements.names_half;
      El.set_class (Jstr.v "is-dragover") is_target picker.Page_elements.pane;
      match El.at (Jstr.v "id") picker.Page_elements.input with
      | None -> ()
      | Some input_id -> (
        let selector =
          Jstr.concat [ Jstr.v ".pane-placeholder[for=\""; input_id; Jstr.v "\"]" ]
        in
        match El.find_first_by_selector ~root:elements.diff_output selector with
        | None -> ()
        | Some placeholder -> El.set_class (Jstr.v "is-dragover") is_target placeholder))
    Page_elements.both_roles

let wire_file_inputs elements =
  List.iter
    (fun role ->
      let picker = Page_elements.picker elements role in
      let input = picker.Page_elements.input in
      ignore
        (Ev.listen Ev.change
           (fun _ ->
             let chosen = El.Input.files input in
             El.set_prop El.Prop.value Jstr.empty input;
             match chosen with
             | [] -> ()
             | file :: _ -> ignore (load_file_into_role elements role file))
           (El.as_target input)))
    Page_elements.both_roles

let wire_drop_regions (elements : Page_elements.t) =
  List.iter
    (fun drop_region ->
      ignore
        (Ev.listen Ev.dragover
           (fun event ->
             Ev.prevent_default event;
             highlight_drop_target elements (Some (role_for_drop_position elements event)))
           (El.as_target drop_region));
      ignore
        (Ev.listen Ev.dragleave
           (fun event ->
             let leaving_the_region =
               match Dom_extras.event_related_target_element event with
               | None -> true
               | Some related -> not (Dom_extras.contains drop_region related)
             in
             if leaving_the_region then highlight_drop_target elements None)
           (El.as_target drop_region));
      ignore
        (Ev.listen Ev.drop
           (fun event ->
             Ev.prevent_default event;
             let role = role_for_drop_position elements event in
             highlight_drop_target elements None;
             match Dom_extras.first_dropped_file event with
             | None -> ()
             | Some file -> ignore (load_file_into_role elements role file))
           (El.as_target drop_region)))
    [ elements.names; elements.document_area ]

let prevent_window_drag_navigation () =
  let window_target = Window.as_target G.window in
  ignore (Ev.listen Ev.dragover Ev.prevent_default window_target);
  ignore (Ev.listen Ev.drop Ev.prevent_default window_target)

let wire_swap_buttons elements =
  List.iter
    (fun button ->
      ignore
        (Ev.listen Ev.click
           (fun event ->
             Ev.prevent_default event;
             Ev.stop_propagation event;
             ignore (swap_document_roles elements))
           (El.as_target button)))
    (El.fold_find_by_selector (fun element found -> element :: found) (Jstr.v ".swap") [])

let wire_segmented_groups (elements : Page_elements.t) =
  List.iter
    (fun group ->
      ignore
        (Ev.listen Ev.click
           (fun event ->
             match Settings_controls.segment_under (Dom_extras.event_target_element event) with
             | None -> ()
             | Some segment ->
               if Settings_controls.is_selected segment then ()
               else (
                 Settings_controls.select_segment ~group ~segment;
                 (match El.at (Jstr.v "id") group with
                 | Some group_id when String.equal (Jstr.to_string group_id) "settingUnchanged" ->
                   Settings_controls.apply_dim_unchanged ()
                 | _ -> ignore (compare_when_ready elements));
                 Url_state.write elements))
           (El.as_target group)))
    elements.segmented_groups

let wire_sensitivity_control (elements : Page_elements.t) =
  ignore
    (Ev.listen Ev.change
       (fun _ ->
         ignore (compare_when_ready elements);
         Url_state.write elements)
       (El.as_target elements.sensitivity))

let wire_scroll_sync_indicator (elements : Page_elements.t) =
  ignore
    (Ev.listen Ev.click
       (fun _ -> Scroll_sync.set_enabled elements (not (Ui_state.scroll_sync_is_enabled ())))
       (El.as_target elements.pane_link))

let wire_unified_scrolling (elements : Page_elements.t) =
  ignore
    (Ev.listen ~opts:(Ev.listen_opts ~passive:true ()) Ev.scroll
       (fun _ ->
         if Ui_state.comparison_is_rendered () then
           if Chrome.container_drives_reveal elements elements.diff_output then
             Chrome.update_reveal_from_scroll elements.diff_output)
       (El.as_target elements.diff_output))

let transitionend = Ev.Type.void (Jstr.v "transitionend")

let wire_stage_transitions (elements : Page_elements.t) =
  ignore
    (Ev.listen transitionend
       (fun event ->
         match Dom_extras.transition_property_name event with
         | "height" | "grid-template-rows" -> Scroll_sync.position_indicator elements
         | _ -> ())
       (El.as_target elements.stage))

let wire_window_resize elements =
  ignore
    (Ev.listen Ev.resize
       (fun _ -> Scroll_sync.position_indicator elements)
       (Window.as_target G.window))

let wire_pane_pointer_tracking (elements : Page_elements.t) =
  List.iter
    (fun pane ->
      let track_pointer event =
        Ui_state.remember_hovered_pane pane ~pointer_y:(Dom_extras.event_client_y event)
      in
      let pane_target = El.as_target pane in
      ignore (Ev.listen Ev.pointerenter track_pointer pane_target);
      ignore (Ev.listen Ev.pointermove track_pointer pane_target);
      ignore (Ev.listen Ev.pointerdown track_pointer pane_target);
      ignore (Ev.listen ~opts:(Ev.listen_opts ~passive:true ()) Ev.wheel track_pointer pane_target);
      ignore
        (Ev.listen Ev.pointerleave (fun _ -> Ui_state.forget_hovered_pane pane) pane_target);
      ignore
        (Ev.listen ~opts:(Ev.listen_opts ~passive:true ()) Ev.scroll
           (fun _ ->
             if Ui_state.comparison_is_rendered () then (
               if Chrome.container_drives_reveal elements pane then
                 Chrome.update_reveal_from_scroll pane
               else Chrome.remember_scroll_top pane;
               let follower_may_move =
                 Settings_controls.current_view_is_split ()
                 && Ui_state.scroll_sync_is_enabled ()
                 &&
                 match Ui_state.hovered_pane () with
                 | Some hovered -> Jv.strict_equal (El.to_jv hovered) (El.to_jv pane)
                 | None -> Dom_extras.performance_now () >= Ui_state.follower_adjustment_deadline ()
               in
               if follower_may_move then
                 Scroll_sync.follow_with_synchronised_scroll elements pane
                   ~animate_follower:false))
           pane_target))
    [ elements.pane_old; elements.pane_new ]

let toggle_scroll_sync_from_click (elements : Page_elements.t) container event =
  if
    Settings_controls.current_view_is_split ()
    && not (Jv.strict_equal (El.to_jv container) (El.to_jv elements.diff_output))
  then (
    let turning_sync_on = not (Ui_state.scroll_sync_is_enabled ()) in
    Scroll_sync.set_enabled elements turning_sync_on;
    if turning_sync_on then (
      Ui_state.set_hovered_pointer_y (Dom_extras.event_client_y event);
      Scroll_sync.follow_with_synchronised_scroll elements container ~animate_follower:true))

let navigate_to_counterpart (elements : Page_elements.t) container member position =
  if Settings_controls.current_view_is_split () then (
    let other_pane =
      if Jv.strict_equal (El.to_jv container) (El.to_jv elements.pane_old) then elements.pane_new
      else elements.pane_old
    in
    let preferred =
      El.find_first_by_selector ~root:other_pane
        (Jstr.v ("[data-move-role=\"block\"][data-move=\"" ^ position ^ "\"]"))
    in
    let counterpart =
      match preferred with
      | Some element -> Some element
      | None ->
        El.find_first_by_selector ~root:other_pane
          (Jstr.v ("[data-move=\"" ^ position ^ "\"]"))
    in
    match counterpart with
    | None -> ()
    | Some element ->
      Element_focus.scroll_within_container ~container:other_pane ~element;
      Element_focus.flash element)
  else
    let counterpart =
      List.find_opt
        (fun other -> not (Jv.strict_equal (El.to_jv other) (El.to_jv member)))
        (Dom_extras.all_by_selector ~root:container
           (Jstr.v ("[data-move=\"" ^ position ^ "\"]")))
    in
    match counterpart with
    | None -> ()
    | Some element ->
      if Dom_extras.is_rendered element then (
        Element_focus.scroll_within_container ~container ~element;
        Element_focus.flash element)

let wire_move_navigation (elements : Page_elements.t) =
  List.iter
    (fun container ->
      ignore
        (Ev.listen Ev.click
           (fun event ->
             if Ui_state.comparison_is_rendered () then (
               let member =
                 Dom_extras.closest (Dom_extras.event_target_element event) "[data-move]"
               in
               let is_navigable =
                 match member with
                 | None -> false
                 | Some element ->
                   not
                     (match Dom_extras.data_attribute element "minorMove" with
                     | Some "true" -> true
                     | _ -> false)
               in
               match member with
               | Some element when is_navigable -> (
                 if Settings_controls.current_view_is_split () then
                   Scroll_sync.set_enabled elements false;
                 match Dom_extras.data_attribute element "move" with
                 | None -> ()
                 | Some position ->
                   navigate_to_counterpart elements container element position;
                   Element_focus.flash element)
               | _ -> toggle_scroll_sync_from_click elements container event))
           (El.as_target container)))
    [ elements.diff_output; elements.pane_old; elements.pane_new ]

let start () =
  let elements = Page_elements.find () in
  wire_file_inputs elements;
  wire_drop_regions elements;
  prevent_window_drag_navigation ();
  wire_swap_buttons elements;
  wire_segmented_groups elements;
  wire_sensitivity_control elements;
  wire_scroll_sync_indicator elements;
  wire_unified_scrolling elements;
  wire_stage_transitions elements;
  wire_window_resize elements;
  wire_pane_pointer_tracking elements;
  wire_move_navigation elements;
  Url_state.apply elements ~refresh_scroll_sync_indicator:(fun () ->
      Scroll_sync.refresh_indicator elements);
  show_picker_state elements
