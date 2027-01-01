let wide_width = 1280
let wide_height = 800
let narrow_width = 620
let narrow_height = 900
let empty_picker_label = "Select or drop a file"
let default_fragment = "view=split&scope=full&unchanged=dim&detail=character&sync=on&min=3"
let unified_fragment = "view=inline&scope=full&unchanged=dim&detail=character&sync=on&min=3"

let paragraph index subject =
  Printf.sprintf
    "Paragraph %d concerning %s and the attendant procedural matters that the committee resolved \
     to record in full."
    index subject

let filler ~count ~subject =
  String.concat "\n\n" (List.init count (fun index -> paragraph index subject))

let before_the_edit =
  filler ~count:30 ~subject:"hedgerows"
  ^ "\n\nThe pivotal sentence mentions the first quarter.\n\n"
  ^ filler ~count:30 ~subject:"culverts"
  ^ "\n"

let after_the_edit =
  filler ~count:30 ~subject:"hedgerows"
  ^ "\n\nThe pivotal sentence mentions the second quarter.\n\n"
  ^ filler ~count:30 ~subject:"culverts"
  ^ "\n"

let travelling_paragraph =
  "A relocated paragraph about migratory birds and the long distances that they travel each year."

let before_the_move =
  filler ~count:12 ~subject:"hedgerows"
  ^ "\n\n"
  ^ travelling_paragraph
  ^ "\n\n"
  ^ filler ~count:12 ~subject:"culverts"
  ^ "\n"

let after_the_move =
  travelling_paragraph
  ^ "\n\n"
  ^ filler ~count:12 ~subject:"hedgerows"
  ^ "\n\n"
  ^ filler ~count:12 ~subject:"culverts"
  ^ "\n"

let load_both ~old_text ~new_text =
  [
    Step.choose_old_file ~name:"before.txt" ~contents:old_text;
    Step.choose_new_file ~name:"after.txt" ~contents:new_text;
    Step.await_comparison;
  ]

let load_the_edit = load_both ~old_text:before_the_edit ~new_text:after_the_edit
let load_the_move = load_both ~old_text:before_the_move ~new_text:after_the_move

let pickers_wait_for_both_documents =
  Scenario.define "the pickers wait for both documents" ~width:wide_width ~height:wide_height
    [
      Scenario.phase "before any file is chosen"
        ~act:[ Step.open_comparison ~fragment:default_fragment ]
        ~expect:
          [
            Step.text_of "#nameOld" empty_picker_label;
            Step.text_of "#nameNew" empty_picker_label;
            Step.element_count ".pane-placeholder" 2;
            Step.has_class ~selector:"#panes" "is-picking" true;
            Step.has_class ~selector:"#unified" "is-hidden" true;
            Step.element_count ".wikEdDiffFragment" 0;
          ];
      Scenario.phase "with only the old version chosen"
        ~act:
          [ Step.choose_old_file ~name:"before.txt" ~contents:before_the_edit; Step.await_picker ]
        ~expect:
          [
            Step.text_of "#nameOld" "before.txt";
            Step.text_of "#nameNew" empty_picker_label;
            Step.element_count ".pane-placeholder" 1;
            Step.element_count "#paneOld .wikEdDiffFragment" 1;
            Step.element_count ".wikEdDiffInsert" 0;
          ];
      Scenario.phase "with both versions chosen"
        ~act:
          [ Step.choose_new_file ~name:"after.txt" ~contents:after_the_edit; Step.await_comparison ]
        ~expect:
          [
            Step.text_of "#nameNew" "after.txt";
            Step.element_count ".pane-placeholder" 0;
            Step.has_class ~selector:"#panes" "is-picking" false;
            Step.nothing_went_wrong;
          ];
    ]

let the_unified_view_renders_one_redline =
  Scenario.define "the unified view renders one redline" ~width:wide_width ~height:wide_height
    [
      Scenario.phase "after both versions are loaded"
        ~act:(Step.open_comparison ~fragment:unified_fragment :: load_the_edit)
        ~expect:
          [
            Step.body_has_class "split-view" false;
            Step.has_class ~selector:"#panes" "is-hidden" true;
            Step.has_class ~selector:"#unified" "is-hidden" false;
            Step.element_count "#diffOutput .wikEdDiffInsert" 1;
            Step.element_count "#diffOutput .wikEdDiffDelete" 1;
            Step.text_of_contains "#diffOutput" "firstsecond quarter";
            Step.element_count "#diffOutput [onmouseover]" 0;
            Step.element_count "#diffOutput [onmouseout]" 0;
            Step.nothing_went_wrong;
          ];
    ]

let the_split_view_renders_both_sides =
  Scenario.define "the split view renders both sides" ~width:wide_width ~height:wide_height
    [
      Scenario.phase "after both versions are loaded"
        ~act:(Step.open_comparison ~fragment:default_fragment :: load_the_edit)
        ~expect:
          [
            Step.body_has_class "split-view" true;
            Step.has_class ~selector:"#unified" "is-hidden" true;
            Step.has_class ~selector:"#panes" "is-hidden" false;
            Step.element_count "#paneOld .wikEdDiffDelete" 1;
            Step.element_count "#paneNew .wikEdDiffInsert" 1;
            Step.text_of_contains "#paneOld" "first quarter";
            Step.text_of_contains "#paneNew" "second quarter";
            Step.nothing_went_wrong;
          ];
    ]

let the_address_records_every_setting =
  Scenario.define "the address records every setting" ~width:wide_width ~height:wide_height
    [
      Scenario.phase "once a comparison exists"
        ~act:(Step.open_comparison ~fragment:default_fragment :: load_the_edit)
        ~expect:[ Step.url_fragment_is default_fragment ];
      Scenario.phase "after switching to word detail"
        ~act:[ Step.choose_segment ~group:"settingDetail" ~value:"word"; Step.await_comparison ]
        ~expect:
          [ Step.url_fragment_is "view=split&scope=full&unchanged=dim&detail=word&sync=on&min=3" ];
      Scenario.phase "after narrowing the scope to the changed sections"
        ~act:[ Step.choose_segment ~group:"settingScope" ~value:"changes"; Step.await_comparison ]
        ~expect:
          [
            Step.url_fragment_is "view=split&scope=changes&unchanged=dim&detail=word&sync=on&min=3";
          ];
      Scenario.phase "after raising the move sensitivity"
        ~act:[ Step.choose_sensitivity "6"; Step.await_comparison ]
        ~expect:
          [
            Step.url_fragment_is "view=split&scope=changes&unchanged=dim&detail=word&sync=on&min=6";
          ];
      Scenario.phase "after unlinking the panes"
        ~act:[ Step.click "#paneLink"; Step.move_pointer_off_the_panes ]
        ~expect:
          [
            Step.url_fragment_is "view=split&scope=changes&unchanged=dim&detail=word&sync=off&min=6";
            Step.has_class ~selector:"#paneLink" "is-linked" false;
            Step.nothing_went_wrong;
          ];
    ]

let the_address_restores_every_setting =
  Scenario.define "the address restores every setting" ~width:wide_width ~height:wide_height
    [
      Scenario.phase "when the page opens with settings in the address"
        ~act:
          [
            Step.open_comparison
              ~fragment:"view=inline&scope=changes&unchanged=normal&detail=word&sync=off&min=12";
          ]
        ~expect:
          [
            Step.selected_segment ~group:"settingView" "inline";
            Step.selected_segment ~group:"settingScope" "changes";
            Step.selected_segment ~group:"settingUnchanged" "normal";
            Step.selected_segment ~group:"settingDetail" "word";
            Step.sensitivity_is "12";
            Step.has_class ~selector:"#paneLink" "is-linked" false;
            Step.body_has_class "dim-unchanged" false;
            Step.nothing_went_wrong;
          ];
      Scenario.phase "and after a reload"
        ~act:[ Step.reload_comparison; Step.await_picker ]
        ~expect:
          [
            Step.selected_segment ~group:"settingView" "inline";
            Step.selected_segment ~group:"settingDetail" "word";
            Step.sensitivity_is "12";
            Step.has_class ~selector:"#paneLink" "is-linked" false;
            Step.element_count ".pane-placeholder" 2;
            Step.nothing_went_wrong;
          ];
    ]

let dimming_unchanged_text_only_restyles =
  Scenario.define "dimming unchanged text only restyles" ~width:wide_width ~height:wide_height
    [
      Scenario.phase "with the default dimming"
        ~act:(Step.open_comparison ~fragment:default_fragment :: load_the_edit)
        ~expect:[ Step.body_has_class "dim-unchanged" true ];
      Scenario.phase "after asking for normal unchanged text"
        ~act:[ Step.choose_segment ~group:"settingUnchanged" ~value:"normal" ]
        ~expect:
          [
            Step.body_has_class "dim-unchanged" false;
            Step.element_count "#paneNew .wikEdDiffInsert" 1;
            Step.url_fragment_is
              "view=split&scope=full&unchanged=normal&detail=character&sync=on&min=3";
            Step.nothing_went_wrong;
          ];
    ]

let the_panes_scroll_together =
  Scenario.define "the panes scroll together" ~width:wide_width ~height:wide_height
    [
      Scenario.phase "with the panes linked"
        ~act:
          (Step.open_comparison ~fragment:default_fragment
          :: (load_the_edit @ [ Step.move_pointer_off_the_panes ]))
        ~expect:
          [
            Step.has_class ~selector:"#paneLink" "is-linked" true;
            Step.scroll_top_of_is ~selector:"#paneOld" 0;
          ];
      Scenario.phase "after scrolling the new side"
        ~act:[ Step.scroll ~selector:"#paneNew" ~to_top:900 ]
        ~expect:[ Step.scroll_top_of_is_near ~selector:"#paneOld" 900 ~tolerance:120 ];
      Scenario.phase "after unlinking the panes"
        ~act:
          [
            Step.click "#paneLink";
            Step.move_pointer_off_the_panes;
            Step.scroll ~selector:"#paneNew" ~to_top:1800;
          ]
        ~expect:
          [
            Step.has_class ~selector:"#paneLink" "is-linked" false;
            Step.scroll_top_of_is_near ~selector:"#paneOld" 900 ~tolerance:120;
            Step.nothing_went_wrong;
          ];
    ]

let the_link_sits_in_the_gap_between_the_panes =
  Scenario.define "the link sits in the gap between the panes" ~width:wide_width ~height:wide_height
    [
      Scenario.phase "while the panes sit side by side"
        ~act:(Step.open_comparison ~fragment:default_fragment :: load_the_edit)
        ~expect:
          [
            Step.panes_are_side_by_side;
            Step.centred_vertically_in ~selector:"#paneLink" "#panes";
            Step.sits_between_horizontally ~selector:"#paneLink" ~left:"#paneOld" ~right:"#paneNew";
            Step.element_count ".swap" 1;
          ];
      Scenario.phase "and once the window is too narrow for two columns"
        ~act:[ Step.resize ~width:narrow_width ~height:narrow_height ]
        ~expect:
          [
            Step.panes_are_stacked;
            Step.centred_vertically_in ~selector:"#paneLink" "#panes";
            Step.centred_horizontally_in ~selector:"#paneLink" "#panes";
            Step.sits_between_vertically ~selector:"#paneLink" ~above:"#paneOld" ~below:"#paneNew";
            Step.element_count ".swap" 1;
            Step.nothing_went_wrong;
          ];
      Scenario.phase "and back again when the window widens"
        ~act:[ Step.resize ~width:wide_width ~height:wide_height ]
        ~expect:
          [
            Step.panes_are_side_by_side;
            Step.sits_between_horizontally ~selector:"#paneLink" ~left:"#paneOld" ~right:"#paneNew";
            Step.element_count ".swap" 1;
            Step.nothing_went_wrong;
          ];
    ]

let swapping_exchanges_the_two_versions =
  Scenario.define "swapping exchanges the two versions" ~width:wide_width ~height:wide_height
    [
      Scenario.phase "with the versions in their original roles"
        ~act:(Step.open_comparison ~fragment:default_fragment :: load_the_edit)
        ~expect:
          [
            Step.text_of "#nameOld" "before.txt";
            Step.text_of "#nameNew" "after.txt";
            Step.text_of_contains "#paneNew" "second quarter";
          ];
      Scenario.phase "after pressing the swap button"
        ~act:[ Step.click ".swap"; Step.await_comparison ]
        ~expect:
          [
            Step.text_of "#nameOld" "after.txt";
            Step.text_of "#nameNew" "before.txt";
            Step.text_of_contains "#paneNew" "first quarter";
            Step.nothing_went_wrong;
          ];
    ]

let moved_blocks_light_up_together =
  Scenario.define "moved blocks light up together" ~width:wide_width ~height:wide_height
    [
      Scenario.phase "once the relocated paragraph is detected"
        ~act:(Step.open_comparison ~fragment:unified_fragment :: load_the_move)
        ~expect:
          [
            Step.element_count "#diffOutput [data-move-role]" 2;
            Step.element_count "#diffOutput [data-move-role=\"block\"]" 1;
            Step.element_count "#diffOutput [data-move-role=\"origin\"]" 1;
            Step.attribute_of ~selector:"#diffOutput [data-move-role=\"block\"]" ~name:"title"
              (Some "Moved block 1 \xe2\x80\x94 relocated");
            Step.element_count "#diffOutput [data-move].is-active" 0;
          ];
      Scenario.phase "while the block is hovered"
        ~act:[ Step.hover "#diffOutput [data-move-role=\"block\"]" ]
        ~expect:[ Step.element_count "#diffOutput [data-move].is-active" 2 ];
      Scenario.phase "and once the pointer leaves"
        ~act:[ Step.move_pointer_off_the_panes ]
        ~expect:
          [ Step.element_count "#diffOutput [data-move].is-active" 0; Step.nothing_went_wrong ];
    ]

let clicking_a_move_jumps_to_its_counterpart =
  Scenario.define "clicking a move jumps to its counterpart" ~width:wide_width ~height:wide_height
    [
      Scenario.phase "with the relocated paragraph at the top of the new version"
        ~act:(Step.open_comparison ~fragment:unified_fragment :: load_the_move)
        ~expect:
          [
            Step.scroll_top_of_is ~selector:"#diffOutput" 0;
            Step.element_count "#diffOutput .is-target" 0;
          ];
      Scenario.phase "after clicking the moved block"
        ~act:[ Step.click "#diffOutput [data-move-role=\"block\"]"; Step.settle_animations ]
        ~expect:
          [
            Step.scroll_top_of_is_beyond ~selector:"#diffOutput" 0;
            Step.element_count "#diffOutput .is-target" 2;
            Step.nothing_went_wrong;
          ];
    ]

let the_chrome_retracts_while_reading =
  Scenario.define "the chrome retracts while reading" ~width:wide_width ~height:wide_height
    [
      Scenario.phase "with the comparison freshly rendered"
        ~act:(Step.open_comparison ~fragment:unified_fragment :: load_the_edit)
        ~expect:[ Step.body_has_class "chrome-hidden" false ];
      Scenario.phase "after reading further down"
        ~act:[ Step.scroll ~selector:"#diffOutput" ~to_top:800 ]
        ~expect:[ Step.body_has_class "chrome-hidden" true ];
      Scenario.phase "and after scrolling back to the top"
        ~act:[ Step.scroll ~selector:"#diffOutput" ~to_top:0 ]
        ~expect:[ Step.body_has_class "chrome-hidden" false; Step.nothing_went_wrong ];
    ]

let showing_only_the_changed_sections_clips_the_document =
  Scenario.define "showing only the changed sections clips the document" ~width:wide_width
    ~height:wide_height
    [
      Scenario.phase "with the whole document on show"
        ~act:(Step.open_comparison ~fragment:unified_fragment :: load_the_edit)
        ~expect:
          [
            Step.text_length_of_is_above "#diffOutput" 5000;
            Step.text_of_contains "#diffOutput" "Paragraph 0 concerning hedgerows";
          ];
      Scenario.phase "after narrowing to the changed sections"
        ~act:[ Step.choose_segment ~group:"settingScope" ~value:"changes"; Step.await_comparison ]
        ~expect:
          [
            Step.text_length_of_is_below "#diffOutput" 5000;
            Step.text_of_contains "#diffOutput" "firstsecond quarter";
            Step.nothing_went_wrong;
          ];
    ]

let identical_documents_render_without_a_redline =
  Scenario.define "identical documents render without a redline" ~width:wide_width
    ~height:wide_height
    [
      Scenario.phase "when both sides hold the same words"
        ~act:
          (Step.open_comparison ~fragment:unified_fragment
          :: load_both ~old_text:before_the_edit ~new_text:before_the_edit)
        ~expect:
          [
            Step.element_count "#diffOutput .wikEdDiffInsert" 0;
            Step.element_count "#diffOutput .wikEdDiffDelete" 0;
            Step.element_count "#diffOutput .wikEdDiffFragment" 1;
            Step.text_of_contains "#diffOutput" "Paragraph 0 concerning hedgerows";
            Step.nothing_went_wrong;
          ];
    ]

let whitespace_is_normalised_before_comparing =
  Scenario.define "whitespace is normalised before comparing" ~width:wide_width ~height:wide_height
    [
      Scenario.phase "when the two sides differ only in blanks and line breaks"
        ~act:
          (Step.open_comparison ~fragment:unified_fragment
          :: load_both
               ~old_text:"The  committee\tmet\r\non   Tuesday.\n\n\n\nIt adjourned at noon.\n"
               ~new_text:"The committee met on Tuesday.\n\nIt adjourned at noon.\n")
        ~expect:
          [
            Step.element_count "#diffOutput .wikEdDiffInsert" 0;
            Step.element_count "#diffOutput .wikEdDiffDelete" 0;
            Step.text_of_contains "#diffOutput" "The committee met on Tuesday.";
            Step.nothing_went_wrong;
          ];
    ]

let word_files_are_turned_away =
  Scenario.define "word files are turned away" ~width:wide_width ~height:wide_height
    [
      Scenario.phase "when a .docx is offered"
        ~act:
          [
            Step.open_comparison ~fragment:default_fragment;
            Step.choose_new_file ~name:"report.docx" ~contents:"not really a word file";
            Step.await_picker;
          ]
        ~expect:
          [
            Step.text_of "#nameNew"
              "Word files are not supported. Save the document as .odt or plain text first.";
            Step.has_class ~selector:"#nameNew" "is-error" true;
            Step.element_count ".wikEdDiffFragment" 0;
            Step.nothing_went_wrong;
          ];
    ]

let all =
  [
    pickers_wait_for_both_documents;
    the_unified_view_renders_one_redline;
    the_split_view_renders_both_sides;
    the_address_records_every_setting;
    the_address_restores_every_setting;
    dimming_unchanged_text_only_restyles;
    the_panes_scroll_together;
    the_link_sits_in_the_gap_between_the_panes;
    swapping_exchanges_the_two_versions;
    moved_blocks_light_up_together;
    clicking_a_move_jumps_to_its_counterpart;
    the_chrome_retracts_while_reading;
    showing_only_the_changed_sections_clips_the_document;
    identical_documents_render_without_a_redline;
    whitespace_is_normalised_before_comparing;
    word_files_are_turned_away;
  ]
