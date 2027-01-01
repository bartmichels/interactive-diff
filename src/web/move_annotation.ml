type entry = {
  position : int;
  text : string;
  direction : string;
  contains_edit : bool;
  word_count : int;
  preview : string;
}

type candidate = {
  block : Brr.El.t;
  mark : Brr.El.t option;
  text : string;
  candidate_word_count : int;
  direction : string;
  contains_edit : bool;
  preview : string;
}

let stamp_move_members block mark position direction contains_edit =
  let elements = match mark with
    | None -> [block]
    | Some marked_element -> [block; marked_element]
  in
  List.iter (fun element ->
    Dom_extras.set_data_attribute element "move" (string_of_int position);
    Dom_extras.set_data_attribute element "moveDirection" direction;
    Dom_extras.set_data_attribute element "moveEdited" (if contains_edit then "true" else "false");
    Brr.El.set_at (Jstr.v "tabindex") (Some (Jstr.v "0")) element;
    Dom_extras.remove_data_attribute element "minorMove"
  ) elements;

  Dom_extras.set_data_attribute block "moveRole" "block";
  let edited_suffix = if contains_edit then " \xe2\x80\x94 relocated and edited" else " \xe2\x80\x94 relocated" in
  let title_text = "Moved block " ^ string_of_int position ^ edited_suffix in
  Brr.El.set_at (Jstr.v "title") (Some (Jstr.v title_text)) block;

  match mark with
  | Some marked_element ->
      Dom_extras.set_data_attribute marked_element "moveRole" "origin";
      let mark_title = "Block " ^ string_of_int position ^ " stood here in the other version" in
      Brr.El.set_at (Jstr.v "title") (Some (Jstr.v mark_title)) marked_element
  | None -> ()

let collect_move_candidates root minimum_words =
  let blocks = List.rev (Brr.El.fold_find_by_selector ~root
    (fun element found -> element :: found)
    (Jstr.v "[id^=\"wikEdDiffBlock\"]")
    [])
  in

  let all_marks = List.rev (Brr.El.fold_find_by_selector ~root
    (fun element found -> element :: found)
    (Jstr.v "[id^=\"wikEdDiffMark\"]")
    [])
  in

  let marks_map = Hashtbl.create (List.length all_marks) in
  List.iter (fun element ->
    match Brr.El.at (Jstr.v "id") element with
    | Some identifier_jstring ->
        let identifier_string = Jstr.to_string identifier_jstring in
        let mark_prefix_length = String.length "wikEdDiffMark" in
        if String.length identifier_string >= mark_prefix_length then
          let suffix = String.sub identifier_string mark_prefix_length (String.length identifier_string - mark_prefix_length) in
          Hashtbl.replace marks_map suffix element
    | None -> ()
  ) all_marks;

  let trim_trailing_spaces text =
    let rec last_non_space_end index =
      if index <= 0 then 0
      else if Char.equal text.[index - 1] ' ' then last_non_space_end (index - 1)
      else index
    in
    String.sub text 0 (last_non_space_end (String.length text))
  in

  List.filter_map (fun block ->
    match Brr.El.at (Jstr.v "id") block with
    | Some identifier_jstring ->
        let identifier_string = Jstr.to_string identifier_jstring in
        let block_prefix_length = String.length "wikEdDiffBlock" in
        if String.length identifier_string >= block_prefix_length then
          let identifier = String.sub identifier_string block_prefix_length (String.length identifier_string - block_prefix_length) in
          let marked_element = try Some (Hashtbl.find marks_map identifier) with Not_found -> None in
          let text_content = Jstr.to_string (Brr.El.text_content block) in
          let text = Text_similarity.collapse_whitespace text_content in
          let candidate_word_count = Text_similarity.word_count text in

          if candidate_word_count < minimum_words then (
            Dom_extras.set_data_attribute block "minorMove" "true";
            (match marked_element with
            | Some mark_element -> Dom_extras.set_data_attribute mark_element "minorMove" "true"
            | None -> ());
            None
          ) else (
            let direction = match marked_element with
              | None -> "unknown"
              | Some mark_element ->
                  if Dom_extras.comes_before block mark_element then "earlier" else "later"
            in

            let contains_edit = match Brr.El.find_first_by_selector ~root:block (Jstr.v ".wikEdDiffInsert, .wikEdDiffDelete") with
              | Some _ -> true
              | None -> false
            in

            let preview =
              let utf16_view = Diff_engine.Utf16_view.of_string text in
              let utf16_length = Diff_engine.Utf16_view.length utf16_view in
              if utf16_length > 110 then
                let substring = Diff_engine.Utf16_view.sub utf16_view ~start:0 ~stop:110 in
                let trimmed = trim_trailing_spaces substring in
                trimmed ^ "\xe2\x80\xa6"
              else
                text
            in

            Some {
              block;
              mark = marked_element;
              text;
              candidate_word_count;
              direction;
              contains_edit;
              preview;
            }
          )
        else
          None
    | None -> None
  ) blocks

let annotate ~root ~minimum_words =
  let candidates = collect_move_candidates root minimum_words in
  List.mapi (fun index candidate ->
    let position = index + 1 in
    stamp_move_members candidate.block candidate.mark position candidate.direction candidate.contains_edit;
    {
      position;
      text = candidate.text;
      direction = candidate.direction;
      contains_edit = candidate.contains_edit;
      word_count = candidate.candidate_word_count;
      preview = candidate.preview;
    }
  ) candidates

let annotate_counterparts ~root ~minimum_words ~canonical =
  let candidates = collect_move_candidates root minimum_words in
  let taken = Hashtbl.create (List.length canonical) in

  List.iter (fun candidate ->
    let best_entry_ref = ref None in
    let best_score_ref = ref 0 in

    List.iter (fun (entry : entry) ->
      if not (Hashtbl.mem taken entry.position) then (
        let score = Text_similarity.common_prefix_length candidate.text entry.text in
        if score > !best_score_ref then (
          best_score_ref := score;
          best_entry_ref := Some entry
        )
      )
    ) canonical;

    let utf16_view = Diff_engine.Utf16_view.of_string candidate.text in
    let utf16_length = Diff_engine.Utf16_view.length utf16_view in
    let required = Int.min 20 (Int.max 6 (utf16_length / 2)) in

    if Option.is_none !best_entry_ref || !best_score_ref < required then (
      let similar_entry_ref = ref None in
      let similarity_ref = ref 0. in

      List.iter (fun (entry : entry) ->
        if not (Hashtbl.mem taken entry.position) then (
          let overlap = Text_similarity.word_overlap_ratio candidate.text entry.text in
          if overlap > !similarity_ref then (
            similarity_ref := overlap;
            similar_entry_ref := Some entry
          )
        )
      ) canonical;

      match !similar_entry_ref with
      | Some similar_entry when !similarity_ref >= 0.45 ->
          Hashtbl.add taken similar_entry.position ();
          stamp_move_members candidate.block candidate.mark similar_entry.position candidate.direction candidate.contains_edit
      | _ ->
          Dom_extras.set_data_attribute candidate.block "minorMove" "true";
          (match candidate.mark with
          | Some mark_element -> Dom_extras.set_data_attribute mark_element "minorMove" "true"
          | None -> ())
    ) else (
      match !best_entry_ref with
      | Some best_entry ->
          Hashtbl.add taken best_entry.position ();
          stamp_move_members candidate.block candidate.mark best_entry.position candidate.direction candidate.contains_edit
      | None -> ()
    )
  ) candidates
