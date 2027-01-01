let minimum_sync_line_length = 6

type position = { node : Brr.El.t; offset : int }

type collected = { normalized : Jstr.t; positions : position array }

type sync_line = { text : string; start_position : position; end_position : position }

let is_whitespace_code_unit code_unit =
  Jstr.is_empty (Jstr.trim code_unit)

let deleted_text_class = Jstr.v "wikEdDiffDelete"

let fold_visible_text_nodes ~root ~f =
  let rec walk_element element = walk_siblings (Dom_extras.first_child_node element)
  and walk_siblings node =
    match node with
    | None -> ()
    | Some child ->
      let following = Dom_extras.next_sibling_node child in
      if Brr.El.is_txt child then f child
      else if
        Brr.El.is_el child
        && (not (Brr.El.class' deleted_text_class child))
        && Dom_extras.is_rendered child
      then walk_element child;
      walk_siblings following
  in
  walk_element root

let collect ~root =
  let text_pieces = Dynarray.create () in
  let collected_positions = Dynarray.create () in
  let previous_was_space = ref true in

  fold_visible_text_nodes ~root ~f:(fun node ->
    let text = Brr.El.txt_text node in
    let text_length = Jstr.length text in
    for offset = 0 to text_length - 1 do
      let code_unit = Jstr.get_jstr text offset in
      if is_whitespace_code_unit code_unit then (
        if not !previous_was_space then (
          Dynarray.add_last text_pieces Jstr.sp;
          Dynarray.add_last collected_positions { node; offset };
          previous_was_space := true
        )
      ) else (
        Dynarray.add_last text_pieces code_unit;
        Dynarray.add_last collected_positions { node; offset };
        previous_was_space := false
      )
    done
  );

  {
    normalized = Jstr.concat (Dynarray.to_list text_pieces);
    positions = Dynarray.to_array collected_positions;
  }

let first_at_or_after_caret collected ~caret_node ~caret_offset =
  let caret_node_jv = Brr.El.to_jv caret_node in

  let exact_result = ref (-1) in
  Array.iteri (fun index position ->
    if
      !exact_result = -1
      && Jv.strict_equal (Brr.El.to_jv position.node) caret_node_jv
      && position.offset >= caret_offset
    then exact_result := index
  ) collected.positions;

  if !exact_result >= 0 then !exact_result
  else (
    let result = ref (-1) in
    for index = 0 to Array.length collected.positions - 1 do
      if !result = -1 then (
        let should_skip = index > 0 &&
          Jv.strict_equal
            (Brr.El.to_jv collected.positions.(index).node)
            (Brr.El.to_jv collected.positions.(index - 1).node) in
        if not should_skip then (
          if Dom_extras.comes_before caret_node collected.positions.(index).node then
            result := index
        )
      )
    done;
    !result
  )

let locate_phrase ~root ~phrase =
  let collected = collect ~root in
  let search_phrase = ref phrase in
  let found_index = ref (Jstr.find_sub ~sub:!search_phrase collected.normalized) in

  while Option.is_none !found_index && Jstr.length !search_phrase > 14 do
    let shortened_length = Jstr.length !search_phrase * 7 / 10 in
    search_phrase := Jstr.slice ~start:0 ~stop:shortened_length !search_phrase;
    found_index := Jstr.find_sub ~sub:!search_phrase collected.normalized
  done;

  match !found_index with
  | None -> None
  | Some index ->
      let position = collected.positions.(index) in
      let range = Brr.Range.create () in
      Brr.Range.set_start range position.node position.offset;
      let text_node_length = Dom_extras.text_node_length position.node in
      let end_offset = Int.min (position.offset + 1) text_node_length in
      Brr.Range.set_end range position.node end_offset;
      Some range

let is_ascii_whitespace character =
  (character >= '\t' && character <= '\r') || Char.equal character ' '

let collect_sync_lines ~root =
  let collapsed_text = Buffer.create 256 in
  let collapsed_code_unit_count = ref 0 in
  let inside_whitespace_run = ref false in
  let start_position = ref None in
  let end_position = ref None in
  let touches_moved_block = ref false in
  let finished_lines = Dynarray.create () in

  let trim_surrounding_spaces text =
    let length = String.length text in
    let start = if length > 0 && Char.equal text.[0] ' ' then 1 else 0 in
    let stop = if length > start && Char.equal text.[length - 1] ' ' then length - 1 else length in
    (String.sub text start (stop - start), length - (stop - start))
  in

  let finish_line () =
    let trimmed, trimmed_away = trim_surrounding_spaces (Buffer.contents collapsed_text) in
    if
      !collapsed_code_unit_count - trimmed_away >= minimum_sync_line_length
      && not !touches_moved_block
    then (
      match (!start_position, !end_position) with
      | Some line_start, Some line_end ->
        Dynarray.add_last finished_lines
          { text = trimmed; start_position = line_start; end_position = line_end }
      | _ -> ());
    Buffer.clear collapsed_text;
    collapsed_code_unit_count := 0;
    inside_whitespace_run := false;
    start_position := None;
    end_position := None;
    touches_moved_block := false
  in

  let record_visible_character node offset =
    if Option.is_none !start_position then start_position := Some { node; offset };
    end_position := Some { node; offset }
  in

  let append_space () =
    if not !inside_whitespace_run then (
      Buffer.add_char collapsed_text ' ';
      incr collapsed_code_unit_count;
      inside_whitespace_run := true)
  in

  fold_visible_text_nodes ~root ~f:(fun node ->
      let text = Brr.El.txt_text node in
      let inside_moved_block =
        match Brr.El.parent node with
        | None -> false
        | Some parent_element -> Option.is_some (Dom_extras.closest parent_element "[data-move]")
      in
      let code_unit_count = Jstr.length text in
      let utf8 = Jstr.to_string text in
      if String.length utf8 = code_unit_count then
        String.iteri
          (fun offset character ->
            if Char.equal character '\n' then finish_line ()
            else (
              if inside_moved_block then touches_moved_block := true;
              if is_ascii_whitespace character then append_space ()
              else (
                record_visible_character node offset;
                Buffer.add_char collapsed_text character;
                incr collapsed_code_unit_count;
                inside_whitespace_run := false)))
          utf8
      else
        for offset = 0 to code_unit_count - 1 do
          let code_unit = Jstr.get_jstr text offset in
          if Jstr.equal code_unit (Jstr.v "\n") then finish_line ()
          else (
            if inside_moved_block then touches_moved_block := true;
            if is_whitespace_code_unit code_unit then append_space ()
            else (
              record_visible_character node offset;
              Buffer.add_string collapsed_text (Jstr.to_string code_unit);
              collapsed_code_unit_count := !collapsed_code_unit_count + Jstr.length code_unit;
              inside_whitespace_run := false))
        done);

  finish_line ();
  Dynarray.to_list finished_lines
