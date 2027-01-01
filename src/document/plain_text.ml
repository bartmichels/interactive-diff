type normalization_error = Document_is_empty

let matches_blank_line_pattern text position =
  if position >= String.length text || Char.code text.[position] <> 10 then
    None
  else
    let position_after_first_newline = ref (position + 1) in
    let found_second_newline = ref false in
    let should_continue_scanning = ref true in

    while !should_continue_scanning && !position_after_first_newline < String.length text do
      let whitespace_length = Unicode_whitespace.whitespace_byte_length_at text !position_after_first_newline in
      if whitespace_length > 0 then (
        if Char.code text.[!position_after_first_newline] = 10 then
          found_second_newline := true;
        position_after_first_newline := !position_after_first_newline + whitespace_length
      ) else (
        should_continue_scanning := false
      )
    done;

    if !found_second_newline then
      Some (!position_after_first_newline - 1)
    else
      None

let split_on_blank_line_pattern text =
  let accumulated_paragraphs = ref [] in
  let current_paragraph_start = ref 0 in
  let current_position = ref 0 in

  while !current_position < String.length text do
    match matches_blank_line_pattern text !current_position with
    | None ->
        incr current_position
    | Some pattern_end_position ->
        let paragraph_text = String.sub text !current_paragraph_start (!current_position - !current_paragraph_start) in
        accumulated_paragraphs := paragraph_text :: !accumulated_paragraphs;
        current_paragraph_start := pattern_end_position + 1;
        current_position := pattern_end_position + 1
  done;

  if !current_paragraph_start < String.length text then (
    let final_paragraph = String.sub text !current_paragraph_start (String.length text - !current_paragraph_start) in
    accumulated_paragraphs := final_paragraph :: !accumulated_paragraphs
  );

  List.rev !accumulated_paragraphs

let replace_whitespace_sequences text =
  let output_buffer = Buffer.create (String.length text) in
  let position = ref 0 in
  let previous_was_whitespace = ref false in

  while !position < String.length text do
    let whitespace_length = Unicode_whitespace.whitespace_byte_length_at text !position in
    if whitespace_length > 0 then (
      if not !previous_was_whitespace then
        Buffer.add_char output_buffer ' ';
      previous_was_whitespace := true;
      position := !position + whitespace_length
    ) else (
      Buffer.add_char output_buffer text.[!position];
      previous_was_whitespace := false;
      incr position
    )
  done;

  Buffer.contents output_buffer

let trim_whitespace text =
  let text_length = String.length text in
  let start_position = ref 0 in
  let should_continue_leading_scan = ref true in

  while !should_continue_leading_scan && !start_position < text_length do
    let whitespace_length = Unicode_whitespace.whitespace_byte_length_at text !start_position in
    if whitespace_length > 0 then
      start_position := !start_position + whitespace_length
    else
      should_continue_leading_scan := false
  done;

  let end_position = ref text_length in
  let should_continue_trailing_scan = ref true in

  while !should_continue_trailing_scan && !end_position > !start_position do
    let potential_character_end = !end_position - 1 in
    let character_start = ref potential_character_end in
    while !character_start > 0 && Char.code text.[!character_start] land 0xC0 = 0x80 do
      decr character_start
    done;
    let whitespace_length = Unicode_whitespace.whitespace_byte_length_at text !character_start in
    if whitespace_length > 0 && !character_start + whitespace_length = !end_position then
      end_position := !character_start
    else
      should_continue_trailing_scan := false
  done;

  if !start_position >= !end_position then
    ""
  else
    String.sub text !start_position (!end_position - !start_position)

let normalize text =
  let paragraphs_after_split = split_on_blank_line_pattern text in
  let processed_paragraphs = List.map (fun paragraph ->
    let after_whitespace_replacement = replace_whitespace_sequences paragraph in
    trim_whitespace after_whitespace_replacement
  ) paragraphs_after_split in

  let non_empty_paragraphs = List.filter (fun paragraph -> String.length paragraph > 0) processed_paragraphs in

  if List.length non_empty_paragraphs = 0 then
    Error Document_is_empty
  else
    let result_buffer = Buffer.create 32 in
    List.iteri (fun paragraph_index paragraph ->
      if paragraph_index > 0 then
        Buffer.add_string result_buffer "\n\n";
      Buffer.add_string result_buffer paragraph
    ) non_empty_paragraphs;
    Buffer.add_char result_buffer '\n';
    Ok (Buffer.contents result_buffer)

let count_words text =
  let trimmed_text = trim_whitespace text in
  if String.length trimmed_text = 0 then
    0
  else
    let word_count = ref 1 in
    let position = ref 0 in
    let currently_in_whitespace = ref false in

    while !position < String.length trimmed_text do
      let whitespace_length = Unicode_whitespace.whitespace_byte_length_at trimmed_text !position in
      if whitespace_length > 0 then (
        currently_in_whitespace := true;
        position := !position + whitespace_length
      ) else (
        if !currently_in_whitespace then
          incr word_count;
        currently_in_whitespace := false;
        incr position
      )
    done;

    !word_count
