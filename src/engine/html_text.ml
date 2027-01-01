let escape text =
  let result = Buffer.create (String.length text) in
  for index = 0 to String.length text - 1 do
    match text.[index] with
    | '&' -> Buffer.add_string result "&amp;"
    | '<' -> Buffer.add_string result "&lt;"
    | '>' -> Buffer.add_string result "&gt;"
    | '"' -> Buffer.add_string result "&quot;"
    | character -> Buffer.add_char result character
  done;
  Buffer.contents result

let mark_up_blanks ~highlight text =
  let result = Buffer.create (String.length text * 2) in
  for index = 0 to String.length text - 1 do
    match text.[index] with
    | ' ' when highlight ->
        Buffer.add_string result
          "<span class=\"wikEdDiffSpace\"><span class=\"wikEdDiffSpaceSymbol\"></span> </span>"
    | '\n' when highlight -> Buffer.add_string result "<span class=\"wikEdDiffNewline\">\n</span>"
    | '\t' ->
        Buffer.add_string result
          "<span class=\"wikEdDiffTab\"><span class=\"wikEdDiffTabSymbol\"></span>\t</span>"
    | character -> Buffer.add_char result character
  done;
  Buffer.contents result

let shorten_title title =
  let is_continuation_byte byte_value = Char.code byte_value land 0xC0 = 0x80 in
  let title_to_process =
    if String.length title > 512 then
      let start_keep_length = 512 - 7 - 128 in
      let gap_string = " [...] " in
      let end_start_position = String.length title - 128 in

      let rec find_start_boundary position =
        if position >= String.length title then String.length title
        else if is_continuation_byte title.[position] then find_start_boundary (position + 1)
        else position
      in

      let rec find_end_boundary position =
        if position < 0 then 0
        else if is_continuation_byte title.[position] then find_end_boundary (position - 1)
        else position + 1
      in

      let start_cut_position = find_start_boundary start_keep_length in
      let end_cut_position = find_end_boundary (end_start_position - 1) in

      let before_part = String.sub title 0 start_cut_position in
      let after_part = String.sub title end_cut_position (String.length title - end_cut_position) in
      before_part ^ gap_string ^ after_part
    else title
  in

  let replace_all ~old_string ~new_string source =
    let old_length = String.length old_string in
    if old_length = 0 then source
    else
      let result = Buffer.create (String.length source) in
      let rec loop position =
        if position >= String.length source then ()
        else if
          position + old_length <= String.length source
          && String.sub source position old_length = old_string
        then (
          Buffer.add_string result new_string;
          loop (position + old_length))
        else (
          Buffer.add_char result source.[position];
          loop (position + 1))
      in
      loop 0;
      Buffer.contents result
  in

  let escaped = escape title_to_process in
  let with_nbsp_tabs = replace_all ~old_string:"\t" ~new_string:"&nbsp;&nbsp;" escaped in
  let with_nbsp_spaces = replace_all ~old_string:"  " ~new_string:"&nbsp;&nbsp;" with_nbsp_tabs in
  with_nbsp_spaces
