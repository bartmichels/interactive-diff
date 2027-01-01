let utf16_length text =
  let text_length = String.length text in
  let rec count position accumulated =
    if position >= text_length then accumulated
    else
      match Utf8.decode_at text ~position with
      | None -> accumulated
      | Some (codepoint, byte_length) ->
          let code_units = if codepoint > 0xFFFF then 2 else 1 in
          count (position + byte_length) (accumulated + code_units)
  in
  count 0 0

let word_count text = List.length (Word_lexer.word_run_spans text)
