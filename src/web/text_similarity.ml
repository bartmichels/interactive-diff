let collapse_whitespace text =
  let text_length = String.length text in
  let buffer = Buffer.create text_length in
  let rec scan position ~inside_whitespace_run =
    if position >= text_length then ()
    else
      match Diff_engine.Utf8.decode_at text ~position with
      | None -> ()
      | Some (codepoint, byte_length) ->
        if Diff_engine.Character_class.is_javascript_whitespace codepoint then (
          if not inside_whitespace_run then Buffer.add_char buffer ' ';
          scan (position + byte_length) ~inside_whitespace_run:true)
        else (
          Buffer.add_string buffer (String.sub text position byte_length);
          scan (position + byte_length) ~inside_whitespace_run:false)
  in
  scan 0 ~inside_whitespace_run:false;
  let collapsed = Buffer.contents buffer in
  let collapsed_length = String.length collapsed in
  let start = if collapsed_length > 0 && Char.equal collapsed.[0] ' ' then 1 else 0 in
  let stop =
    if collapsed_length > start && Char.equal collapsed.[collapsed_length - 1] ' ' then
      collapsed_length - 1
    else collapsed_length
  in
  String.sub collapsed start (stop - start)

let word_count text =
  let collapsed = collapse_whitespace text in
  if String.equal collapsed "" then 0
  else List.length (String.split_on_char ' ' collapsed)

let letter_and_digit_runs text =
  let lowercased = String.lowercase_ascii text in
  let text_length = String.length lowercased in
  let runs = ref [] in
  let run_start = ref None in
  let close_run_at stop =
    match !run_start with
    | None -> ()
    | Some start ->
      runs := String.sub lowercased start (stop - start) :: !runs;
      run_start := None
  in
  let rec scan position =
    if position >= text_length then close_run_at text_length
    else
      match Diff_engine.Utf8.decode_at lowercased ~position with
      | None -> close_run_at position
      | Some (codepoint, byte_length) ->
        if Diff_engine.Character_class.is_letter_or_digit codepoint then (
          if !run_start = None then run_start := Some position;
          scan (position + byte_length))
        else (
          close_run_at position;
          scan (position + byte_length))
  in
  scan 0;
  List.rev !runs

let words_of text = letter_and_digit_runs text

type word_interner = { identifier_by_word : (string, int) Hashtbl.t }
type word_multiset = int array

let create_word_interner () = { identifier_by_word = Hashtbl.create 1024 }

let identifier_of_word interner word =
  match Hashtbl.find_opt interner.identifier_by_word word with
  | Some identifier -> identifier
  | None ->
    let identifier = Hashtbl.length interner.identifier_by_word in
    Hashtbl.add interner.identifier_by_word word identifier;
    identifier

let intern_words_of interner text =
  let identifiers = Array.of_list (List.map (identifier_of_word interner) (words_of text)) in
  Array.sort Int.compare identifiers;
  identifiers

let word_overlap_ratio_of_multisets first_identifiers second_identifiers =
  let first_count = Array.length first_identifiers in
  let second_count = Array.length second_identifiers in
  if first_count = 0 || second_count = 0 then 0.
  else (
    let shared = ref 0 in
    let first_cursor = ref 0 in
    let second_cursor = ref 0 in
    while !first_cursor < first_count && !second_cursor < second_count do
      let first_identifier : int = first_identifiers.(!first_cursor) in
      let second_identifier : int = second_identifiers.(!second_cursor) in
      if Int.equal first_identifier second_identifier then (
        incr shared;
        incr first_cursor;
        incr second_cursor)
      else if first_identifier < second_identifier then incr first_cursor
      else incr second_cursor
    done;
    float_of_int !shared /. float_of_int (Int.max first_count second_count))

let common_prefix_length first second =
  let first_view = Diff_engine.Utf16_view.of_string first in
  let second_view = Diff_engine.Utf16_view.of_string second in
  let limit = Int.min (Diff_engine.Utf16_view.length first_view) (Diff_engine.Utf16_view.length second_view) in
  let rec count index =
    if
      index < limit
      && Diff_engine.Utf16_view.codepoint_at first_view index
         = Diff_engine.Utf16_view.codepoint_at second_view index
    then count (index + 1)
    else index
  in
  count 0

let word_overlap_ratio first_text second_text =
  let interner = create_word_interner () in
  word_overlap_ratio_of_multisets
    (intern_words_of interner first_text)
    (intern_words_of interner second_text)
