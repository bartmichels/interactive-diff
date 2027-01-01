type number_format =
  | Arabic
  | Lowercase_letter
  | Uppercase_letter
  | Lowercase_roman
  | Uppercase_roman

let convert_to_bijective_base_26_letters letter_alphabet number =
  let rec convert_bijective remaining accumulated_result =
    if remaining > 0 then
      let index_in_alphabet = (remaining - 1) mod 26 in
      let current_letter = letter_alphabet.[index_in_alphabet] in
      let quotient = (remaining - 1) / 26 in
      convert_bijective quotient (String.make 1 current_letter ^ accumulated_result)
    else accumulated_result
  in
  convert_bijective number ""

let convert_to_roman_numeral roman_pairs number =
  let rec process_pairs remaining accumulated_result = function
    | [] -> accumulated_result
    | (amount, numeral_string) :: remaining_pairs ->
        let rec apply_current_pair remaining accumulated_result =
          if remaining >= amount then
            apply_current_pair (remaining - amount) (accumulated_result ^ numeral_string)
          else process_pairs remaining accumulated_result remaining_pairs
        in
        apply_current_pair remaining accumulated_result
  in
  process_pairs number "" roman_pairs

let number_format_of_open_document_attribute attribute =
  match attribute with
  | "a" -> Lowercase_letter
  | "A" -> Uppercase_letter
  | "i" -> Lowercase_roman
  | "I" -> Uppercase_roman
  | _ -> Arabic

let format number_format_value number =
  match number_format_value with
  | Arabic -> string_of_int number
  | Lowercase_letter -> convert_to_bijective_base_26_letters "abcdefghijklmnopqrstuvwxyz" number
  | Uppercase_letter -> convert_to_bijective_base_26_letters "ABCDEFGHIJKLMNOPQRSTUVWXYZ" number
  | Lowercase_roman ->
      let lowercase_roman_pairs =
        [
          (1000, "m");
          (900, "cm");
          (500, "d");
          (400, "cd");
          (100, "c");
          (90, "xc");
          (50, "l");
          (40, "xl");
          (10, "x");
          (9, "ix");
          (5, "v");
          (4, "iv");
          (1, "i");
        ]
      in
      convert_to_roman_numeral lowercase_roman_pairs number
  | Uppercase_roman ->
      let uppercase_roman_pairs =
        [
          (1000, "M");
          (900, "CM");
          (500, "D");
          (400, "CD");
          (100, "C");
          (90, "XC");
          (50, "L");
          (40, "XL");
          (10, "X");
          (9, "IX");
          (5, "V");
          (4, "IV");
          (1, "I");
        ]
      in
      convert_to_roman_numeral uppercase_roman_pairs number
