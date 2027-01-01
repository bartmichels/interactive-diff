let normalized_text_is text =
  match Document_text.Plain_text.normalize text with
  | Ok normalized -> normalized
  | Error Document_text.Plain_text.Document_is_empty -> "<empty>"

let check_normalization ~description ~input ~expected () =
  Alcotest.(check string) description expected (normalized_text_is input)

let check_word_count ~description ~input ~expected () =
  Alcotest.(check int) description expected (Document_text.Plain_text.count_words input)

let normalization_tests =
  [
    ( "a single paragraph keeps its words",
      `Quick,
      check_normalization ~description:"single paragraph" ~input:"hello" ~expected:"hello\n" );
    ( "runs of blanks collapse to one space",
      `Quick,
      check_normalization ~description:"collapsed blanks" ~input:"hello    there\tfriend"
        ~expected:"hello there friend\n" );
    ( "a blank line separates paragraphs and the remainder survives",
      `Quick,
      check_normalization ~description:"two paragraphs"
        ~input:"first paragraph\n\nsecond paragraph\n\nthird paragraph"
        ~expected:"first paragraph\n\nsecond paragraph\n\nthird paragraph\n" );
    ( "leading and trailing whitespace is trimmed per paragraph",
      `Quick,
      check_normalization ~description:"trimmed" ~input:"   padded words   \n\n   more words   "
        ~expected:"padded words\n\nmore words\n" );
    ( "a non breaking space collapses like an ordinary blank",
      `Quick,
      check_normalization ~description:"non breaking space" ~input:"hello\xc2\xa0\xc2\xa0there"
        ~expected:"hello there\n" );
    ( "an ideographic space collapses like an ordinary blank",
      `Quick,
      check_normalization ~description:"ideographic space" ~input:"hello\xe3\x80\x80there"
        ~expected:"hello there\n" );
    ( "multi byte letters pass through untouched",
      `Quick,
      check_normalization ~description:"accented letters" ~input:"caf\xc3\xa9 na\xc3\xafve"
        ~expected:"caf\xc3\xa9 na\xc3\xafve\n" );
    ( "a document of only whitespace is reported as empty",
      `Quick,
      check_normalization ~description:"empty" ~input:"   \n\n  \t " ~expected:"<empty>" );
  ]

let word_count_tests =
  [
    ( "an empty document has no words",
      `Quick,
      check_word_count ~description:"empty" ~input:"" ~expected:0 );
    ( "whitespace only has no words",
      `Quick,
      check_word_count ~description:"blank" ~input:"  \n\t " ~expected:0 );
    ( "words are separated by any whitespace run",
      `Quick,
      check_word_count ~description:"three words" ~input:"  one   two\n\nthree  " ~expected:3 );
    ( "a non breaking space separates words",
      `Quick,
      check_word_count ~description:"two words" ~input:"one\xc2\xa0two" ~expected:2 );
  ]

let ordinal_tests =
  let check_format ~description ~number_format ~number ~expected () =
    Alcotest.(check string) description expected (Document_text.Ordinal.format number_format number)
  in
  [
    ( "arabic numbering",
      `Quick,
      check_format ~description:"arabic" ~number_format:Arabic ~number:42 ~expected:"42" );
    ( "lowercase letters wrap bijectively",
      `Quick,
      check_format ~description:"twenty seven" ~number_format:Lowercase_letter ~number:27
        ~expected:"aa" );
    ( "uppercase letters reach the end of the alphabet",
      `Quick,
      check_format ~description:"twenty six" ~number_format:Uppercase_letter ~number:26
        ~expected:"Z" );
    ( "lowercase roman numerals use subtractive pairs",
      `Quick,
      check_format ~description:"nineteen eighty four" ~number_format:Lowercase_roman ~number:1984
        ~expected:"mcmlxxxiv" );
    ( "uppercase roman numerals use subtractive pairs",
      `Quick,
      check_format ~description:"forty nine" ~number_format:Uppercase_roman ~number:49
        ~expected:"XLIX" );
  ]

let character_class_tests =
  let check_letter ~description ~codepoint ~expected () =
    Alcotest.(check bool)
      description expected
      (Diff_engine.Character_class.is_letter_or_digit codepoint)
  in
  [
    ( "ascii letters are letters",
      `Quick,
      check_letter ~description:"a" ~codepoint:0x61 ~expected:true );
    ("digits are letters", `Quick, check_letter ~description:"zero" ~codepoint:0x30 ~expected:true);
    ( "an accented letter is a letter",
      `Quick,
      check_letter ~description:"e acute" ~codepoint:0xE9 ~expected:true );
    ( "a space is not a letter",
      `Quick,
      check_letter ~description:"space" ~codepoint:0x20 ~expected:false );
    ( "a combining mark is not a letter in this table",
      `Quick,
      check_letter ~description:"combining acute" ~codepoint:0x0301 ~expected:false );
    ( "a cjk ideograph is a letter",
      `Quick,
      check_letter ~description:"cjk" ~codepoint:0x4E00 ~expected:true );
  ]

let () =
  Alcotest.run "interactive diff"
    [
      ("plain text normalization", normalization_tests);
      ("word counting", word_count_tests);
      ("ordinal formatting", ordinal_tests);
      ("character classes", character_class_tests);
      ("token store", Token_store_test.tests);
      ("lexers against the javascript oracle", Lexer_oracle.tests);
      ("the diff engine against the javascript oracle", Diff_oracle.tests);
    ]
