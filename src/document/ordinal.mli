type number_format =
  | Arabic
  | Lowercase_letter
  | Uppercase_letter
  | Lowercase_roman
  | Uppercase_roman

val number_format_of_open_document_attribute : string -> number_format
val format : number_format -> int -> string
