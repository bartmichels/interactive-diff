type normalization_error = Document_is_empty

val normalize : string -> (string, normalization_error) result
val count_words : string -> int
