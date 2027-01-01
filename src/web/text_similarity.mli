val collapse_whitespace : string -> string
val word_count : string -> int

type word_interner
type word_multiset

val create_word_interner : unit -> word_interner
val intern_words_of : word_interner -> string -> word_multiset
val word_overlap_ratio_of_multisets : word_multiset -> word_multiset -> float
val word_overlap_ratio : string -> string -> float
val common_prefix_length : string -> string -> int
