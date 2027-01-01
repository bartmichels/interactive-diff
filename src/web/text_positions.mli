type position = { node : Brr.El.t; offset : int }

type collected = { normalized : Jstr.t; positions : position array }

type sync_line = { text : Jstr.t; start_position : position; end_position : position }

val is_whitespace_code_unit : Jstr.t -> bool
val collect : root:Brr.El.t -> collected
val first_at_or_after_caret : collected -> caret_node:Brr.El.t -> caret_offset:int -> int
val locate_phrase : root:Brr.El.t -> phrase:Jstr.t -> Brr.Range.t option
val collect_sync_lines : root:Brr.El.t -> sync_line list
