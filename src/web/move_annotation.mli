type entry = {
  position : int;
  text : string;
  direction : string;
  contains_edit : bool;
  word_count : int;
  preview : string;
}

val annotate : root:Brr.El.t -> minimum_words:int -> entry list
val annotate_counterparts : root:Brr.El.t -> minimum_words:int -> canonical:entry list -> unit
