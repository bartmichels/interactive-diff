type phase
type t

val phase : string -> act:Step.action Step.t list -> expect:Step.assertion Step.t list -> phase
val define : string -> width:int -> height:int -> phase list -> t
val name : t -> string
val width : t -> int
val height : t -> int
val run : t -> Step.context -> (unit, string) Fut.result
