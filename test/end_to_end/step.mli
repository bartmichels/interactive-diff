type action
type assertion
type context = { page : Playwright.page; page_url : string }
type 'kind t

val describe : 'kind t -> string
val perform : 'kind t -> context -> (unit, string) Fut.result
val open_comparison : fragment:string -> action t
val reload_comparison : action t
val choose_old_file : name:string -> contents:string -> action t
val choose_new_file : name:string -> contents:string -> action t
val await_comparison : action t
val await_picker : action t
val click : string -> action t
val choose_segment : group:string -> value:string -> action t
val choose_sensitivity : string -> action t
val hover : string -> action t
val move_pointer_off_the_panes : action t
val resize : width:int -> height:int -> action t
val scroll : selector:string -> to_top:int -> action t
val settle_animations : action t
val element_count : string -> int -> assertion t
val text_of : string -> string -> assertion t
val text_of_contains : string -> string -> assertion t
val text_length_of_is_below : string -> int -> assertion t
val text_length_of_is_above : string -> int -> assertion t
val attribute_of : selector:string -> name:string -> string option -> assertion t
val has_class : selector:string -> string -> bool -> assertion t
val body_has_class : string -> bool -> assertion t
val selected_segment : group:string -> string -> assertion t
val sensitivity_is : string -> assertion t
val url_fragment_is : string -> assertion t
val centred_vertically_in : selector:string -> string -> assertion t
val centred_horizontally_in : selector:string -> string -> assertion t
val sits_between_vertically : selector:string -> above:string -> below:string -> assertion t
val sits_between_horizontally : selector:string -> left:string -> right:string -> assertion t
val panes_are_side_by_side : assertion t
val panes_are_stacked : assertion t
val scroll_top_of_is_near : selector:string -> int -> tolerance:int -> assertion t
val scroll_top_of_is : selector:string -> int -> assertion t
val scroll_top_of_is_beyond : selector:string -> int -> assertion t
val nothing_went_wrong : assertion t
