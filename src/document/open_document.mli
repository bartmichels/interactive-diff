exception Unreadable_document of string

val extract_text : content_xml:string -> styles_xml:string option -> string
