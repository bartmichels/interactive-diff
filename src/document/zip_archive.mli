type compression =
  | Stored
  | Deflated

type entry = private
  { name : string
  ; compression : compression
  ; compressed_bytes : string
  }

exception Malformed_archive of string

val read_entries : archive:string -> wanted_names:string list -> entry list
