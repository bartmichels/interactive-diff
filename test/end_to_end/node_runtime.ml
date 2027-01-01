external require_module : Jv.t -> Jv.t = "node_require_module"

let require name = require_module (Jv.of_string name)
let process () = Jv.get Jv.global "process"
let command_line_arguments () = Jv.to_list Jv.to_string (Jv.get (process ()) "argv")
let exit_with status = ignore (Jv.call (process ()) "exit" [| Jv.of_int status |])

let byte_buffer_of_string text =
  Jv.call (Jv.get Jv.global "Buffer") "from" [| Jv.of_string text; Jv.of_string "utf8" |]

let absolute_path relative =
  Jv.to_string (Jv.call (require "path") "resolve" [| Jv.of_string relative |])

let log line = ignore (Jv.call (Jv.get Jv.global "console") "log" [| Jv.of_string line |])
