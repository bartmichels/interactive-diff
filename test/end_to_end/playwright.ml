type browser = Jv.t
type page = { handle : Jv.t; reported_errors : string list ref }
type rectangle = { left : float; top : float; width : float; height : float }
type 'a attempt = ('a, string) Fut.result

let describe_failure error = Jstr.to_string (Jv.Error.message error)
let attempt ~ok promise = Fut.map (Result.map_error describe_failure) (Fut.of_promise ~ok promise)
let discard_result (_ : Jv.t) = ()

let launch_chromium () =
  let chromium = Jv.get (Node_runtime.require "playwright") "chromium" in
  attempt ~ok:Fun.id (Jv.call chromium "launch" [||])

let close_browser browser = attempt ~ok:discard_result (Jv.call browser "close" [||])

let watch_for_failures handle reported_errors =
  let remember message = reported_errors := message :: !reported_errors in
  let on_page_error =
    Jv.callback ~arity:1 (fun error ->
        remember ("page error: " ^ Jv.to_string (Jv.get error "message")))
  in
  let on_console_message =
    Jv.callback ~arity:1 (fun message ->
        if String.equal (Jv.to_string (Jv.call message "type" [||])) "error" then
          remember ("console error: " ^ Jv.to_string (Jv.call message "text" [||])))
  in
  ignore (Jv.call handle "on" [| Jv.of_string "pageerror"; on_page_error |]);
  ignore (Jv.call handle "on" [| Jv.of_string "console"; on_console_message |])

let open_page browser ~width ~height =
  let viewport = Jv.obj [| ("width", Jv.of_int width); ("height", Jv.of_int height) |] in
  let options = Jv.obj [| ("viewport", viewport) |] in
  Fut.map
    (Result.map (fun handle ->
         let reported_errors = ref [] in
         watch_for_failures handle reported_errors;
         { handle; reported_errors }))
    (attempt ~ok:Fun.id (Jv.call browser "newPage" [| options |]))

let close_page page = attempt ~ok:discard_result (Jv.call page.handle "close" [||])
let reported_page_errors page = List.rev !(page.reported_errors)
let go_to page ~url = attempt ~ok:discard_result (Jv.call page.handle "goto" [| Jv.of_string url |])
let reload page = attempt ~ok:discard_result (Jv.call page.handle "reload" [||])

let resize page ~width ~height =
  let size = Jv.obj [| ("width", Jv.of_int width); ("height", Jv.of_int height) |] in
  attempt ~ok:discard_result (Jv.call page.handle "setViewportSize" [| size |])

let pause page ~milliseconds =
  attempt ~ok:discard_result (Jv.call page.handle "waitForTimeout" [| Jv.of_int milliseconds |])

let wait_until page ~condition ~timeout_milliseconds =
  let options = Jv.obj [| ("timeout", Jv.of_int timeout_milliseconds) |] in
  Fut.map
    (Result.map_error (fun _ -> "timed out waiting for " ^ condition))
    (attempt ~ok:discard_result
       (Jv.call page.handle "waitForFunction" [| Jv.of_string condition; Jv.undefined; options |]))

let choose_file page ~selector ~name ~media_type ~contents =
  let file =
    Jv.obj
      [|
        ("name", Jv.of_string name);
        ("mimeType", Jv.of_string media_type);
        ("buffer", Node_runtime.byte_buffer_of_string contents);
      |]
  in
  attempt ~ok:discard_result (Jv.call page.handle "setInputFiles" [| Jv.of_string selector; file |])

let locator page selector = Jv.call page.handle "locator" [| Jv.of_string selector |]
let click page ~selector = attempt ~ok:discard_result (Jv.call (locator page selector) "click" [||])
let hover page ~selector = attempt ~ok:discard_result (Jv.call (locator page selector) "hover" [||])

let select_option page ~selector ~value =
  attempt ~ok:discard_result
    (Jv.call page.handle "selectOption" [| Jv.of_string selector; Jv.of_string value |])

let move_pointer page ~x ~y =
  attempt ~ok:discard_result
    (Jv.call (Jv.get page.handle "mouse") "move" [| Jv.of_float x; Jv.of_float y |])

let count page ~selector = attempt ~ok:Jv.to_int (Jv.call (locator page selector) "count" [||])

let inner_text page ~selector =
  attempt ~ok:Jv.to_string (Jv.call (locator page selector) "innerText" [||])

let attribute page ~selector ~name =
  attempt ~ok:(Jv.to_option Jv.to_string)
    (Jv.call (locator page selector) "getAttribute" [| Jv.of_string name |])

let bounding_box page ~selector =
  let read box =
    {
      left = Jv.Float.get box "x";
      top = Jv.Float.get box "y";
      width = Jv.Float.get box "width";
      height = Jv.Float.get box "height";
    }
  in
  attempt ~ok:(Jv.to_option read) (Jv.call (locator page selector) "boundingBox" [||])

let evaluate page expression = Jv.call page.handle "evaluate" [| Jv.of_string expression |]
let evaluate_float page expression = attempt ~ok:Jv.to_float (evaluate page expression)
let evaluate_string page expression = attempt ~ok:Jv.to_string (evaluate page expression)
let evaluate_boolean page expression = attempt ~ok:Jv.to_bool (evaluate page expression)
let evaluate_unit page expression = attempt ~ok:discard_result (evaluate page expression)
