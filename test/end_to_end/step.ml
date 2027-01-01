let patience_milliseconds = 30000
let animation_settling_milliseconds = 450
let event_settling_milliseconds = 150
let alignment_tolerance = 2.

type action = |
type assertion = |
type context = { page : Playwright.page; page_url : string }
type work = context -> (unit, string) Fut.result
type _ t = Act : string * work -> action t | Check : string * work -> assertion t

let describe : type kind. kind t -> string = function
  | Act (description, _) -> description
  | Check (description, _) -> description

let perform : type kind. kind t -> work =
 fun step context ->
  match step with Act (_, work) -> work context | Check (_, work) -> work context

let action description work = Act (description, work)
let assertion description work = Check (description, work)

let javascript_string text =
  let quoted = Buffer.create (String.length text + 2) in
  Buffer.add_char quoted '"';
  String.iter
    (fun character ->
      match character with
      | '"' -> Buffer.add_string quoted "\\\""
      | '\\' -> Buffer.add_string quoted "\\\\"
      | '\n' -> Buffer.add_string quoted "\\n"
      | other -> Buffer.add_char quoted other)
    text;
  Buffer.add_char quoted '"';
  Buffer.contents quoted

let element selector = "document.querySelector(" ^ javascript_string selector ^ ")"

let verify ~what ~equal ~show ~expected reading =
  Fut.map
    (function
      | Error message -> Error message
      | Ok actual ->
          if equal actual expected then Ok ()
          else Error (what ^ ": expected " ^ show expected ^ " but found " ^ show actual))
    reading

let show_string text = javascript_string text
let show_optional_string = function None -> "nothing" | Some text -> javascript_string text
let show_int = string_of_int
let show_bool = string_of_bool

let media_type_of name =
  if Filename.check_suffix (String.lowercase_ascii name) ".odt" then
    "application/vnd.oasis.opendocument.text"
  else "text/plain"

let wait_for context condition =
  Playwright.wait_until context.page ~condition ~timeout_milliseconds:patience_milliseconds

let comparison_is_rendered =
  "!document.querySelector(\".busy\") && !!document.querySelector(\".wikEdDiffFragment\")"

let picker_is_rendered = "!!document.querySelector(\".pane-placeholder\")"

let open_comparison ~fragment =
  action ("open the page at #" ^ fragment) (fun context ->
      let open Fut.Result_syntax in
      let* () = Playwright.go_to context.page ~url:(context.page_url ^ "#" ^ fragment) in
      wait_for context picker_is_rendered)

let reload_comparison =
  action "reload the page" (fun context ->
      let open Fut.Result_syntax in
      let* () = Playwright.reload context.page in
      Playwright.pause context.page ~milliseconds:event_settling_milliseconds)

let choose_file ~input_selector ~label_selector ~role ~name ~contents =
  action
    ("choose " ^ name ^ " as the " ^ role ^ " version")
    (fun context ->
      let open Fut.Result_syntax in
      let* () =
        Playwright.choose_file context.page ~selector:input_selector ~name
          ~media_type:(media_type_of name) ~contents
      in
      wait_for context ("!/^Reading /.test(" ^ element label_selector ^ ".textContent)"))

let choose_old_file ~name ~contents =
  choose_file ~input_selector:"#inputOld" ~label_selector:"#nameOld" ~role:"old" ~name ~contents

let choose_new_file ~name ~contents =
  choose_file ~input_selector:"#inputNew" ~label_selector:"#nameNew" ~role:"new" ~name ~contents

let await_comparison =
  action "wait for the comparison to render" (fun context ->
      let open Fut.Result_syntax in
      let* () = wait_for context comparison_is_rendered in
      Playwright.pause context.page ~milliseconds:event_settling_milliseconds)

let await_picker =
  action "wait for the file pickers to render" (fun context -> wait_for context picker_is_rendered)

let click selector =
  action ("click " ^ selector) (fun context ->
      let open Fut.Result_syntax in
      let* () = Playwright.click context.page ~selector in
      Playwright.pause context.page ~milliseconds:event_settling_milliseconds)

let segment_selector ~group ~value =
  "#" ^ group ^ " .segment[data-value=" ^ javascript_string value ^ "]"

let choose_segment ~group ~value =
  action
    ("set " ^ group ^ " to " ^ value)
    (fun context ->
      let open Fut.Result_syntax in
      let* () = Playwright.click context.page ~selector:(segment_selector ~group ~value) in
      Playwright.pause context.page ~milliseconds:event_settling_milliseconds)

let choose_sensitivity value =
  action ("set the move sensitivity to " ^ value) (fun context ->
      let open Fut.Result_syntax in
      let* () = Playwright.select_option context.page ~selector:"#settingSensitivity" ~value in
      Playwright.pause context.page ~milliseconds:event_settling_milliseconds)

let hover selector =
  action ("hover " ^ selector) (fun context ->
      let open Fut.Result_syntax in
      let* () = Playwright.hover context.page ~selector in
      Playwright.pause context.page ~milliseconds:event_settling_milliseconds)

let move_pointer_off_the_panes =
  action "move the pointer away from the panes" (fun context ->
      let open Fut.Result_syntax in
      let* () = Playwright.move_pointer context.page ~x:2. ~y:2. in
      Playwright.pause context.page ~milliseconds:event_settling_milliseconds)

let resize ~width ~height =
  action (Printf.sprintf "resize the window to %dx%d" width height) (fun context ->
      let open Fut.Result_syntax in
      let* () = Playwright.resize context.page ~width ~height in
      Playwright.pause context.page ~milliseconds:animation_settling_milliseconds)

let scroll ~selector ~to_top =
  action (Printf.sprintf "scroll %s to %d" selector to_top) (fun context ->
      let open Fut.Result_syntax in
      let* () =
        Playwright.evaluate_unit context.page
          (element selector ^ ".scrollTop = " ^ string_of_int to_top)
      in
      Playwright.pause context.page ~milliseconds:animation_settling_milliseconds)

let settle_animations =
  action "let the transitions finish" (fun context ->
      Playwright.pause context.page ~milliseconds:animation_settling_milliseconds)

let element_count selector expected =
  assertion (Printf.sprintf "%s appears %d times" selector expected) (fun context ->
      verify ~what:("count of " ^ selector) ~equal:Int.equal ~show:show_int ~expected
        (Playwright.count context.page ~selector))

let text_of selector expected =
  assertion
    (Printf.sprintf "%s reads %s" selector (javascript_string expected))
    (fun context ->
      verify ~what:("text of " ^ selector) ~equal:String.equal ~show:show_string ~expected
        (Playwright.inner_text context.page ~selector))

let contains ~needle text =
  let needle_length = String.length needle in
  let limit = String.length text - needle_length in
  let rec search position =
    position <= limit
    && (String.equal (String.sub text position needle_length) needle || search (position + 1))
  in
  needle_length = 0 || search 0

let text_of_contains selector expected =
  assertion
    (Printf.sprintf "%s contains %s" selector (javascript_string expected))
    (fun context ->
      Fut.map
        (function
          | Error message -> Error message
          | Ok actual ->
              if contains ~needle:expected actual then Ok ()
              else
                Error
                  ("text of "
                  ^ selector
                  ^ ": expected it to contain "
                  ^ javascript_string expected
                  ^ " but found "
                  ^ javascript_string actual))
        (Playwright.inner_text context.page ~selector))

let text_length_of_is_below selector limit =
  assertion (Printf.sprintf "%s holds fewer than %d characters" selector limit) (fun context ->
      Fut.map
        (function
          | Error message -> Error message
          | Ok actual ->
              if String.length actual < limit then Ok ()
              else
                Error
                  (Printf.sprintf "text of %s: expected fewer than %d characters but found %d"
                     selector limit (String.length actual)))
        (Playwright.inner_text context.page ~selector))

let text_length_of_is_above selector floor =
  assertion (Printf.sprintf "%s holds more than %d characters" selector floor) (fun context ->
      Fut.map
        (function
          | Error message -> Error message
          | Ok actual ->
              if String.length actual > floor then Ok ()
              else
                Error
                  (Printf.sprintf "text of %s: expected more than %d characters but found %d"
                     selector floor (String.length actual)))
        (Playwright.inner_text context.page ~selector))

let attribute_of ~selector ~name expected =
  assertion
    (Printf.sprintf "%s has %s = %s" selector name (show_optional_string expected))
    (fun context ->
      verify
        ~what:(name ^ " of " ^ selector)
        ~equal:(Option.equal String.equal) ~show:show_optional_string ~expected
        (Playwright.attribute context.page ~selector ~name))

let has_class ~selector class_name expected =
  assertion
    (Printf.sprintf "%s %s the class %s" selector
       (if expected then "carries" else "does not carry")
       class_name)
    (fun context ->
      verify
        ~what:(selector ^ " carrying " ^ class_name)
        ~equal:Bool.equal ~show:show_bool ~expected
        (Playwright.evaluate_boolean context.page
           (element selector ^ ".classList.contains(" ^ javascript_string class_name ^ ")")))

let body_has_class class_name expected =
  assertion
    (Printf.sprintf "the body %s the class %s"
       (if expected then "carries" else "does not carry")
       class_name)
    (fun context ->
      verify
        ~what:("the body carrying " ^ class_name)
        ~equal:Bool.equal ~show:show_bool ~expected
        (Playwright.evaluate_boolean context.page
           ("document.body.classList.contains(" ^ javascript_string class_name ^ ")")))

let selected_segment ~group expected =
  assertion (Printf.sprintf "%s is set to %s" group expected) (fun context ->
      verify
        ~what:("the selected segment of " ^ group)
        ~equal:String.equal ~show:show_string ~expected
        (Playwright.evaluate_string context.page
           (element ("#" ^ group ^ " .segment.is-selected") ^ ".dataset.value")))

let sensitivity_is expected =
  assertion ("the move sensitivity is " ^ expected) (fun context ->
      verify ~what:"the move sensitivity" ~equal:String.equal ~show:show_string ~expected
        (Playwright.evaluate_string context.page (element "#settingSensitivity" ^ ".value")))

let url_fragment_is expected =
  assertion ("the address ends in #" ^ expected) (fun context ->
      verify ~what:"the address fragment" ~equal:String.equal ~show:show_string
        ~expected:("#" ^ expected)
        (Playwright.evaluate_string context.page "location.hash"))

let both_boxes context first second =
  let open Fut.Result_syntax in
  let* one = Playwright.bounding_box context.page ~selector:first in
  let* other = Playwright.bounding_box context.page ~selector:second in
  match (one, other) with
  | Some one, Some other -> Fut.ok (one, other)
  | None, _ -> Fut.error (first ^ " is not laid out")
  | _, None -> Fut.error (second ^ " is not laid out")

let vertical_centre (box : Playwright.rectangle) = box.top +. (box.height /. 2.)
let horizontal_centre (box : Playwright.rectangle) = box.left +. (box.width /. 2.)
let bottom (box : Playwright.rectangle) = box.top +. box.height
let top_edge (box : Playwright.rectangle) = box.top
let left_edge (box : Playwright.rectangle) = box.left
let right (box : Playwright.rectangle) = box.left +. box.width

let centred_vertically_in ~selector container =
  assertion
    (selector ^ " sits at the vertical centre of " ^ container)
    (fun context ->
      Fut.map
        (fun outcome ->
          Result.bind outcome (fun (inner, outer) ->
              let drift = Float.abs (vertical_centre inner -. vertical_centre outer) in
              if drift <= alignment_tolerance then Ok ()
              else
                Error
                  (Printf.sprintf "%s is %.1fpx off the vertical centre of %s" selector drift
                     container)))
        (both_boxes context selector container))

let centred_horizontally_in ~selector container =
  assertion
    (selector ^ " sits at the horizontal centre of " ^ container)
    (fun context ->
      Fut.map
        (fun outcome ->
          Result.bind outcome (fun (inner, outer) ->
              let drift = Float.abs (horizontal_centre inner -. horizontal_centre outer) in
              if drift <= alignment_tolerance then Ok ()
              else
                Error
                  (Printf.sprintf "%s is %.1fpx off the horizontal centre of %s" selector drift
                     container)))
        (both_boxes context selector container))

let sits_between_vertically ~selector ~above ~below =
  assertion
    (selector ^ " sits between " ^ above ^ " and " ^ below)
    (fun context ->
      let open Fut.Result_syntax in
      let* first, second = both_boxes context above below in
      let* target = Playwright.bounding_box context.page ~selector in
      match target with
      | None -> Fut.error (selector ^ " is not laid out")
      | Some target ->
          let centre = vertical_centre target in
          if centre >= bottom first && centre <= top_edge second then Fut.ok ()
          else
            Fut.error
              (Printf.sprintf "%s is centred at y=%.1f, outside the gap from %.1f to %.1f" selector
                 centre (bottom first) (top_edge second)))

let sits_between_horizontally ~selector ~left ~right:right_selector =
  assertion
    (selector ^ " sits between " ^ left ^ " and " ^ right_selector)
    (fun context ->
      let open Fut.Result_syntax in
      let* first, second = both_boxes context left right_selector in
      let* target = Playwright.bounding_box context.page ~selector in
      match target with
      | None -> Fut.error (selector ^ " is not laid out")
      | Some target ->
          let centre = horizontal_centre target in
          if centre >= right first && centre <= left_edge second then Fut.ok ()
          else
            Fut.error
              (Printf.sprintf "%s is centred at x=%.1f, outside the gap from %.1f to %.1f" selector
                 centre (right first) (left_edge second)))

let panes_are_side_by_side =
  assertion "the panes sit side by side" (fun context ->
      let open Fut.Result_syntax in
      let* older, newer = both_boxes context "#paneOld" "#paneNew" in
      if
        Float.abs (top_edge older -. top_edge newer) <= alignment_tolerance
        && left_edge older < left_edge newer
      then Fut.ok ()
      else
        Fut.error
          (Printf.sprintf "the old pane is at (%.1f, %.1f) and the new pane at (%.1f, %.1f)"
             (left_edge older) (top_edge older) (left_edge newer) (top_edge newer)))

let panes_are_stacked =
  assertion "the panes are stacked" (fun context ->
      let open Fut.Result_syntax in
      let* older, newer = both_boxes context "#paneOld" "#paneNew" in
      if
        Float.abs (left_edge older -. left_edge newer) <= alignment_tolerance
        && top_edge older < top_edge newer
      then Fut.ok ()
      else
        Fut.error
          (Printf.sprintf "the old pane is at (%.1f, %.1f) and the new pane at (%.1f, %.1f)"
             (left_edge older) (top_edge older) (left_edge newer) (top_edge newer)))

let scroll_top_of selector context =
  Playwright.evaluate_float context.page (element selector ^ ".scrollTop")

let scroll_top_of_is_near ~selector expected ~tolerance =
  assertion (Printf.sprintf "%s is scrolled to about %d" selector expected) (fun context ->
      Fut.map
        (fun outcome ->
          Result.bind outcome (fun actual ->
              if Float.abs (actual -. float_of_int expected) <= float_of_int tolerance then Ok ()
              else
                Error
                  (Printf.sprintf "%s is scrolled to %.0f, not within %d of %d" selector actual
                     tolerance expected)))
        (scroll_top_of selector context))

let scroll_top_of_is ~selector expected =
  assertion (Printf.sprintf "%s is scrolled to %d" selector expected) (fun context ->
      verify
        ~what:("the scroll position of " ^ selector)
        ~equal:Float.equal ~show:(Printf.sprintf "%.0f") ~expected:(float_of_int expected)
        (scroll_top_of selector context))

let scroll_top_of_is_beyond ~selector floor =
  assertion (Printf.sprintf "%s is scrolled past %d" selector floor) (fun context ->
      Fut.map
        (fun outcome ->
          Result.bind outcome (fun actual ->
              if actual > float_of_int floor then Ok ()
              else
                Error
                  (Printf.sprintf "%s is scrolled to %.0f, which is not past %d" selector actual
                     floor)))
        (scroll_top_of selector context))

let nothing_went_wrong =
  assertion "the browser reported no errors" (fun context ->
      match Playwright.reported_page_errors context.page with
      | [] -> Fut.ok ()
      | failures -> Fut.error (String.concat "; " failures))
