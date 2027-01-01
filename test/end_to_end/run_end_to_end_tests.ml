let page_url_from_arguments () =
  match List.rev (Node_runtime.command_line_arguments ()) with
  | path :: _ when not (String.equal path "") -> "file://" ^ Node_runtime.absolute_path path
  | _ -> failwith "expected the path of the page to test"

let report outcome scenario detail =
  Node_runtime.log (Printf.sprintf "%s  %s%s" outcome (Scenario.name scenario) detail)

let run_scenario browser ~page_url scenario =
  let open Fut.Syntax in
  let* opened =
    Playwright.open_page browser ~width:(Scenario.width scenario) ~height:(Scenario.height scenario)
  in
  match opened with
  | Error message ->
      report "FAIL" scenario ("\n        could not open a page — " ^ message);
      Fut.return false
  | Ok page -> (
      let* outcome = Scenario.run scenario { Step.page; page_url } in
      let* (_ : (unit, string) result) = Playwright.close_page page in
      match outcome with
      | Ok () ->
          report "ok  " scenario "";
          Fut.return true
      | Error message ->
          report "FAIL" scenario ("\n        " ^ message);
          Fut.return false)

let rec run_each browser ~page_url ~failures = function
  | [] -> Fut.return failures
  | scenario :: remaining ->
      let open Fut.Syntax in
      let* passed = run_scenario browser ~page_url scenario in
      run_each browser ~page_url ~failures:(if passed then failures else failures + 1) remaining

let () =
  let page_url = page_url_from_arguments () in
  let open Fut.Syntax in
  Fut.await
    (let* launched = Playwright.launch_chromium () in
     match launched with
     | Error message -> Fut.return (Error message)
     | Ok browser ->
         let* failures = run_each browser ~page_url ~failures:0 Page_scenarios.all in
         let* (_ : (unit, string) result) = Playwright.close_browser browser in
         Node_runtime.log
           (Printf.sprintf "%d scenarios, %d failed" (List.length Page_scenarios.all) failures);
         Fut.return (if failures = 0 then Ok () else Error "end to end scenarios failed"))
    (function
      | Ok () -> Node_runtime.exit_with 0
      | Error message ->
          Node_runtime.log message;
          Node_runtime.exit_with 1)
