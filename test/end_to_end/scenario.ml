type labelled_work = { label : string; work : Step.context -> (unit, string) Fut.result }
type phase = { title : string; work_in_order : labelled_work list }
type t = { name : string; width : int; height : int; phases : phase list }

let labelled prefix step = { label = prefix ^ Step.describe step; work = Step.perform step }

let phase title ~act ~expect =
  {
    title;
    work_in_order = List.map (labelled "") act @ List.map (labelled "expecting that ") expect;
  }

let define name ~width ~height phases = { name; width; height; phases }
let name scenario = scenario.name
let width scenario = scenario.width
let height scenario = scenario.height

let rec run_in_order context = function
  | [] -> Fut.ok ()
  | step :: remaining ->
      Fut.bind (step.work context) (function
        | Error message -> Fut.error (step.label ^ " — " ^ message)
        | Ok () -> run_in_order context remaining)

let rec run_phases context = function
  | [] -> Fut.ok ()
  | phase :: remaining ->
      Fut.bind (run_in_order context phase.work_in_order) (function
        | Error message -> Fut.error (phase.title ^ ": " ^ message)
        | Ok () -> run_phases context remaining)

let run scenario context = run_phases context scenario.phases
