let chrome_retraction_threshold = 24.

let chrome_is_hidden = ref false
let chrome_scroll_travel = ref 0.
let driving_container = ref None
let driving_deadline = ref 0.

type scroll_position_entry = Brr.El.t * float ref

let scroll_position_tracking : scroll_position_entry list ref = ref []

let elements_are_equal element_a element_b =
  Jv.strict_equal (Brr.El.to_jv element_a) (Brr.El.to_jv element_b)

let set_hidden hidden =
  chrome_scroll_travel := 0.;
  if !chrome_is_hidden = hidden then ()
  else begin
    chrome_is_hidden := hidden;
    let body = Brr.Document.body Brr.G.document in
    Brr.El.set_class (Jstr.v "chrome-hidden") hidden body
  end

let reveal () =
  set_hidden false

let driving_grace_milliseconds = 200.

let take_over_driving container ~now =
  driving_container := Some container;
  driving_deadline := now +. driving_grace_milliseconds;
  true

let container_drives_reveal (elements : Page_elements.t) (container : Brr.El.t) =
  let hovered_pane_decides =
    match Ui_state.hovered_pane () with
    | Some pane when not (elements_are_equal container elements.Page_elements.diff_output) ->
      Some (elements_are_equal pane container)
    | _ -> None
  in
  match hovered_pane_decides with
  | Some decision -> decision
  | None ->
    let now = Dom_extras.performance_now () in
    let another_container_still_holds_the_lock =
      match !driving_container with
      | Some existing_container ->
        (not (elements_are_equal existing_container container)) && now < !driving_deadline
      | None -> false
    in
    if another_container_still_holds_the_lock then false else take_over_driving container ~now

let sync_scroll_baselines (elements : Page_elements.t) =
  let containers = [elements.Page_elements.pane_old; elements.Page_elements.pane_new; elements.Page_elements.diff_output] in
  let updated_tracking = ref [] in
  List.iter (fun container ->
    let scroll_top_value = Dom_extras.scroll_top container in
    updated_tracking := (container, ref scroll_top_value) :: !updated_tracking
  ) containers;
  scroll_position_tracking := List.rev !updated_tracking

let get_tracked_scroll_top container =
  match List.find_opt (fun (tracked_container, _) -> elements_are_equal container tracked_container) !scroll_position_tracking with
  | Some (_, scroll_top_ref) -> !scroll_top_ref
  | None -> 0.

let remember_scroll_top (container : Brr.El.t) =
  let current_scroll_top = Dom_extras.scroll_top container in
  let existing_entry = List.find_opt (fun (tracked_container, _) -> elements_are_equal container tracked_container) !scroll_position_tracking in
  match existing_entry with
  | Some (_, scroll_top_ref) -> scroll_top_ref := current_scroll_top
  | None -> scroll_position_tracking := (container, ref current_scroll_top) :: !scroll_position_tracking

let update_reveal_from_scroll (container : Brr.El.t) =
  let previous = get_tracked_scroll_top container in
  let current = Dom_extras.scroll_top container in
  remember_scroll_top container;
  if Ui_state.chrome_updates_are_suspended () then ()
  else begin
    if current <= 0. then
      set_hidden false
    else if current >= Dom_extras.scroll_height container -. Dom_extras.client_height container -. 1. then
      ()
    else begin
      let delta = current -. previous in
      if delta = 0. then ()
      else begin
        let delta_is_positive = delta > 0. in
        let travel_is_positive = !chrome_scroll_travel >= 0. in
        if not (Bool.equal delta_is_positive travel_is_positive) then
          chrome_scroll_travel := 0.;
        chrome_scroll_travel := !chrome_scroll_travel +. delta;
        if !chrome_scroll_travel >= chrome_retraction_threshold then
          set_hidden true
        else if !chrome_scroll_travel <= -.chrome_retraction_threshold then
          set_hidden false
      end
    end
  end
