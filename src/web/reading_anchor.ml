type t = { phrase : Jstr.t; offset_from_top : float }

let rendered_new_side_container elements =
  if not (Ui_state.comparison_is_rendered ()) then None
  else if
    not (Brr.El.class' (Jstr.v "is-hidden") elements.Page_elements.panes)
    && Option.is_some
         (Dom_extras.first_element_child elements.Page_elements.pane_new)
  then
    Some elements.Page_elements.pane_new
  else if Option.is_some
            (Dom_extras.first_element_child elements.Page_elements.diff_output)
  then
    Some elements.Page_elements.diff_output
  else
    None

let javascript_round value = Float.floor (value +. 0.5)

let capture elements =
  match rendered_new_side_container elements with
  | None -> None
  | Some container ->
      let container_rectangle = Dom_extras.bounding_rectangle container in
      let padding_top = Dom_extras.computed_padding_top container in
      let anchor_y =
        container_rectangle.Dom_extras.top +. padding_top +. 10.
      in
      if anchor_y < 0. || anchor_y > Dom_extras.window_inner_height ()
      then None
      else
        let caret_x =
          container_rectangle.Dom_extras.left
          +. (container_rectangle.Dom_extras.width /. 2.)
        in
        match Dom_extras.caret_at_point ~x:caret_x ~y:anchor_y with
        | None -> None
        | Some (caret_node, caret_offset) ->
            if not (Brr.El.is_txt caret_node) then None
            else if not (Dom_extras.contains container caret_node) then None
            else
              let collected =
                Text_positions.collect ~root:container
              in
              let index =
                Text_positions.first_at_or_after_caret collected
                  ~caret_node ~caret_offset
              in
              if index = -1 then None
              else
                let normalized = collected.Text_positions.normalized in
                let phrase_end = Int.min (index + 90) (Jstr.length normalized) in
                let phrase =
                  Jstr.trim
                    (Jstr.slice ~start:index ~stop:phrase_end normalized)
                in
                if Jstr.length phrase < 12 then None
                else
                  let offset_from_top =
                    anchor_y -. container_rectangle.Dom_extras.top
                  in
                  Some { phrase; offset_from_top }

let restore elements captured_anchor =
  match captured_anchor with
  | None -> ()
  | Some anchor ->
      match rendered_new_side_container elements with
      | None -> ()
      | Some container ->
          match
            Text_positions.locate_phrase ~root:container ~phrase:anchor.phrase
          with
          | None -> ()
          | Some range ->
              let phrase_rectangle = Dom_extras.range_rectangle range in
              let container_rectangle = Dom_extras.bounding_rectangle container in
              let offset_inside_container =
                Float.min
                  (Float.max 16. anchor.offset_from_top)
                  (Dom_extras.client_height container *. 0.6)
              in
              let scroll_delta =
                phrase_rectangle.Dom_extras.top
                -. (container_rectangle.Dom_extras.top +. offset_inside_container)
              in
              let rounded_delta = javascript_round scroll_delta in
              Dom_extras.set_scroll_top container
                (Dom_extras.scroll_top container +. rounded_delta)
