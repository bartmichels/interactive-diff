let reduced_motion_query = "(prefers-reduced-motion: reduce)"
let scrolling_should_be_smooth () = not (Dom_extras.matches_media_query reduced_motion_query)
