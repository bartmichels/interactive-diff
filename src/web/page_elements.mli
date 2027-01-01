type role = Old_version | New_version

type file_picker = {
  input : Brr.El.t;
  pane : Brr.El.t;
  names_half : Brr.El.t;
  name_label : Brr.El.t;
}

type t = {
  stage : Brr.El.t;
  names : Brr.El.t;
  document_area : Brr.El.t;
  unified : Brr.El.t;
  diff_output : Brr.El.t;
  panes : Brr.El.t;
  pane_old : Brr.El.t;
  pane_new : Brr.El.t;
  pane_link : Brr.El.t;
  sensitivity : Brr.El.t;
  segmented_groups : Brr.El.t list;
  placeholder_template : Brr.El.t;
  busy_template : Brr.El.t;
  old_picker : file_picker;
  new_picker : file_picker;
}

val find : unit -> t
val picker : t -> role -> file_picker
val pane_of_role : t -> role -> Brr.El.t
val both_roles : role list
