open Brr

type role = Old_version | New_version

type file_picker = {
  input : El.t;
  pane : El.t;
  names_half : El.t;
  name_label : El.t;
}

type t = {
  stage : El.t;
  names : El.t;
  document_area : El.t;
  unified : El.t;
  diff_output : El.t;
  panes : El.t;
  pane_old : El.t;
  pane_new : El.t;
  pane_link : El.t;
  sensitivity : El.t;
  segmented_groups : El.t list;
  placeholder_template : El.t;
  busy_template : El.t;
  old_picker : file_picker;
  new_picker : file_picker;
}

exception Missing_element of string

let by_id identifier =
  match Document.find_el_by_id G.document (Jstr.v identifier) with
  | Some element -> element
  | None -> raise (Missing_element identifier)

let by_selector selector =
  match El.find_first_by_selector (Jstr.v selector) with
  | Some element -> element
  | None -> raise (Missing_element selector)

let all_by_selector selector =
  List.rev (El.fold_find_by_selector (fun element found -> element :: found) (Jstr.v selector) [])

let find () =
  {
    stage = by_id "stage";
    names = by_selector ".names";
    document_area = by_selector ".document";
    unified = by_id "unified";
    diff_output = by_id "diffOutput";
    panes = by_id "panes";
    pane_old = by_id "paneOld";
    pane_new = by_id "paneNew";
    pane_link = by_id "paneLink";
    sensitivity = by_id "settingSensitivity";
    segmented_groups = all_by_selector ".segmented";
    placeholder_template = by_id "panePlaceholder";
    busy_template = by_id "busyIndicator";
    old_picker =
      {
        input = by_id "inputOld";
        pane = by_selector ".pane-old";
        names_half = by_selector ".names-half.is-old";
        name_label = by_id "nameOld";
      };
    new_picker =
      {
        input = by_id "inputNew";
        pane = by_selector ".pane-new";
        names_half = by_selector ".names-half.is-new";
        name_label = by_id "nameNew";
      };
  }

let picker elements = function
  | Old_version -> elements.old_picker
  | New_version -> elements.new_picker

let pane_of_role elements = function
  | Old_version -> elements.pane_old
  | New_version -> elements.pane_new

let both_roles = [ Old_version; New_version ]
