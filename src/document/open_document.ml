exception Unreadable_document of string

let text_namespace = "urn:oasis:names:tc:opendocument:xmlns:text:1.0"
let table_namespace = "urn:oasis:names:tc:opendocument:xmlns:table:1.0"
let office_namespace = "urn:oasis:names:tc:opendocument:xmlns:office:1.0"
let style_namespace = "urn:oasis:names:tc:opendocument:xmlns:style:1.0"

type node =
  | Text of string
  | Element of element

and element = {
  namespace : string;
  local_name : string;
  attributes : ((string * string) * string) list;
  children : node list;
}

let attribute element ~namespace ~local_name =
  List.assoc_opt (namespace, local_name) element.attributes

let attribute_or element ~namespace ~local_name ~default =
  match attribute element ~namespace ~local_name with
  | Some value when String.length value > 0 -> value
  | _ -> default

let is_ignored_element element =
  (element.namespace = office_namespace && element.local_name = "annotation") ||
  (element.namespace = text_namespace && element.local_name = "tracked-changes")

let collapse_whitespace text =
  let buffer = Buffer.create (String.length text) in
  let is_whitespace character =
    character = ' ' || character = '\t' || character = '\n' || character = '\r'
    || character = '\011' || character = '\012'
  in
  let inside_whitespace_run = ref false in
  String.iter (fun character ->
    if is_whitespace character then (
      if not !inside_whitespace_run then (
        Buffer.add_char buffer ' ';
        inside_whitespace_run := true
      )
    ) else (
      Buffer.add_char buffer character;
      inside_whitespace_run := false
    )
  ) text;
  String.trim (Buffer.contents buffer)

let rec inline_text_of node =
  match node with
  | Text value -> value
  | Element element when is_ignored_element element -> ""
  | Element element when element.namespace = text_namespace && (element.local_name = "tab" || element.local_name = "line-break") -> " "
  | Element element when element.namespace = text_namespace && element.local_name = "s" ->
    let count_string = attribute_or element ~namespace:text_namespace ~local_name:"c" ~default:"1" in
    let count = Option.value (int_of_string_opt count_string) ~default:1 in
    let count = if count > 0 then count else 0 in
    String.make count ' '
  | Element element ->
    let buffer = Buffer.create 128 in
    List.iter (fun child ->
      Buffer.add_string buffer (inline_text_of child)
    ) element.children;
    Buffer.contents buffer

let parse_xml xml_text =
  let input = Xmlm.make_input ~strip:false (`String (0, xml_text)) in
  let stack = ref [] in
  let root_element = ref None in

  let rec process_signals () =
    match Xmlm.input input with
    | `El_start ((namespace, local_name), attributes) ->
      let element = {
        namespace;
        local_name;
        attributes;
        children = [];
      } in
      stack := (element, []) :: !stack;
      process_signals ()
    | `El_end ->
      (match !stack with
       | (element, children_reversed) :: rest ->
         let children = List.rev children_reversed in
         let completed_element = { element with children } in
         (match rest with
          | [] ->
            stack := [];
            root_element := Some completed_element
          | (parent, parent_children) :: parent_rest ->
            stack := (parent, Element completed_element :: parent_children) :: parent_rest;
            process_signals ())
       | [] -> ())
    | `Data text ->
      (match !stack with
       | (element, children) :: rest ->
         stack := (element, Text text :: children) :: rest;
         process_signals ()
       | [] -> ())
    | `Dtd _ -> process_signals ()
  in

  try
    process_signals ();
    match !root_element with
    | Some element -> element
    | None -> raise (Unreadable_document "The document package could not be read.")
  with
  | Xmlm.Error _ -> raise (Unreadable_document "The document package could not be read.")

type level_format =
  | Bullet
  | Numbered of { number_format : Ordinal.number_format; prefix : string; suffix : string }

let rec find_all_elements_with_name element ~namespace ~local_name =
  let matching = if element.namespace = namespace && element.local_name = local_name then [element] else [] in
  let from_children = List.concat_map (fun child ->
    match child with
    | Text _ -> []
    | Element child_element -> find_all_elements_with_name child_element ~namespace ~local_name
  ) element.children in
  matching @ from_children

let read_list_level_formats documents =
  let formats = Hashtbl.create 16 in
  List.iter (fun document_option ->
    match document_option with
    | None -> ()
    | Some document ->
      let list_styles = find_all_elements_with_name document ~namespace:text_namespace ~local_name:"list-style" in
      List.iter (fun list_style ->
        let style_name = attribute_or list_style ~namespace:style_namespace ~local_name:"name" ~default:"" in
        if String.length style_name > 0 then (
          let levels = ref [] in
          List.iter (fun child ->
            match child with
            | Text _ -> ()
            | Element child_element ->
              let level =
                let level_string = attribute_or child_element ~namespace:text_namespace ~local_name:"level" ~default:"1" in
                Option.value (int_of_string_opt level_string) ~default:1
              in
              let format =
                if child_element.local_name = "list-level-style-number" then
                  let number_format_string = attribute_or child_element ~namespace:style_namespace ~local_name:"num-format" ~default:"1" in
                  let prefix = attribute_or child_element ~namespace:style_namespace ~local_name:"num-prefix" ~default:"" in
                  let suffix = attribute_or child_element ~namespace:style_namespace ~local_name:"num-suffix" ~default:"." in
                  Numbered {
                    number_format = Ordinal.number_format_of_open_document_attribute number_format_string;
                    prefix;
                    suffix;
                  }
                else
                  Bullet
              in
              levels := (level, format) :: !levels
          ) list_style.children;
          Hashtbl.replace formats style_name !levels
        )
      ) list_styles
  ) documents;
  formats

type list_frame = {
  style_name : string option;
  mutable counter : int;
  mutable marker : string option;
}

type collector = {
  lines : string Dynarray.t;
  list_stack : list_frame list ref;
  list_level_formats : (string, (int * level_format) list) Hashtbl.t;
}

let append_line collector text =
  let collapsed = collapse_whitespace text in
  if String.length collapsed > 0 then
    Dynarray.add_last collector.lines collapsed

let rec walk_document_element element collector =
  if is_ignored_element element then ()
  else if element.namespace = text_namespace &&
    List.mem element.local_name
      ["table-of-content"; "table-index"; "illustration-index"; "object-index"; "user-index"; "alphabetical-index"; "bibliography"]
  then
    append_line collector "[[ table of contents ]]"
  else if element.namespace = text_namespace && element.local_name = "h" then (
    let level_string = attribute_or element ~namespace:text_namespace ~local_name:"outline-level" ~default:"1" in
    let level = Option.value (int_of_string_opt level_string) ~default:1 in
    let depth = max 1 (min level 6) in
    let heading = String.make depth '#' ^ " " ^ inline_text_of (Element element) in
    append_line collector heading
  )
  else if element.namespace = text_namespace && element.local_name = "p" then (
    let body = inline_text_of (Element element) in
    let stack = !(collector.list_stack) in
    if List.length stack > 0 then (
      let frame = List.nth stack (List.length stack - 1) in
      let indent = String.concat "" (List.init (List.length stack - 1) (fun _ -> "    ")) in
      (match frame.marker with
       | Some marker ->
         append_line collector (indent ^ marker ^ " " ^ body);
         frame.marker <- None
       | None ->
         append_line collector (indent ^ "    " ^ body)
      )
    ) else
      append_line collector body
  )
  else if element.namespace = text_namespace && element.local_name = "list" then (
    let stack = collector.list_stack in
    let inherited_style =
      if List.length !stack > 0 then
        (List.nth !stack (List.length !stack - 1)).style_name
      else
        None
    in
    let style_name = match attribute element ~namespace:text_namespace ~local_name:"style-name" with
      | Some attribute_value when String.length attribute_value > 0 -> Some attribute_value
      | _ -> inherited_style
    in
    let frame = { style_name; counter = 0; marker = None } in
    let old_stack = !stack in
    stack := old_stack @ [frame];
    List.iter (fun child ->
      match child with
      | Text _ -> ()
      | Element child_element -> walk_document_element child_element collector
    ) element.children;
    stack := old_stack
  )
  else if element.namespace = text_namespace && (element.local_name = "list-item" || element.local_name = "list-header") then (
    let stack = collector.list_stack in
    let frame_option = if List.length !stack > 0 then Some (List.nth !stack (List.length !stack - 1)) else None in
    (match frame_option with
     | Some frame when element.local_name = "list-item" ->
       frame.counter <- frame.counter + 1;
       let stack_length = List.length !stack in
       let level_format =
         match frame.style_name with
         | Some style_name ->
           (try
              let levels = Hashtbl.find collector.list_level_formats style_name in
              (try
                 let (_, format) = List.find (fun (level, _) -> level = stack_length) levels in
                 format
               with Not_found -> Bullet)
            with Not_found -> Bullet)
         | None -> Bullet
       in
       (match level_format with
        | Numbered { number_format; prefix; suffix } ->
          let ordinal = Ordinal.format number_format frame.counter in
          frame.marker <- Some (prefix ^ ordinal ^ suffix)
        | Bullet ->
          frame.marker <- Some "-"
       )
     | _ -> ()
    );
    List.iter (fun child ->
      match child with
      | Text _ -> ()
      | Element child_element -> walk_document_element child_element collector
    ) element.children;
    (match frame_option with
     | Some frame -> frame.marker <- None
     | None -> ())
  )
  else if element.namespace = table_namespace && element.local_name = "table" then (
    let rows = find_all_elements_with_name element ~namespace:table_namespace ~local_name:"table-row" in
    List.iter (fun row ->
      let cells = ref [] in
      List.iter (fun child ->
        match child with
        | Text _ -> ()
        | Element cell_element when cell_element.local_name = "table-cell" ->
          let cell_text = collapse_whitespace (inline_text_of (Element cell_element)) in
          cells := !cells @ [cell_text]
        | Element _ -> ()
      ) row.children;
      if List.exists (fun cell -> String.length cell > 0) !cells then
        append_line collector (String.concat " | " !cells)
    ) rows
  )
  else
    List.iter (fun child ->
      match child with
      | Text _ -> ()
      | Element child_element -> walk_document_element child_element collector
    ) element.children

let rec find_body_element element =
  if element.namespace = office_namespace && element.local_name = "body" then
    Some element
  else
    let rec search_children children =
      match children with
      | [] -> None
      | child :: rest ->
        match child with
        | Text _ -> search_children rest
        | Element child_element ->
          (match find_body_element child_element with
           | Some result -> Some result
           | None -> search_children rest)
    in
    search_children element.children

let extract_text ~content_xml ~styles_xml =
  let content_document = parse_xml content_xml in
  let styles_document_option = match styles_xml with
    | Some xml -> Some (parse_xml xml)
    | None -> None
  in
  let list_level_formats = read_list_level_formats [Some content_document; styles_document_option] in
  let collector = {
    lines = Dynarray.create ();
    list_stack = ref [];
    list_level_formats;
  } in
  let root = match find_body_element content_document with
    | Some body -> body
    | None -> content_document
  in
  walk_document_element root collector;
  if Dynarray.length collector.lines = 0 then
    raise (Unreadable_document "No readable text was found in this document.")
  else
    let lines_list = Dynarray.to_list collector.lines in
    String.concat "\n\n" lines_list ^ "\n"
