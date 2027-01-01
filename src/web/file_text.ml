open Brr

let lowercase_extension_of name =
  let lowercased = String.lowercase_ascii name in
  match String.rindex_opt lowercased '.' with
  | None -> ""
  | Some dot_position -> String.sub lowercased dot_position (String.length lowercased - dot_position)

let error_message error = Jstr.to_string (Jv.Error.message error)

let uint8_array_of_string bytes =
  Tarray.of_int_array Tarray.Uint8
    (Array.init (String.length bytes) (fun index -> Char.code bytes.[index]))

let string_of_array_buffer buffer =
  Tarray.to_string (Tarray.uint8_of_buffer (Tarray.Buffer.of_jv buffer))

let inflate_raw compressed_bytes =
  match Jv.find Jv.global "DecompressionStream" with
  | None -> Fut.error (Jv.Error.v (Jstr.v "This browser cannot unpack .odt files."))
  | Some decompression_stream_constructor ->
    let blob = Blob.of_array_buffer (Tarray.buffer (uint8_array_of_string compressed_bytes)) in
    let decompression =
      Jv.new' decompression_stream_constructor [| Jv.of_string "deflate-raw" |]
    in
    let readable_stream = Jv.call (Blob.to_jv blob) "stream" [||] in
    let decompressed_stream = Jv.call readable_stream "pipeThrough" [| decompression |] in
    let response = Jv.new' (Jv.get Jv.global "Response") [| decompressed_stream |] in
    Fut.of_promise ~ok:string_of_array_buffer (Jv.call response "arrayBuffer" [||])

let plain_bytes_of_entry (entry : Document_text.Zip_archive.entry) =
  match entry.compression with
  | Document_text.Zip_archive.Stored -> Fut.ok entry.compressed_bytes
  | Document_text.Zip_archive.Deflated -> inflate_raw entry.compressed_bytes

let find_entry entries name =
  List.find_opt
    (fun (entry : Document_text.Zip_archive.entry) -> String.equal entry.name name)
    entries

let open_document_text_of_archive archive =
  let entries =
    Document_text.Zip_archive.read_entries ~archive ~wanted_names:[ "content.xml"; "styles.xml" ]
  in
  match find_entry entries "content.xml" with
  | None -> Fut.error (Jv.Error.v (Jstr.v "This .odt package has no readable content."))
  | Some content_entry ->
    Fut.bind (plain_bytes_of_entry content_entry) (function
      | Error error -> Fut.error error
      | Ok content_xml -> (
        match find_entry entries "styles.xml" with
        | None -> Fut.ok (content_xml, None)
        | Some styles_entry ->
          Fut.bind (plain_bytes_of_entry styles_entry) (function
            | Error error -> Fut.error error
            | Ok styles_xml -> Fut.ok (content_xml, Some styles_xml))))

let normalized_plain_text raw_text =
  match Document_text.Plain_text.normalize raw_text with
  | Ok normalized -> Ok normalized
  | Error Document_text.Plain_text.Document_is_empty ->
    Error "No readable text was found in this document."

let extract file =
  let name = Jstr.to_string (File.name file) in
  let blob = File.as_blob file in
  match lowercase_extension_of name with
  | ".doc" | ".docx" ->
    Fut.return
      (Error "Word files are not supported. Save the document as .odt or plain text first.")
  | ".odt" | ".ott" ->
    Fut.bind (Blob.array_buffer blob) (function
      | Error error -> Fut.return (Error (error_message error))
      | Ok buffer -> (
        let archive = string_of_array_buffer (Tarray.Buffer.to_jv buffer) in
        match open_document_text_of_archive archive with
        | exception Document_text.Zip_archive.Malformed_archive reason ->
          Fut.return (Error reason)
        | parts ->
          Fut.map
            (function
              | Error error -> Error (error_message error)
              | Ok (content_xml, styles_xml) -> (
                match Document_text.Open_document.extract_text ~content_xml ~styles_xml with
                | text -> Ok text
                | exception Document_text.Open_document.Unreadable_document reason -> Error reason))
            parts))
  | _ ->
    Fut.map
      (function
        | Error error -> Error (error_message error)
        | Ok text -> normalized_plain_text (Jstr.to_string text))
      (Blob.text blob)
