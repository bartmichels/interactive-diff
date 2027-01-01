type compression = Stored | Deflated
type entry = { name : string; compression : compression; compressed_bytes : string }

exception Malformed_archive of string

let read_entries ~archive ~wanted_names =
  let archive_length = String.length archive in

  let read_uint16_little_endian position =
    if position + 2 > archive_length then
      raise (Malformed_archive "Archive truncated while reading uint16")
    else String.get_uint16_le archive position
  in

  let read_uint32_little_endian position =
    if position + 4 > archive_length then
      raise (Malformed_archive "Archive truncated while reading uint32")
    else
      let byte0 = Char.code (String.get archive position) in
      let byte1 = Char.code (String.get archive (position + 1)) in
      let byte2 = Char.code (String.get archive (position + 2)) in
      let byte3 = Char.code (String.get archive (position + 3)) in
      byte0 lor (byte1 lsl 8) lor (byte2 lsl 16) lor (byte3 lsl 24)
  in

  let find_end_of_central_directory_signature () =
    if archive_length < 22 then raise (Malformed_archive "This file is not a valid .odt package.");
    let minimum_offset = max 0 (archive_length - 66000) in
    let rec scan current_offset =
      if current_offset < minimum_offset then
        raise (Malformed_archive "This file is not a valid .odt package.")
      else if read_uint32_little_endian current_offset = 0x06054b50 then current_offset
      else scan (current_offset - 1)
    in
    scan (archive_length - 22)
  in

  let end_of_central_directory_offset = find_end_of_central_directory_signature () in
  let entry_count = read_uint16_little_endian (end_of_central_directory_offset + 10) in
  let central_directory_offset = read_uint32_little_endian (end_of_central_directory_offset + 16) in

  let rec collect_wanted_entries current_offset entry_index accumulated_entries =
    if entry_index >= entry_count then List.rev accumulated_entries
    else if read_uint32_little_endian current_offset <> 0x02014b50 then List.rev accumulated_entries
    else
      let compression_method = read_uint16_little_endian (current_offset + 10) in
      let compressed_size = read_uint32_little_endian (current_offset + 20) in
      let file_name_length = read_uint16_little_endian (current_offset + 28) in
      let extra_field_length = read_uint16_little_endian (current_offset + 30) in
      let file_comment_length = read_uint16_little_endian (current_offset + 32) in
      let local_file_header_offset = read_uint32_little_endian (current_offset + 42) in

      if current_offset + 46 + file_name_length > archive_length then
        raise (Malformed_archive "Archive truncated while reading entry file name")
      else
        let file_name_start = current_offset + 46 in
        let file_name = String.sub archive file_name_start file_name_length in

        let new_accumulated =
          if List.mem file_name wanted_names then
            (file_name, compression_method, compressed_size, local_file_header_offset)
            :: accumulated_entries
          else accumulated_entries
        in

        let next_entry_offset =
          current_offset + 46 + file_name_length + extra_field_length + file_comment_length
        in
        collect_wanted_entries next_entry_offset (entry_index + 1) new_accumulated
  in

  let wanted_entries = collect_wanted_entries central_directory_offset 0 [] in

  let rec extract_compressed_bytes entry_list extracted_results =
    match entry_list with
    | [] -> extracted_results
    | (file_name, compression_method, compressed_size, local_file_header_offset)
      :: remaining_entries ->
        if read_uint32_little_endian local_file_header_offset <> 0x04034b50 then
          extract_compressed_bytes remaining_entries extracted_results
        else
          let local_file_name_length = read_uint16_little_endian (local_file_header_offset + 26) in
          let local_extra_field_length =
            read_uint16_little_endian (local_file_header_offset + 28)
          in
          let compressed_data_start_offset =
            local_file_header_offset + 30 + local_file_name_length + local_extra_field_length
          in

          if compressed_data_start_offset + compressed_size > archive_length then
            raise (Malformed_archive "Archive truncated while reading entry compressed data")
          else
            let compressed_data = String.sub archive compressed_data_start_offset compressed_size in
            let compression_type = if compression_method = 0 then Stored else Deflated in
            let entry_record =
              {
                name = file_name;
                compression = compression_type;
                compressed_bytes = compressed_data;
              }
            in
            extract_compressed_bytes remaining_entries (entry_record :: extracted_results)
  in

  List.rev (extract_compressed_bytes wanted_entries [])
