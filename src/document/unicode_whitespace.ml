let whitespace_byte_length_at text position =
  let text_length = String.length text in
  if position < 0 || position >= text_length then 0
  else
    let byte = Char.code text.[position] in
    if byte = 0x09 || byte = 0x0A || byte = 0x0B || byte = 0x0C || byte = 0x0D || byte = 0x20 then 1
    else if byte = 0xC2 then
      if position + 1 < text_length && Char.code text.[position + 1] = 0xA0 then 2 else 0
    else if byte = 0xE1 then
      if
        position + 2 < text_length
        && Char.code text.[position + 1] = 0x9A
        && Char.code text.[position + 2] = 0x80
      then 3
      else 0
    else if byte = 0xE2 then
      if position + 2 < text_length then
        let second_byte = Char.code text.[position + 1] in
        let third_byte = Char.code text.[position + 2] in
        if
          second_byte = 0x80
          && ((third_byte >= 0x80 && third_byte <= 0x8A)
             || third_byte = 0xA8
             || third_byte = 0xA9
             || third_byte = 0xAF)
        then 3
        else if second_byte = 0x81 && third_byte = 0x9F then 3
        else 0
      else 0
    else if byte = 0xE3 then
      if
        position + 2 < text_length
        && Char.code text.[position + 1] = 0x80
        && Char.code text.[position + 2] = 0x80
      then 3
      else 0
    else if byte = 0xEF then
      if
        position + 2 < text_length
        && Char.code text.[position + 1] = 0xBB
        && Char.code text.[position + 2] = 0xBF
      then 3
      else 0
    else 0
