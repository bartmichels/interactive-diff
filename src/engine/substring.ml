let matches_at haystack needle start =
  let needle_length = String.length needle in
  let rec compare_bytes offset =
    offset >= needle_length
    || (Char.equal haystack.[start + offset] needle.[offset] && compare_bytes (offset + 1))
  in
  compare_bytes 0

let index_of ~haystack ~needle =
  let last_possible_start = String.length haystack - String.length needle in
  let rec scan start =
    if start > last_possible_start then -1
    else if matches_at haystack needle start then start
    else scan (start + 1)
  in
  scan 0
