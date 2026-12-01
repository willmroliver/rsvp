let escape s =
  String.concat ""
    (List.map
       (function
         | ('\\' | ';' | ',') as c -> "\\" ^ String.make 1 c
         | '\n' -> "\\n"
         | '\r' -> ""
         | c -> String.make 1 c)
       (List.of_seq (String.to_seq s)))

let fold lines =
  let rec split limit line =
    let rec cut i =
      let next = i + Uchar.utf_decode_length (String.get_utf_8_uchar line i) in
      if next > limit then i else cut next
    in
    if String.length line <= limit then [ line ]
    else
      let i = cut 0 in
      String.sub line 0 i
      :: split 74 (String.sub line i (String.length line - i))
  in
  String.concat ""
    (List.map
       (fun line -> String.concat "\r\n " (split 75 line) ^ "\r\n")
       lines)
