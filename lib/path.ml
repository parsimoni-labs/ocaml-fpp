let normalize path =
  let rec go acc = function
    | [] -> List.rev acc
    | ("" | ".") :: rest -> go acc rest
    | ".." :: rest -> (
        match acc with
        | s :: acc when s <> ".." -> go acc rest
        | _ -> go (".." :: acc) rest)
    | s :: rest -> go (s :: acc) rest
  in
  let segments = go [] (String.split_on_char '/' path) in
  (if String.starts_with ~prefix:"/" path then "/" else "")
  ^ String.concat "/" segments

let resolve ~from path =
  if Filename.is_relative path then Filename.concat (Filename.dirname from) path
  else path
