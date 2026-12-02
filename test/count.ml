let () =
  let ic = open_in_bin Sys.argv.(1) in
  let len = in_channel_length ic in
  close_in ic; Printf.printf "%d\n%!" len
