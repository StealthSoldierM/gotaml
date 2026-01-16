(*
let () =
  let rec hello (itr: int) =
    if itr < 10 then
      (Printf.printf "%d: Hello World\n" itr;
      hello (itr + 1))
    else ()
  in hello 0


let () =
  for i = 0 to 9 do 
    Printf.printf "%d: Hello World\n" i
  done


let () =
  let itr = ref 0 in
  while !itr < 10 do 
    Printf.printf "%d: Hello World\n" !itr;
    itr := !itr + 1;
  done
*)

exception Goto of string

let labl (name: string) = ()
let goto (name: string) = raise (Goto name)

let goto_block (blocks: (string * (unit -> unit )) list): unit =
  let rec goto_blocks (name: string option): unit =
  try
    (*engine *)
    let rec go (blocks: (string * (unit -> unit )) list) (name: string option): unit =
      match (blocks, name) with
      | [], _ -> ()
      | (_, block) :: blocks, None -> block (); go blocks name
      | (name, block) :: blocks, Some entry ->
          if String.equal name entry
          then go ((name, block) :: blocks) None
          else go blocks (Some entry)
    in go blocks name
    with
      Goto name -> goto_blocks (Some name)
  in goto_blocks None


let () =
  let i = ref 0 in

    let blks = [("loop",
      (fun () -> if !i >= 10 then goto "out" else ();
      Printf.printf "%d: Hello World\n" !i;
      i := !i + 1;
      goto "loop"));
      ("out",
        (fun () -> 
          Printf.printf "done!\n"))]
    in
    goto_block blks
