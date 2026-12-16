type positions = (int * int) list

let valide (pos : positions) (n : int) : bool =
  let ans = ref true in
  let m = Array.make_matrix n n false in
  let rec fill_matrix (l : positions) =
    match l with
    | (x, y) :: xs ->
        if m.(x).(y) then ans := false else m.(x).(y) <- true;
        fill_matrix xs
    | [] -> ()
  in
  fill_matrix pos;
  for i = 0 to n - 1 do
    for j = 0 to n - 1 do
      if m.(i).(j) then
        for k = 0 to n - 1 do
          if k <> j && m.(i).(k) then ans := false;
          if k <> i && m.(k).(j) then ans := false;
          if i + k < n && j + k < n && k <> 0 && m.(i + k).(j + k) then
            ans := false;
          if i - k >= 0 && j - k >= 0 && k <> 0 && m.(i - k).(j - k) then
            ans := false;
          if i + k < n && j - k >= 0 && k <> 0 && m.(i + k).(j - k) then
            ans := false;
          if i - k >= 0 && j + k < n && k <> 0 && m.(i - k).(j + k) then
            ans := false
        done
    done
  done;
  !ans

let n_reines_brute_force (n : int) (i : int) : positions =
  let cpt = ref 0 in
  let sol = ref false in
  let try_sol = ref [] in
  while !cpt < i && not !sol do
    try_sol := [];
    incr cpt;
    for i = 0 to n - 1 do
      let pos_x = Random.int n in
      let pos_y = Random.int n in
      try_sol := (pos_x, pos_y) :: !try_sol
    done;
    if valide !try_sol n then sol := true
  done;
  if !sol then !try_sol else []

let test (n : int) =
  let ans = ref (n_reines_brute_force n 50000) in
  while !ans = [] do
    ans := n_reines_brute_force n 50000
  done;
  !ans

let affiche (pos : positions) (n : int) : unit =
  let m = Array.make_matrix n n '.' in
  List.iter (fun (x, y) -> m.(x).(y) <- 'Q') pos;
  for i = 0 to n - 1 do
    for j = 0 to n - 1 do
      print_char m.(i).(j)
    done;
    print_newline ()
  done


let brute_force_n_dames (n : int) = 