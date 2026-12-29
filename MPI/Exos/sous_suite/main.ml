let est_sous_suite (x : string) (z : string) : bool =
  let n = String.length x in
  let q = String.length z in
  let i = ref 0 in
  let cpt = ref 0 in
  while !i < n && !cpt < q do
    if String.get x !i = String.get z !cpt then begin
      incr cpt;
      incr i
    end
    else incr i
  done;
  !cpt = q

(* La fonction est en O(n * coût d'accès à un char d'un string)*)

let count_sous_suite (x : string) (z : string) : int =
  let n = String.length x in
  let q = String.length z in
  let i = ref 0 in
  let cpt = ref 0 in
  while !i < n && !cpt < q do
    if String.get x !i = String.get z !cpt then begin
      incr cpt;
      incr i
    end
    else incr i
  done;
  !cpt

let rec est_sous_suite_rec (x : string) (z : string) : bool =
  let q = String.length z in
  if q = 0 then true
  else if String.length x = 0 then false
  else if String.get x 0 = String.get z 0 then
    let x' = String.sub x 1 (String.length x - 1) in
    let z' = String.sub z 1 (q - 1) in
    est_sous_suite_rec x' z'
  else
    let x' = String.sub x 1 (String.length x - 1) in
    est_sous_suite_rec x' z

(* Principe d'algo pour résoudre P(X,Y) :

- On prend la première lettre de l'ensemble X et on regarde si elle est dans Y
- Si elle l'est, on prend la deuxième lettre qui suit et on regarde si x1x2 est sous mot
- On itère cela
- Si jamais au moment d'un rajout, ce n'est plus sous mot, on supprime la lettre que l'on vient d'ajouter et on prend la prochaine. On effectue également un appel sans la première lettre mais en gardant celle que l'on vient de rajouter.

*)

let sub (x : string) (i : int) : string =
  let n = String.length x in
  if i < 0 || i > n then invalid_arg "sub"
  else String.init (n - i) (fun k -> x.[i + k])

let construire_tableau (x : string) (y : string) : int array array =
  let n = String.length x in
  let p = String.length y in
  let cout = Array.make_matrix n p 0 in
  if y.[p - 1] = x.[n - 1] then cout.(n - 1).(p - 1) <- 1;
  for k = n - 2 downto 0 do
    if y.[p - 1] = x.[k] then begin
      cout.(k).(p - 1) <- 1
    end
    else cout.(k).(p - 1) <- cout.(k + 1).(p - 1)
  done;
  for k = p - 2 downto 0 do
    if x.[n - 1] = y.[k] then begin
      cout.(n - 1).(k) <- 1
    end
    else cout.(n - 1).(k) <- cout.(n - 1).(k + 1)
  done;
  for i = n - 2 downto 0 do
    for j = p - 2 downto 0 do
      if x.[i] = y.[j] then begin
        cout.(i).(j) <- 1 + cout.(i + 1).(j + 1)
      end
      else cout.(i).(j) <- max cout.(i).(j + 1) cout.(i + 1).(j)
    done
  done;
  cout

(* *)

let plssc_1 (x : string) (y : string) : string =
  let n = String.length x in
  let p = String.length y in
  if n = 0 || p = 0 then ""
  else begin
    let cout = construire_tableau x y in
    let i = ref 0 in
    let j = ref 0 in
    let ans = ref "" in
    while !i < n && !j < p do
      if x.[!i] = y.[!j] then begin
        ans := !ans ^ String.make 1 x.[!i];
        incr i;
        incr j
      end
      else if !i + 1 = n then incr j
      else if !j + 1 = p || cout.(!i + 1).(!j) >= cout.(!i).(!j + 1) then incr i
      else incr j
    done;
    !ans
  end

let test () : unit =
  let x = "matisse" in
  let y = "franchement" in
  let s = plssc_1 x y in
  let z = construire_tableau x y in
  (* Affichage du tableau *)
  for i = 0 to String.length x - 1 do
    for j = 0 to String.length y - 1 do
      Printf.printf "%d " z.(i).(j)
    done;
    print_newline ()
  done;
  print_string s
