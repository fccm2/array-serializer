### `split_on`

```
$ \ocaml splt.ml
 ('-2.4:5.6:-2.4:2.1:4:5.6')
 [-2.4] [5.6] [-2.4] [2.1] [4] [5.6]
```

```
$ cat splt.ml
```

```
let split_on c s =
  let n = String.length s in
  let rec aux d acc prv =
    if d >= n then let sub = String.sub s prv (d-prv) in List.rev(sub::acc) else
    match String.get s d with
    | dc when dc = c -> let sub = String.sub s prv (d-prv) in aux (d+1) (sub::acc) (d+1)
    | _ -> aux (d+1) (acc) prv
  in
  aux 0 [] 0
let () =
  let s = "-2.4:5.6:-2.4:2.1:4:5.6" in
  Printf.printf " ('%s')\n%!" s ;
  let spt = split_on ':' s in
  List.iter (fun sp -> Printf.printf " [%s]" sp) spt ;
  print_newline ()
```

