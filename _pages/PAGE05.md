## un-serialize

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
  let s = "-2.4:5.6:\000\000\143\255\204\204\255\255" in
  print_endline (String.escaped s);
  let sp = split_on ':' s in
  List.iter (fun sb ->
    Printf.printf "# %s\n%!" (String.escaped sb);
  ) sp;
;;
```

```
$ \ocaml urd.ml
```

```
-2.4:5.6:\000\000\143\255\204\204\255\255
# -2.4
# 5.6
# \000\000\143\255\204\204\255\255
```

