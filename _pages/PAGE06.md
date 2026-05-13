### interval mapping

```
$ \ocaml urd.ml
 ('-2.4:5.6:\000\000\143\255\204\204\255\255')
> -2.4
> 5.6
> \000\000\143\255\204\204\255\255
~     0 -+ -2.4
~ 36863 -+ 2.1
~ 52428 -+ 4
~ 65535 -+ 5.6
```

```
let interv_map (ab) (cd) f =
  let a, b = (ab) in
  let c, d = (cd) in
  let ab_dff = (b -. a) in
  let cd_dff = (d -. c) in
  let s = (f -. a) in
  ((s *. cd_dff) /. ab_dff) +. c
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
  Printf.printf " ('%s')\n%!" (String.escaped s);
  let sp = split_on ':' s in
  List.iter (fun sb ->
    Printf.printf "> %s\n%!" (String.escaped sb);
  ) sp;
  begin match sp with
  | f1::f2::srl::[] ->
      let v1 = float_of_string f1 in
      let v2 = float_of_string f2 in
      let _, _ = v1, v2 in
      let n = String.length srl in
      if (n mod 2) = 1 then failwith "urd:odd-size" else
      for d = 0 to pred(n/2) do
        let d = d*2 in
        let c0 = String.get srl d in
        let c1 = String.get srl (d+1) in
        let i0 = int_of_char c0 in
        let i1 = int_of_char c1 in
        let i2 = (i0 lsl 8) lor i1 in
        Printf.printf "~ %5d -" i2;
        let fd = interv_map (0., 65535.) (v1, v2) (float_of_int i2) in
        Printf.printf "+ %.2g\n%!" fd;
      done;
  | _ -> assert false
  end;
;;
```

