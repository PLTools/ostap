(*
 * Test021: reasons, merged lazily, give the same tables as merged eagerly.
 *
 * This software is free software; you can redistribute it and/or
 * modify it under the terms of the GNU Library General Public
 * License version 2, as published by the Free Software Foundation.
 *
 * This software is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
 *
 * See the GNU Library General Public License version 2 for more details
 * (enclosed in the file COPYING).
 *)

open Ostap

let point l c = Msg.Locator.Point (l, c)
let reason text loc = new Reason.t (Msg.make text [||] loc)

let show title r =
  Printf.printf "%s, all, ascending:\n%s" title (r#toString `All `Acc);
  Printf.printf "%s, first 2, descending:\n%s" title (r#toString (`First 2) `Desc);
  Printf.printf "%s, first 1, descending:\n%s" title (r#toString (`First 1) `Desc)

(* The furthest message and the number of messages at its locator *)
let furthest r =
  match r#retrieve (`First 1) `Desc with
  | [(loc, items)] ->
     let first = match items with `Msg m :: _ -> Msg.toString m | `Comment (s, _) :: _ -> s | [] -> "" in
     Printf.printf "  %s: %d items, the first is %s\n" (Msg.Locator.toString loc) (List.length items) first
  | _ -> print_endline "  unexpected"

let () =
  (* Messages at the same locators, merged in both directions; the locators of a bucket are those
     that Msg.Locator.compare finds equal (the same least coordinate), and the bucket gets the
     locator of the reason added to it if that reason has the bucket *)
  let a = reason "a" (point 1 1) in
  let b = reason "b" (Msg.Locator.Interval ((1, 3), (1, 5))) in
  let c = reason "c" (point 1 3) in
  let d = reason "d" (point 2 1) in
  let ab = a#add b in
  let abc = ab#add c in
  let cab = c#add ab in
  show "a+b+c" abc;
  show "c+(a+b)" cab;
  (* Comments are put at the least locator of the commented reason *)
  let commented = (abc#comment "in abc")#add (d#comment "in d") in
  show "comments" (commented#add (reason "e" (point 2 1)));
  (* The same reason merged twice is kept twice *)
  show "twice" (abc#add abc);
  (* Retrieving twice gives the same result *)
  let r = (cab#add d)#add abc in
  print_endline (if r#retrieve `All `Acc = r#retrieve `All `Acc then "retrieved twice: same" else "retrieved twice: DIFFERENT");
  (* Long chains of merges, accumulated on either side: each merge takes constant time, and
     retrieving takes time linear in the number of merges *)
  let n = 200000 in
  let left = ref (reason "m0" (point 1 1)) and right = ref (reason "m0" (point 1 1)) in
  for i = 1 to n do
    let m = reason (Printf.sprintf "m%d" i) (point (1 + i mod 7) 1) in
    left  := !left#add m;
    right := m#add !right
  done;
  print_endline "chains:";
  furthest !left;
  furthest !right;
  let deep = ref (reason "c0" (point 1 1)) in
  for i = 1 to 1000 do deep := (!deep#comment (Printf.sprintf "c%d" i))#add (reason "x" (point 1 1)) done;
  print_endline "nested comments:";
  furthest !deep
