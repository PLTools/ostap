(*
 * Test023: long sequences, parsed with right recursion and with a repetition.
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
open Types
open Matcher

class lexer s =
  let skip  = Skip.create [Skip.whitespaces " \n\t\r"] in
  let const = Re.Str.regexp "[0-9]+" in
  object (self)

    inherit Matcher.t s

    method! skip p c = skip s p c
    method getCONST : 'b . (Token.t -> 'self -> ('self, 'b, Reason.t) result) -> ('self, 'b, Reason.t) result = self#get "constant" const

  end

ostap (
  item: c:CONST {int_of_string (Token.repr c)} | -"(" e:sum -")" {e};
  sum: x:item "+" y:sum {x + y} | item;
  stmts: x:sum ";" xs:stmts {x :: xs} | x:sum {[x]};
  main: stmts -EOF
)

ostap (
  many: xs:(-sum -";")* -EOF {List.length xs}
)

let run name p text =
  match Util.parse (new lexer text) p with
  | `Ok x -> Printf.printf "%s: %s\n" name x
  | `Fail m -> Printf.printf "%s: %s\n" name m

(* Statements separated by ";", the last n with an error at the end if there are errors *)
let statements n = String.concat "; " (List.init n (fun i -> Printf.sprintf "%d + (%d + 1)" i i))

let () =
  (* When a parse fails, every alternative is tried, which takes time quadratic in the length of
     these inputs, and a repetition gives its continuation every prefix as a list: those inputs are
     shorter *)
  let long, short = try int_of_string Sys.argv.(1), int_of_string Sys.argv.(2) with _ -> 4000, 200 in
  let main = ostap (xs:main {Printf.sprintf "%d statements, the sum is %d" (List.length xs) (List.fold_left (+) 0 xs)}) in
  run "statements" main (statements long);
  run "statements with an error at the end" main (statements short ^ " +");
  let many = ostap (n:many {Printf.sprintf "%d statements" n}) in
  run "repetition" many (statements (long / 4) ^ ";");
  run "repetition with an error at the end" many (statements short ^ "; 1 +")
