(*
 * Test022: memoisation with many positions; the position of a stream is the key, and its method
 * equal decides.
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

let matched = ref 0

(* A stream with a mode, which equal compares too: streams at the same position in different modes
   are different *)
class lexer s =
  let skip = Skip.create [Skip.whitespaces " \n\t\r"] in
  let word = Re.Str.regexp "[a-z][a-z0-9]*" in
  object (self)

    inherit Matcher.t s as super

    val mode = 0

    method mode = mode
    method setMode m = {< mode = m >}

    method! equal s' = super#equal s' && mode = s'#mode
    method! skip p c = skip s p c
    method getWORD : 'b . (string -> 'self -> ('self, 'b, Reason.t) result) -> ('self, 'b, Reason.t) result =
      fun k -> self#get "word" word (fun t s -> incr matched; k (Printf.sprintf "%s@%d" (Token.repr t) mode) s)

  end

let mode m s k = k () (s#setMode m)

(* A memoised parser, shared by the rules below *)
let item = Combinators.alt (fun (s : lexer) k -> s#getWORD k) (Combinators.fail None)

ostap (
  (* both alternatives parse the items; the first fails at the end *)
  items: ws:(!(item))* "!" {ws} | ws:(!(item))* -EOF {ws};
  (* the same position, in two modes *)
  modes: !(mode 1) w:!(item) "!" {[w]} | !(mode 2) w:!(item) -EOF {[w]}
)

let parse p text =
  match p (new lexer text) (fun res s -> Parsed ((res, s), None)) with
  | Parsed ((ws, _), _) -> `Ok ws
  | Failed (Some r) ->
     (match r#retrieve (`First 1) `Desc with
      | [(_, `Msg m :: _)] -> `Fail (Msg.toString m)
      | _ -> `Fail "?")
  | _ -> `Fail "no reason"

let () =
  let n = 2000 in
  let text = String.concat " " (List.init n (Printf.sprintf "w%d")) in
  (match parse items text with
   | `Ok ws -> Printf.printf "%d items, the last is %s; %d words matched\n" (List.length ws) (List.nth ws (n - 1)) !matched
   | `Fail m -> Printf.printf "Not parsed: %s\n" m);
  matched := 0;
  (match parse items (text ^ " 1") with
   | `Ok _ -> print_endline "Parsed?"
   | `Fail m -> Printf.printf "Not parsed: %s; %d words matched\n" m !matched);
  matched := 0;
  (match parse modes "x" with
   | `Ok w -> Printf.printf "Parsed %s; %d words matched\n" (String.concat " " w) !matched
   | `Fail m -> Printf.printf "Not parsed: %s\n" m)
