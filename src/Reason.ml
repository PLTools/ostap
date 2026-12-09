(*
 * Reason: error reasons tree implementation.
 * Copyright (C) 2008
 * Dmitri Boulytchev, St.Petersburg State University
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

(* The reasons are merged lazily. A parser merges the reasons of every alternative that fails, but
   they are retrieved only when the whole parse fails, and once. So a reason is kept as the expression
   of the messages, merges and comments it is made of, and its table is built only when it is
   retrieved. Building the tables eagerly, as before, made parsing quadratic: each merge copied the
   messages of an alternative into the accumulated ones.

   The table of a reason maps each bucket (the locators that Msg.Locator.compare finds equal) to
   the list of its items and to a locator of its own. It is the table the eager merges built:
   - a message is the only item of the bucket of its locator, and gives the bucket its locator;
   - in a merge, the items of the added reason (src) come before those of the reason it is added to
     (dst), and a bucket that src has keeps the locator of src;
   - a comment is the only item of the least bucket of the commented reason, with its locator *)
module Buckets = Map.Make (Msg.Locator)

type p = {
  least    : Msg.Locator.t; (* the locator of the least bucket of the table    *)
  greatest : Msg.Locator.t; (* the locator of the greatest bucket of the table *)
  node     : node;
  mutable part : part       (* the part of the table that retrieve has built   *)
}
and node =
| Message of Msg.t
| Comment of string * p
| Merge   of p * p (* dst, src *)
and part = Unknown | Known of bucket Buckets.t
(* The locator and the items of a bucket; a comment is retrieved once the table is built *)
and bucket = Msg.Locator.t * items
and items  = Item of [`Msg of Msg.t | `Comment of string * retrieved Lazy.t] | Append of items * items
and retrieved = (Msg.Locator.t * [`Msg of Msg.t | `Comment of string * 'a] list) list as 'a

let message msg =
  let loc = Msg.loc msg in
  {least = loc; greatest = loc; node = Message msg; part = Unknown}

let merge dst src = {
  least    = if Msg.Locator.compare src.least    dst.least    <= 0 then src.least    else dst.least;
  greatest = if Msg.Locator.compare src.greatest dst.greatest >= 0 then src.greatest else dst.greatest;
  node     = Merge (dst, src);
  part     = Unknown
}

let comment str p = {least = p.least; greatest = p.least; node = Comment (str, p); part = Unknown}

(* The items of a bucket as a list, without recursion: a bucket can hold many items *)
let flatten items =
  let rec inner acc = function
  | [] -> acc
  | Item (`Msg msg)        :: rest -> inner (`Msg msg :: acc) rest
  | Item (`Comment (s, r)) :: rest -> inner (`Comment (s, Lazy.force r) :: acc) rest
  | Append (x, y)          :: rest -> inner acc (y :: x :: rest)
  in
  inner [] [items]

(* The first [n] buckets of the table of a reason in the given order ([n < 0] means all of them), with
   their items, the comments retrieved in the same way. The table is built for the needed buckets
   only, without recursion, each node of the reason once; when only the first bucket is needed, only
   the nodes which have it are visited *)
let rec retrieve root n order =
  if n = 0 then [] else
  let first p = match order with `Acc -> p.least | `Desc -> p.greatest in
  let wanted =
    if n = 1
    then let target = first root in fun p -> Msg.Locator.compare (first p) target = 0
    else fun _ -> true
  in
  let truncate buckets =
    if n < 0 then buckets else
    let rec drop k buckets =
      if k <= 0 then buckets else
      let (loc, _) = match order with `Acc -> Buckets.max_binding buckets | `Desc -> Buckets.min_binding buckets in
      drop (k - 1) (Buckets.remove loc buckets)
    in
    drop (Buckets.cardinal buckets - n) buckets
  in
  let part p = if wanted p then match p.part with Known b -> Some b | Unknown -> None else Some Buckets.empty in
  let visited = ref [] in
  let build p buckets = p.part <- Known buckets; visited := p :: !visited in
  let stack = Stack.create () in
  let table =
    Fun.protect ~finally:(fun () -> List.iter (fun p -> p.part <- Unknown) !visited) (fun () ->
      Stack.push root stack;
      while not (Stack.is_empty stack) do
        let p = Stack.top stack in
        match p.part, p.node with
        | Known _, _ -> ignore (Stack.pop stack)
        | Unknown, Message msg ->
           build p (Buckets.singleton p.least (p.least, Item (`Msg msg)));
           ignore (Stack.pop stack)
        | Unknown, Comment (str, q) ->
           build p (Buckets.singleton p.least (p.least, Item (`Comment (str, lazy (retrieve q n order)))));
           ignore (Stack.pop stack)
        | Unknown, Merge (dst, src) ->
           match part dst, part src with
           | Some dst, Some src ->
              build p (truncate (Buckets.union (fun _ (loc, x) (_, y) -> Some (loc, Append (x, y))) src dst));
              ignore (Stack.pop stack)
           | dst', src' ->
              if Option.is_none src' then Stack.push src stack;
              if Option.is_none dst' then Stack.push dst stack
      done;
      match root.part with Known b -> b | Unknown -> assert false)
  in
  let list = Buckets.fold (fun _ (loc, items) acc -> (loc, items) :: acc) table [] in
  let list = match order with `Acc -> List.rev list | `Desc -> list in
  List.map (fun (loc, items) -> (loc, flatten items)) list

module Holder =
  struct

    open Format

    let toString r =
      let module M = Set.Make (String) in
      let buf = Buffer.create 1024 in
      let ppf = formatter_of_buffer buf in
      let rec inner comment list =
	List.iter
	  (fun (loc, list) ->
	    if not comment then fprintf ppf "@[<v 3> Error at %s: " (Msg.Locator.toString loc);
	    ignore
	      (
	       List.fold_left
		 (fun fence item ->
	   match item with
		   | `Msg msg ->
		       let s = Msg.toString msg in
		       if M.mem s fence
		       then fence
		       else (
			 fprintf ppf "@, %s " s;
			 M.add s fence
		       )

		   | `Comment (str, r) ->
		       fprintf ppf "%s" str;
		       inner true r;
		       fence
		 )
		 M.empty
		 list
	      );
	    if not comment then fprintf ppf "@]@\n"
	  )
	  list
      in
      inner false r;
      pp_print_flush ppf ();
      Buffer.contents buf

  end

class t msg =
  object (self : 'a)

    val tab = message msg

    method get = tab

    method add      (x   : 'a    ) = {< tab = merge tab x#get >}
    method comment  (str : string) = {< tab = comment str tab >}

    method retrieve (l : [`All | `First of int]) (o : [`Acc | `Desc]) =
      (retrieve tab (match l with `All -> -1 | `First n -> n) o : retrieved)
    method toString (l : [`All | `First of int]) (o : [`Acc | `Desc]) = (Holder.toString (self#retrieve l o))

  end

let reason msg   = Some (new t msg)
let toString l o = function None -> "no description" | Some x -> x#toString l o
