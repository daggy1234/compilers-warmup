
(* Q1 *)
datatype expr =
NUM of int
| PLUS of expr * expr
| MINUS of expr * expr
| TIMES of expr * expr
| DIV of expr * expr
| F of expr list * (int list -> int);

fun eval (NUM n) = n
  | eval (PLUS (e1, e2)) = eval e1 + eval e2
  | eval (MINUS (e1, e2)) = eval e1 - eval e2
  | eval (TIMES (e1, e2)) = eval e1 * eval e2
  | eval (DIV (e1, e2)) = eval e1 div eval e2
  | eval (F (args, f)) = f (map eval args);

(* Q2 *)
fun flatten xs = foldr (fn (x, acc) => x @ acc) [] xs;

(* Q3 *)
fun mymap f x = foldl (fn (x,acc) =>  (f x) :: acc) [] x;

(* Q4 *)
fun myfilter cond x = foldl (fn (y, acc) => if cond y then y :: acc else acc) [] x;

(* Q5 *)
fun count cond x = foldl (fn (y, acc) => if cond y then acc + 1 else acc) 0 x;

(* Q6 *)
fun unwrap NONE = []
  | unwrap (SOME x) = [x];

fun myPartial f xs = foldr (fn (x, acc) => unwrap (f x) @ acc) [] xs;

