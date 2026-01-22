(* Exercise 1 *)

(* Write the min function which has type int * int -> int and returns the smaller of its two
arguments. *)
fun min a b = if a < b then a else b;

(* Write the fib function which has type int -> int and computes the nth Fibonacci number. *)
fun fib 0 = 0
  | fib 1 = 1
  | fib n = fib (n - 1) + fib (n - 2);

(* Write the isPrime function which has type int -> bool and determines whether or not its
argument is prime. *)


(* Write the function sumList which has type int list ->int and computes the sum of all of
the items in the list. *)
fun sumList [] = 0
  | sumList (x::xs) = x + sumList xs;

(* Write the function squareList which has type int list -> int list and returns a list of
the same length as its argument, where each item in the returned list is the square of the
corresponding item in the argument list. For example, squareList [2,5,1,3] should return
[4,25,1,9] *)
fun squareList [] = []
  | squareList (x::xs) = (x * x)::squareList xs;




