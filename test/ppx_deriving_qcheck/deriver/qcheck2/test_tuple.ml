type tup2 = int * int
[@@deriving qcheck2]

type tup3 = int * int * int
[@@deriving qcheck2]

type tup4 = int * int * int * int
[@@deriving qcheck2]

type tup5 = int * int * int * int * int
[@@deriving qcheck2]

type tup6 = int * int * int * int * int * int
[@@deriving qcheck2]

type tup7 = int * int * int * int * int * int * int
[@@deriving qcheck2]

type tup8 = int * int * int * int * int * int * int * int
[@@deriving qcheck2]

(* TODO: use these types to test generated values inside tuples.
   For now, having these ensure the compilation *)

(* The type parameter ['foo] and the type [foo] both used to get the
   generator [gen_foo] (#399) *)
type foo = int
[@@deriving qcheck2]

type 'foo s = 'foo * foo
[@@deriving qcheck2]

type float_s = float s
[@@deriving qcheck2]

let _ : float_s QCheck2.Gen.t = gen_float_s
