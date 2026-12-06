(* ::Package:: *)

(* ::Text:: *)
(*Written December 2nd, 2025.*)

(*Import*)

inputPath = 
  FileNameJoin[{NotebookDirectory[], 
    "Day" <> ToString[day] <> "Input.txt"}];

(*Setup*)

input = ToExpression[StringSplit[StringSplit[Import[inputPath], ","], "-"]];
ids = Flatten[Range @@ # & /@ input];

(*Part 1*)

Select[ids, !DuplicateFreeQ[Partition[#, Ceiling[Length[#]/2]] &@IntegerDigits[#]] &] // Total

(*Part 2*)

Select[ids, Min[Table[Length[Union[Partition[#, i]]], {i, Divisors[Length[#]][[;; -2]]}] &@IntegerDigits[#]] == 1 &] // Total