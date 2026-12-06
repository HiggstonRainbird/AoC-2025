(* ::Package:: *)

(* ::Text:: *)
(*Written December 5th, 2025.*)

(*Import*)

inputPath = 
  FileNameJoin[{NotebookDirectory[], 
    "Day" <> ToString[day] <> "Input.txt"}];

(*Setup*)

input = Import[inputPath, "List"];
ranges = ToExpression[StringSplit[#, "-"] & /@ Select[input, StringQ[#] && StringLength[#] > 0 &]];
ingredients = Select[input, IntegerQ];
allIntervals = IntervalUnion @@ (Interval[#] & /@ ranges);

(*Part 1*)

Count[ingredients, _?(IntervalMemberQ[allIntervals, #] &)]

(*Part 2*)

Total[(#[[2]] - #[[1]] + 1) & /@ (List @@ allIntervals)]