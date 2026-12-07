(* ::Package:: *)

(* ::Text:: *)
(*Written December 6th, 2025.*)

(*Import*)

inputPath = 
  FileNameJoin[{NotebookDirectory[], 
    "Day" <> ToString[day] <> "Input.txt"}];

(*Setup*)

toExpression[inputText_] :=
  Map[
   If[! IntegerQ[#] && StringMatchQ[#, DigitCharacter ..], ToExpression[#], #] &,
   inputText,
   {Depth[inputText] - 1, Depth[inputText]}];

(*Part 1*)

input = Transpose[toExpression[Import[inputPath, "Table"]]];
Total[If[#[[-1]] == "*", Times @@ #[[;; -2]], Total[#[[;; -2]]]] & /@ input]

(*Part 2*)

stringForm = StringSplit[Import[inputPath], "\n"];
operatorPositions = StringPosition[stringForm[[-1]], Alternatives["*", "+"]][[;; , 1]];
partitions = 
  Join[
    Partition[operatorPositions, 2, 1], 
    {{operatorPositions[[-1]], StringLength[stringForm[[1]]] + 2}}];
operators = StringSplit[stringForm[[-1]]];