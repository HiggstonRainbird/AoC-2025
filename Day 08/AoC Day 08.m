(* ::Package:: *)

(* ::Text:: *)
(*Written December 8th, 2025.*)

(*Import*)

inputPath = 
  FileNameJoin[{NotebookDirectory[], 
    "Day" <> ToString[day] <> "Input.txt"}];

(*Setup*)

input = Import[inputPath, "CSV"];
pairs = SortBy[
  Subsets[Range[Length[input]], {2}], 
  N@EuclideanDistance[input[[#[[1]]]], input[[#[[2]]]]] &];

(*Part 1*)

Times @@ (Length /@ ConnectedComponents[Graph[#[[1]] \[UndirectedEdge] #[[2]] & /@ pairs[[;; 1000]]]])[[;;3]]

(*Part 2*)

fullyConnected = \[Infinity];
Do[
 g = Graph[#[[1]] \[UndirectedEdge] #[[2]] & /@ pairs[[;; n]]];
 If [Length@VertexList[g] == Length[input] && 
   Length[ConnectedComponents[g]] == 1, first = n; Break[]],
 {n, 1, Length[pairs]}];
Times @@ input[[pairs[[first]], 1]]