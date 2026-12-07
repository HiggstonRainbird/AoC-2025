(* ::Package:: *)

(* ::Text:: *)
(*Written December 9th, 2025.*)

(*Import*)

inputPath = 
  FileNameJoin[{NotebookDirectory[], 
    "Day" <> ToString[day] <> "Input.txt"}];

(*Setup*)

input = Import[inputPath, "CSV"];

(*Part 1*)

Max[Times @@ (Abs[#[[1]] - #[[2]]] + 1) & /@ Subsets[input, {2}]]

(*Part 2*)

actualInput = input;

uniqueX = Union[actualInput[[;; , 1]]];
xReplacement = Thread[# -> Range[Length[#]] &@uniqueX];

uniqueY = Union[actualInput[[;; , 2]]];
yReplacement = Thread[# -> Range[Length[#]] &@uniqueY];

rectangles = 
  ReverseSortBy[Rectangle @@@ Subsets[actualInput, {2}], 
   Times @@ (Abs[#[[1]] - #[[2]]] + 1) &];

extend[{pair1_, pair2_}] :=
  Module[{diff = pair2 - pair1}, 
   Table[pair1 + i diff/Total[diff], {i, 0, Total[diff], 
     Sign[Total[diff]]}]];

createPolygon[in_] :=
  Normal[
   SparseArray[
    Flatten[extend /@ Join[Partition[in, 2, 1], {{in[[-1]], in[[1]]}}], 1] -> 1]
    ];

fillPolygon[in_] :=
  Round[Normal[
    Image`InternalImageData[
     FillingTransform[
      Image[in]]
     ]]];

fullPolygon = fillPolygon[createPolygon[
    Transpose[
     {actualInput[[;; , 1]] /. xReplacement,
      actualInput[[;; , 2]] /. yReplacement}]
    ]];

checkRectangle[Rectangle[{a_, b_}, {c_, d_}], array_] :=
  Module[{aNew, bNew, cNew, dNew},
   {aNew, cNew} = {a, c} /. xReplacement;
   {bNew, dNew} = {b, d} /. yReplacement;
   Max[Join[
      {1 - array[[aNew ;; cNew ;; Sign[cNew - aNew], bNew]]},
      {1 - array[[cNew, bNew ;; dNew ;; Sign[dNew - bNew]]]},
      {1 - array[[cNew ;; aNew ;; Sign[aNew - cNew], dNew]]},
      {1 - array[[aNew, dNew ;; bNew ;; Sign[bNew - dNew]]]}]] == 0
   ];

Times @@ (Abs[#[[1]] - #[[2]]] + 1) &@ SelectFirst[rectangles, checkRectangle[#, fullPolygon] &]