(* ::Package:: *)

(* Copyright 2026 sa-goriunov sa.goriunov@yandex.ru *)
(* Licensed under Apache 2.0 *)


BeginPackage["CTS`PlasmaDispersionFunction`"];


PlasmaDispersionFunctionZ::usage = "PlasmaDispersionFunctionZ[x_List] calculates the plasma dispersion function with real arguments x.";


            ImOfFaddeevaWDeclaration::usage = "The declaration of LibraryFunction[\"w_im\"][x].";
PlasmaDispersionFunctionZDeclaration::usage = "The declaration of PlasmaDispersionFunctionZ[x_List].";


CTSZ::usage = "Subfunction for compiling PlasmaDispersionFunctionZDeclaration.";


Begin["`Private`"];


Needs["CCompilerDriver`"];


(*Src: NRL Plasma Formulary revised, J.D. Huba, 2004*)


FaddeevaPackage = CreateLibrary[ { FileNameJoin[{ParentDirectory[DirectoryName[$InputFileName]], "vendor", "Faddeeva package", "Faddeeva.cc"}] }, "TheFaddeevaPackage", 
"Language" -> "C++", "IncludeDirectories" -> { FileNameJoin[{ParentDirectory[DirectoryName[$InputFileName]], "vendor", "Faddeeva package"}] } ];


ImOfFaddeevaWDeclaration = LibraryFunctionDeclaration["w_im", FaddeevaPackage, {"CDouble"} -> "CDouble"];


PlasmaDispersionFunctionZDeclaration = FunctionDeclaration[ CTSZ, Typed[ {"PackedArray"::["Real64", 1]} -> "PackedArray"::["ComplexReal64", 1]] @
Function[ x, Map[ Sqrt[Pi] (I Exp[- #^2] - LibraryFunction["w_im"][#] ) &, x ] ]];


PlasmaDispersionFunctionZ = FunctionCompile[ {ImOfFaddeevaWDeclaration, PlasmaDispersionFunctionZDeclaration}, Function[Typed[ x, "PackedArray"::["Real64", 1]], CTSZ[x]] ];


End[];


EndPackage[];
