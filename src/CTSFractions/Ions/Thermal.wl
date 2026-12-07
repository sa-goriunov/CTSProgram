(* ::Package:: *)

(* Copyright 2026 sa-goriunov sa.goriunov@yandex.ru *)
(* Licensed under Apache 2.0 *)


BeginPackage["CTS`Ions`Thermal`"];


ThermalIons::usage = "ThermalIons is an association, that calculates suspectibility and spectral density of the thermal ions.";


Begin["`Private`"];


Needs[               "CTS`Constants`"];
Needs["CTS`PlasmaDispersionFunction`"];
Needs[     "CTS`ThermalCalculations`"];


ThermalIons[PlasmaParams_Association, ThermalIonsData_Association, K_, W_List, delta_] := Module[{ X, L, y, r, B0, SalpeterAlpha, H, S0 },


X = Table[ (K["ks"] PlasmaParams["Ions"][[i]]["LarmorRi"])^2 / 2,  { i, Length[PlasmaParams["Ions"]]}];


L = Table[
        Ceiling[
            X[[i]] Sinh[beta] /. FindRoot[ Cosh[beta] - beta Sinh[beta] == 
                                         Log[ delta Abs[K["kp"]] PlasmaParams["Ions"][[i]]["Vti"] / (4 Pi X[[i]] PlasmaParams["Ions"][[i]]["Z"]^2 PlasmaParams["Ions"][[i]]["ni/ne"]) ] / X[[i]], {beta, 1.5}]
    ],
    { i, Length[PlasmaParams["Ions"]]}];


 r = Table[ ThermalCalculationsR[X[[i]], L[[i]]] , { i, Length[PlasmaParams["Ions"]]}];
B0 = Table[ ThermalCalculationsB0[r[[i]], L[[i]]] , { i, Length[PlasmaParams["Ions"]]}];


y = Table[ ThermalCalculationsY[W, PlasmaParams["Ions"][[i]]["Wci"], PlasmaParams["Ions"][[i]]["Vti"], K["kp"], L[[i]]], { i, Length[PlasmaParams["Ions"]]}];


SalpeterAlpha = 1 / (K["k"] PlasmaParams["DebyeL"]);


H = SalpeterAlpha^2 Sum[PlasmaParams["Ions"][[i]]["Z"]^2 PlasmaParams["Ions"][[i]]["ni/ne"](PlasmaParams["Te"]/PlasmaParams["Ti"])
                    (1 + ( W / (Sqrt[2] PlasmaParams["Ions"][[i]]["Vti"] K["kp"]) ) * ( ThermalCalculationsS0Z[ y[[i]], r[[i]], L[[i]]] + Map[ PlasmaDispersionFunctionZ, y[[i, L[[i]] + 1]]] ) / ( 1 + 2 B0[[i]] ) ), { i, Length[PlasmaParams["Ions"]]}];


S0 = Sqrt[2 Pi] / Abs[K["kp"]] * Sum[ PlasmaParams["Ions"][[i]]["Z"]^2 PlasmaParams["Ions"][[i]]["ni/ne"] (ThermalCalculationsS0Exp[ y[[i]], r[[i]], L[[i]]] + Exp[-y[[i, L[[i]] + 1]]^2]) / 
((1 + 2 B0[[i]]) PlasmaParams["Ions"][[i]]["Vti"]), {i, Length[PlasmaParams["Ions"]]} ];


(*Return*)
<|
   "SpectralDensityS0" -> S0,
     "SusceptibilityH" -> H
|>
];


End[];


EndPackage[];
