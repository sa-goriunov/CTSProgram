(* ::Package:: *)

(* Copyright 2026 sa-goriunov sa.goriunov@yandex.ru *)
(* Licensed under Apache 2.0 *)


BeginPackage["CTS`Electrons`Thermal`"];


ThermalElectrons::usage = "ThermalElectrons is an association, that calculates suspectibility and spectral density of the thermal electrons.";


Begin["`Private`"];


Needs[               "CTS`Constants`"];
Needs["CTS`PlasmaDispersionFunction`"];
Needs[     "CTS`ThermalCalculations`"];


ThermalElectrons[PlasmaParams_Association, ThermalElectronsData_Association, K_, W_List, delta_] := Module[{ L, y, r, B0, SalpeterAlpha, H, S0 },


L = Ceiling[
        (Sqrt[2 BoltzmannK PlasmaParams["Te"] K["kp"]^2 / ElectronMass] InverseErfc[Min[1, delta * PlasmaParams["Wce"] Pi^(-3/2) / 2 ]]) 
         / PlasmaParams["Wce"] 
    ];


 r = ThermalCalculationsR[(K["ks"] PlasmaParams["LarmorRe"])^2 / 2, L];
B0 = ThermalCalculationsB0[r, L];


y = ThermalCalculationsY[W, PlasmaParams["Wce"], PlasmaParams["Vte"], K["kp"], L];


SalpeterAlpha = 1 / (K["k"] PlasmaParams["DebyeL"]);


H = SalpeterAlpha^2 ( 1 + ( W / (Sqrt[2] PlasmaParams["Vte"] K["kp"]) ) * (( ThermalCalculationsS0Z[ y, r, L] + Map[ PlasmaDispersionFunctionZ, y[[L + 1]] ] ) / ( 1 + 2 B0 )) );


S0 = Sqrt[2 Pi] / (PlasmaParams["Vte"] Abs[K["kp"]]) ( ThermalCalculationsS0Exp[y, r, L] + Exp[ -y[[L + 1]]^2 ])/(1 + 2 B0);


(*Return*)
<|
   "SpectralDensityS0" -> S0,
     "SusceptibilityH" -> H
|>
];


End[];


EndPackage[];
