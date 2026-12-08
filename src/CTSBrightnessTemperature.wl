(* ::Package:: *)

(* Copyright 2026 sa-goriunov sa.goriunov@yandex.ru *)
(* Licensed under Apache 2.0 *)


BeginPackage["CTS`BrightnessTemperature`"];


CTSBrightnessTemperatureT::usage = "CTSBrightnessTemperatureT[F_List, PlasmaParams_Association, DiagnosticParams_Association, ElectronsFractions_List, IonsFractions_List, delta] is the temperature at which a black body would have to be in order to duplicate the observed received intensity of the plasma PlasmaParams with particals fractions ElectronsFractions and IonsFractions at frequencies F with precision delta.";


Begin["`Private`"];


Needs[            "CTS`Constants`"];
Needs[    "CTS`ConversionFactors`"];
Needs[           "CTS`WaveVector`"];
Needs[ "CTS`ParamsInitialisation`"];
Needs["CTS`GeometricalFormFactor`"];


Options[CTSBrightnessTemperatureT] = {"Noise" -> 0};


CTSBrightnessTemperatureT[F_List, PlasmaParamsInit_Association, DiagnosticParamsInit_Association, ElectronsFractions_List, IonsFractions_List, delta_, OptionsPattern[]] := Module[{w, W, K, G, He, Hi, Se0, Si0, T,
                                                                                                                                                                                     LongitudinalDielectricFunctionE,
                                                                                                                                                                                      PlasmaParams, DiagnosticParams,
                                                                                                                                                                       ElectronsFractionsParams, IonsFractionsParams},


    PlasmaParams =     PlasmaParamsInitialization[    PlasmaParamsInit];
DiagnosticParams = DiagnosticParamsInitialization[DiagnosticParamsInit];


w = F * GHztoradpersec; (*rad/sec*)
W = w - DiagnosticParams["WDiag"]; (*rad/sec*)
K = ScatteringWaveVector[DiagnosticParams, PlasmaParams];
G = GeometricalFormFactorG[w, DiagnosticParams, PlasmaParams];


ElectronsFractionsParams = #["Fraction"][PlasmaParams, #["Data"], K, W, delta] & /@ ElectronsFractions;
     IonsFractionsParams = #["Fraction"][PlasmaParams, #["Data"], K, W, delta] & /@      IonsFractions;


He = Sum[ ElectronsFractionsParams[[i]]["SusceptibilityH"], {i, Length[ElectronsFractionsParams]} ];
Hi = Sum[      IonsFractionsParams[[i]]["SusceptibilityH"], {i, Length[     IonsFractionsParams]} ];


LongitudinalDielectricFunctionE = 1 + He + Hi;


Se0 = Sum[ ElectronsFractionsParams[[i]]["SpectralDensityS0"], {i, Length[ElectronsFractionsParams]} ];
Si0 = Sum[      IonsFractionsParams[[i]]["SpectralDensityS0"], {i, Length[     IonsFractionsParams]} ];


T = Chop[ ClassicalElectronRadius^2 (2 Pi SpeedOfLightC / DiagnosticParams["WDiag"])^2 PlasmaParams["ne"] DiagnosticParams["PIn"] DiagnosticParams["Ob"] G *
( (Abs[1 - He/LongitudinalDielectricFunctionE])^2 Se0 + (Abs[He/LongitudinalDielectricFunctionE])^2 Si0 ) ];


(*Return*)
If[ OptionValue["Noise"] > 0, T + RandomVariate[ NormalDistribution[ 0, OptionValue["Noise"] Max[T]], Length[T] ], T ]
];


End[];


EndPackage[];
