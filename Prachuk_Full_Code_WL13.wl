(* ::Package:: *)

(* \:041f\:043e\:0432\:043d\:0438\:0439 \:043f\:0440\:043e\:0433\:0440\:0430\:043c\:043d\:0438\:0439 \:043a\:043e\:0434 \:0434\:043b\:044f \:043a\:0432\:0430\:043b\:0456\:0444\:0456\:043a\:0430\:0446\:0456\:0439\:043d\:043e\:0457 \:0440\:043e\:0431\:043e\:0442\:0438 \:041c. \:041f\:0440\:0430\:0447\:0443\:043a.
   \:0421\:0435\:0440\:0435\:0434\:043e\:0432\:0438\:0449\:0435: Wolfram Mathematica 13.x / Wolfram Language.
   \:041f\:0440\:0438\:0437\:043d\:0430\:0447\:0435\:043d\:043d\:044f: \:0433\:0435\:043d\:0435\:0440\:0430\:0446\:0456\:044f/\:0456\:043c\:043f\:043e\:0440\:0442 \:0434\:0430\:043d\:0438\:0445, \:0441\:043f\:0435\:043a\:0442\:0440\:0430\:043b\:044c\:043d\:0438\:0439 \:0440\:043e\:0437\:0432'\:044f\:0437\:0443\:0432\:0430\:0447,
   \:043f\:0456\:0434\:0433\:043e\:0442\:043e\:0432\:043a\:0430 \:0432\:0438\:0431\:0456\:0440\:043e\:043a, \:043d\:0435\:0439\:0440\:043e\:043c\:0435\:0440\:0435\:0436\:0435\:0432\:0430 \:0456\:0434\:0435\:043d\:0442\:0438\:0444\:0456\:043a\:0430\:0446\:0456\:044f \:043f\:043e\:0442\:0435\:043d\:0446\:0456\:0430\:043b\:0443,
   \:043a\:0440\:043e\:0441-\:0432\:0430\:043b\:0456\:0434\:0430\:0446\:0456\:044f, \:043c\:0435\:0442\:0440\:0438\:043a\:0438, \:0432\:0435\:0440\:0438\:0444\:0456\:043a\:0430\:0446\:0456\:044f \:0456 \:0432\:0456\:0437\:0443\:0430\:043b\:0456\:0437\:0430\:0446\:0456\:044f. *)

ClearAll["Global`*"];
SeedRandom[2026];

(* ==================== 1. \:0413\:043b\:043e\:0431\:0430\:043b\:044c\:043d\:0456 \:043f\:0430\:0440\:0430\:043c\:0435\:0442\:0440\:0438 ==================== *)
xMin = -5.;
xMax = 15.;
a = 10.;
U0 = 200.;                 (* meV *)
cParam = 80.;              (* \:0435\:0444\:0435\:043a\:0442\:0438\:0432\:043d\:0438\:0439 \:043a\:0456\:043d\:0435\:0442\:0438\:0447\:043d\:0438\:0439 \:043a\:043e\:0435\:0444\:0456\:0446\:0456\:0454\:043d\:0442 \:0443 \:043c\:043e\:0434\:0435\:043b\:044c\:043d\:0438\:0445 \:043e\:0434\:0438\:043d\:0438\:0446\:044f\:0445 *)
nGrid = 81;
nLevels = 8;
xGrid = N@Subdivide[xMin, xMax, nGrid - 1];
hx = xGrid[[2]] - xGrid[[1]];

fullConfiguration = <|
  "TrainingSamples" -> 600,
  "KFolds" -> 4,
  "TrainingRounds" -> 3000,
  "BatchSize" -> 32,
  "LearningRate" -> 5.*10^-4,
  "HiddenWidth1" -> 128,
  "HiddenWidth2" -> 256,
  "ValidationFraction" -> 0.20
|>;

quickConfiguration = Join[fullConfiguration, <|
  "TrainingSamples" -> 120,
  "TrainingRounds" -> 120
|>];

(* ==================== 2. \:041f\:043e\:0442\:0435\:043d\:0446\:0456\:0430\:043b\:044c\:043d\:0456 \:043f\:0440\:043e\:0444\:0456\:043b\:0456 ==================== *)
ClearAll[Ua, Ub, Uc, Ud, Ue];
Ua[x_?NumericQ] := Piecewise[{{U0, x < 0.}, {0., 0. <= x <= a}, {U0, x > a}}];
Ub[x_?NumericQ] := Piecewise[{{U0, x < 0.}, {100. x/a, 0. <= x <= a}, {U0, x > a}}];
Uc[x_?NumericQ] := Piecewise[{{U0, x < 0.}, {100. (1. - Abs[x - a/2.]/(a/2.)), 0. <= x <= a}, {U0, x > a}}];
Ud[x_?NumericQ] := Piecewise[{{U0, x < 0.}, {U0 ((x - a/2.)/(a/2.))^2, 0. <= x <= a}, {U0, x > a}}];
Ue[x_?NumericQ] := Piecewise[{{U0, x < 0.}, {150. (1. - Exp[-x/2.]), 0. <= x <= a}, {U0, x > a}}];

ClearAll[PotentialVector];
PotentialVector[fun_] := N[fun /@ xGrid];

ClearAll[RandomPotentialParameters, RandomPotentialVector];
RandomPotentialParameters[] := Module[{type, height, center, width, slope, curvature},
  type = RandomChoice[{"Rectangular", "Linear", "Triangular", "Parabolic", "Exponential", "DoubleBarrier"}];
  height = RandomReal[{80., 240.}];
  center = RandomReal[{3., 7.}];
  width = RandomReal[{1.0, 4.5}];
  slope = RandomReal[{0.4, 1.4}];
  curvature = RandomReal[{0.5, 1.8}];
  <|"Type" -> type, "Height" -> height, "Center" -> center, "Width" -> width,
    "Slope" -> slope, "Curvature" -> curvature|>
];

RandomPotentialVector[p_Association] := Module[{type, h, c, w, s, q, f},
  {type, h, c, w, s, q} = Lookup[p, {"Type", "Height", "Center", "Width", "Slope", "Curvature"}];
  f[x_?NumericQ] := Switch[type,
    "Rectangular", Piecewise[{{h, x < 0.}, {0., 0. <= x <= a}, {h, x > a}}],
    "Linear", Piecewise[{{h, x < 0.}, {Min[h, h s x/a], 0. <= x <= a}, {h, x > a}}],
    "Triangular", Piecewise[{{h, x < 0.}, {h Max[0., 1. - Abs[x - c]/Max[w, 10^-6]], 0. <= x <= a}, {h, x > a}}],
    "Parabolic", Piecewise[{{h, x < 0.}, {Min[h, h q ((x - c)/Max[w, 10^-6])^2], 0. <= x <= a}, {h, x > a}}],
    "Exponential", Piecewise[{{h, x < 0.}, {h (1. - Exp[-s Max[x, 0.]/Max[w, 10^-6]]), 0. <= x <= a}, {h, x > a}}],
    "DoubleBarrier", Piecewise[{{0., x < 0.}, {h, Abs[x - (c - w)] <= w/3.}, {h, Abs[x - (c + w)] <= w/3.}, {0., 0. <= x <= a}, {0., x > a}}],
    _, 0.
  ];
  N[f /@ xGrid]
];

(* ==================== 3. \:0421\:043a\:0456\:043d\:0447\:0435\:043d\:043d\:043e-\:0440\:0456\:0437\:043d\:0438\:0446\:0435\:0432\:0438\:0439 \:0441\:043f\:0435\:043a\:0442\:0440\:0430\:043b\:044c\:043d\:0438\:0439 \:0440\:043e\:0437\:0432'\:044f\:0437\:0443\:0432\:0430\:0447 ==================== *)
ClearAll[HamiltonianMatrix];
HamiltonianMatrix[u_List] := Module[{n, diag, off},
  n = Length[u] - 2;
  diag = ConstantArray[2. cParam/hx^2, n] + u[[2 ;; -2]];
  off = ConstantArray[-cParam/hx^2, n - 1];
  SparseArray[{Band[{1, 1}] -> diag, Band[{1, 2}] -> off, Band[{2, 1}] -> off}, {n, n}]
];

ClearAll[QuantumSpectrum];
QuantumSpectrum[u_List, levels_Integer:nLevels] := Module[{h, vals},
  h = HamiltonianMatrix[u];
  vals = Sort@N@Eigenvalues[Normal[h]];
  Take[vals, Min[levels, Length[vals]]]
];

ClearAll[QuantumStates];
QuantumStates[u_List, levels_Integer:3] := Module[{h, vals, vecs, ord, take, fullVecs},
  h = HamiltonianMatrix[u];
  {vals, vecs} = Eigensystem[Normal[h]];
  ord = Ordering[vals];
  take = Take[ord, Min[levels, Length[ord]]];
  vals = vals[[take]];
  vecs = vecs[[take]];
  fullVecs = (Normalize@Join[{0.}, #, {0.}] &) /@ vecs;
  {N@vals, N@fullVecs}
];

(* ==================== 4. \:0424\:043e\:0440\:043c\:0443\:0432\:0430\:043d\:043d\:044f \:043d\:0430\:0432\:0447\:0430\:043b\:044c\:043d\:0438\:0445 \:0434\:0430\:043d\:0438\:0445 ==================== *)
ClearAll[NormalizeSpectrum, NormalizePotential, DenormalizePotential];
NormalizeSpectrum[e_List] := Module[{scale = Max[1., Max@Abs[e]]}, N[e/scale]];
NormalizePotential[u_List] := N[u/U0];
DenormalizePotential[v_List] := N[U0 v];

ClearAll[GenerateSample];
GenerateSample[] := Module[{p, u, e},
  p = RandomPotentialParameters[];
  u = RandomPotentialVector[p];
  e = QuantumSpectrum[u, nLevels];
  <|
    "Parameters" -> p,
    "Potential" -> u,
    "Spectrum" -> e,
    "Input" -> NormalizeSpectrum[e],
    "Target" -> NormalizePotential[u]
  |>
];

ClearAll[GenerateDataset];
GenerateDataset[n_Integer:600] := Table[GenerateSample[], {n}];

ClearAll[ImportExperimentalCSV];
ImportExperimentalCSV[file_String] := Module[{raw, numeric},
  raw = Import[file, "CSV"];
  numeric = Select[raw, VectorQ[#, NumericQ] &];
  N@numeric
];

ClearAll[DatasetRules];
DatasetRules[data_List] := (Lookup[#, "Input"] -> Lookup[#, "Target"]) & /@ data;

(* ==================== 5. \:041d\:0435\:0439\:0440\:043e\:043c\:0435\:0440\:0435\:0436\:0435\:0432\:0430 \:043c\:043e\:0434\:0435\:043b\:044c ==================== *)
ClearAll[BuildIdentificationNet];
BuildIdentificationNet[cfg_Association:fullConfiguration] := NetChain[
  {
    LinearLayer[Lookup[cfg, "HiddenWidth1"]],
    ElementwiseLayer[Tanh],
    LinearLayer[Lookup[cfg, "HiddenWidth2"]],
    ElementwiseLayer[Tanh],
    LinearLayer[nGrid]
  },
  "Input" -> nLevels,
  "Output" -> nGrid
];

ClearAll[TrainIdentificationNet];
TrainIdentificationNet[data_List, cfg_Association:fullConfiguration] := Module[{net, rules},
  net = BuildIdentificationNet[cfg];
  rules = DatasetRules[data];
  NetTrain[
    net,
    rules,
    LossFunction -> MeanSquaredLossLayer[],
    BatchSize -> Lookup[cfg, "BatchSize"],
    MaxTrainingRounds -> Lookup[cfg, "TrainingRounds"],
    Method -> {"ADAM", "LearningRate" -> Lookup[cfg, "LearningRate"]},
    TargetDevice -> "CPU"
  ]
];

(* ==================== 6. \:041c\:0435\:0442\:0440\:0438\:043a\:0438 \:044f\:043a\:043e\:0441\:0442\:0456 \:0442\:0430 \:0444\:0456\:0437\:0438\:0447\:043d\:0430 \:0432\:0435\:0440\:0438\:0444\:0456\:043a\:0430\:0446\:0456\:044f ==================== *)
ClearAll[MSEMetric, MAPERegularized, SpectrumRelativeError, BoundaryPenalty, SmoothnessPenalty];
MSEMetric[a_List, b_List] := N@Mean[(N[a] - N[b])^2];
MAPERegularized[a_List, b_List, eps_:10^-3] := N@100. Mean[Abs[(N[a] - N[b])/(Abs[N[b]] + eps)]];
SpectrumRelativeError[ePred_List, eTrue_List, eps_:10^-9] := N@100. Mean[Abs[(N[ePred] - N[eTrue])/(Abs[N[eTrue]] + eps)]];
BoundaryPenalty[u_List] := N@Mean[{(First[u] - U0)^2, (Last[u] - U0)^2}]/U0^2;
SmoothnessPenalty[u_List] := N@Mean[Differences[u, 2]^2]/U0^2;

ClearAll[PhysicsMetrics];
PhysicsMetrics[predictedU_List, targetU_List, targetSpectrum_List] := Module[{predSpectrum},
  predSpectrum = QuantumSpectrum[predictedU, Length[targetSpectrum]];
  <|
    "MSEPotential" -> MSEMetric[predictedU/U0, targetU/U0],
    "MAPEPotentialPercent" -> MAPERegularized[predictedU/U0, targetU/U0],
    "EigenvalueRelativeErrorPercent" -> SpectrumRelativeError[predSpectrum, targetSpectrum],
    "BoundaryPenalty" -> BoundaryPenalty[predictedU],
    "SmoothnessPenalty" -> SmoothnessPenalty[predictedU]
  |>
];

ClearAll[TotalPhysicsInformedScore];
TotalPhysicsInformedScore[metrics_Association, weights_:<|"Data" -> 1., "Spectrum" -> 0.15, "Boundary" -> 0.10, "Smooth" -> 0.02|>] :=
  Lookup[weights, "Data"] Lookup[metrics, "MSEPotential"] +
  Lookup[weights, "Spectrum"] (Lookup[metrics, "EigenvalueRelativeErrorPercent"]/100.)^2 +
  Lookup[weights, "Boundary"] Lookup[metrics, "BoundaryPenalty"] +
  Lookup[weights, "Smooth"] Lookup[metrics, "SmoothnessPenalty"];

(* ==================== 7. \:0406\:0434\:0435\:043d\:0442\:0438\:0444\:0456\:043a\:0430\:0446\:0456\:044f \:043f\:043e\:0442\:0435\:043d\:0446\:0456\:0430\:043b\:0443 ==================== *)
ClearAll[IdentifyPotential];
IdentifyPotential[net_, spectrum_List] := Module[{normalized, pred},
  normalized = NormalizeSpectrum[spectrum];
  pred = net[normalized];
  DenormalizePotential[Clip[N@pred, {0., 1.25}]]
];

ClearAll[EvaluateSample];
EvaluateSample[net_, sample_Association] := Module[{predU, metrics},
  predU = IdentifyPotential[net, Lookup[sample, "Spectrum"]];
  metrics = PhysicsMetrics[predU, Lookup[sample, "Potential"], Lookup[sample, "Spectrum"]];
  <|"PredictedPotential" -> predU, "Metrics" -> metrics,
    "Score" -> TotalPhysicsInformedScore[metrics]|>
];

(* ==================== 8. K-fold \:043a\:0440\:043e\:0441-\:0432\:0430\:043b\:0456\:0434\:0430\:0446\:0456\:044f ==================== *)
ClearAll[KFoldIndices];
KFoldIndices[n_Integer, k_Integer:4, seed_Integer:2026] := Module[{idx, chunks},
  SeedRandom[seed];
  idx = RandomSample@Range[n];
  chunks = Partition[idx, UpTo[Ceiling[n/k]]];
  Table[
    <|"Test" -> chunks[[i]], "Train" -> Complement[idx, chunks[[i]]]|>,
    {i, Length[chunks]}
  ]
];

ClearAll[CrossValidateIdentificationNet];
CrossValidateIdentificationNet[data_List, k_Integer:4, cfg_Association:quickConfiguration] := Module[
  {folds, reports, trainData, testData, net, evals},
  folds = KFoldIndices[Length[data], k];
  reports = Table[
    trainData = data[[folds[[f]]["Train"]]];
    testData = data[[folds[[f]]["Test"]]];
    net = TrainIdentificationNet[trainData, cfg];
    evals = EvaluateSample[net, #] & /@ testData;
    <|
      "Fold" -> f,
      "Network" -> net,
      "MeanMSE" -> Mean[Lookup[Lookup[evals, "Metrics"], "MSEPotential"]],
      "MeanMAPEPercent" -> Mean[Lookup[Lookup[evals, "Metrics"], "MAPEPotentialPercent"]],
      "MeanEigenErrorPercent" -> Mean[Lookup[Lookup[evals, "Metrics"], "EigenvalueRelativeErrorPercent"]],
      "MeanScore" -> Mean[Lookup[evals, "Score"]]
    |>,
    {f, Length[folds]}
  ];
  reports
];

(* ==================== 9. \:0422\:0435\:0441\:0442\:043e\:0432\:0456 \:0441\:0446\:0435\:043d\:0430\:0440\:0456\:0457 ==================== *)
ClearAll[ReferencePotentials];
ReferencePotentials[] := <|
  "A_Rectangular" -> PotentialVector[Ua],
  "B_Linear" -> PotentialVector[Ub],
  "C_Triangular" -> PotentialVector[Uc],
  "D_Parabolic" -> PotentialVector[Ud],
  "E_Exponential" -> PotentialVector[Ue]
|>;

ClearAll[SpectralSolverSelfTest];
SpectralSolverSelfTest[] := Module[{refs, spectra},
  refs = ReferencePotentials[];
  spectra = Map[QuantumSpectrum[#, 3] &, refs];
  <|"GridPoints" -> nGrid, "SpatialStepNM" -> hx, "Spectra" -> spectra,
    "AllFinite" -> And @@ (VectorQ[#, NumericQ] & /@ Values[spectra])|>
];

ClearAll[PotentialNoiseRobustnessTest];
PotentialNoiseRobustnessTest[net_, u_List, noiseMEV_:4.] := Module[{e, noisyE, pred},
  e = QuantumSpectrum[u, nLevels];
  noisyE = e + RandomReal[{-noiseMEV, noiseMEV}, Length[e]];
  pred = IdentifyPotential[net, noisyE];
  <|"CleanSpectrum" -> e, "NoisySpectrum" -> noisyE,
    "PredictedPotential" -> pred, "Metrics" -> PhysicsMetrics[pred, u, e]|>
];

(* ==================== 10. \:0412\:0456\:0437\:0443\:0430\:043b\:0456\:0437\:0430\:0446\:0456\:044f ==================== *)
ClearAll[PotentialIdentificationPlot];
PotentialIdentificationPlot[trueU_List, identifiedU_List, label_String:""] := ListLinePlot[
  {Transpose[{xGrid, trueU}], Transpose[{xGrid, identifiedU}]},
  PlotLegends -> {"Reference U(x)", "Identified U(x)"},
  Frame -> True,
  FrameLabel -> {"x (nm)", "U (meV)"},
  PlotRange -> All,
  PlotLabel -> label,
  ImageSize -> Large
];

ClearAll[StatePlot];
StatePlot[u_List, levels_Integer:3] := Module[{states, vals, vecs, curves},
  {vals, vecs} = QuantumStates[u, levels];
  curves = Table[vals[[i]] + 40. Abs[vecs[[i]]]^2, {i, Length[vals]}];
  ListLinePlot[
    Join[{Transpose[{xGrid, u}]}, (Transpose[{xGrid, #}] &) /@ curves],
    Frame -> True,
    FrameLabel -> {"x (nm)", "Energy / scaled probability"},
    PlotRange -> All,
    ImageSize -> Large
  ]
];

ClearAll[ValidationDashboard];
ValidationDashboard[net_, sample_Association] := Module[{ev, pred, true, p1, p2},
  ev = EvaluateSample[net, sample];
  pred = ev["PredictedPotential"];
  true = sample["Potential"];
  p1 = PotentialIdentificationPlot[true, pred, "Potential identification"];
  p2 = BarChart[Values[ev["Metrics"]], ChartLabels -> Keys[ev["Metrics"]], ImageSize -> Large];
  Column[{p1, Dataset[ev["Metrics"]], p2}]
];

(* ==================== 11. \:0415\:043a\:0441\:043f\:043e\:0440\:0442 \:0440\:0435\:0437\:0443\:043b\:044c\:0442\:0430\:0442\:0456\:0432 ==================== *)
ClearAll[ExportValidationResult];
ExportValidationResult[result_Association, baseName_String:"validation"] := Module[{dir},
  dir = If[Quiet@Check[NotebookDirectory[], $Failed] === $Failed, Directory[], NotebookDirectory[]];
  Export[FileNameJoin[{dir, baseName <> "_metrics.csv"}], Normal@result["Metrics"]];
  Export[FileNameJoin[{dir, baseName <> "_potential.csv"}],
    Transpose[{xGrid, result["PredictedPotential"]}]];
  dir
];

(* ==================== 12. \:041f\:043e\:0432\:043d\:0438\:0439 \:0440\:043e\:0431\:043e\:0447\:0438\:0439 \:0441\:0446\:0435\:043d\:0430\:0440\:0456\:0439 ==================== *)
ClearAll[RunFullWorkflow];
RunFullWorkflow[cfg_Association:quickConfiguration] := Module[{data, split, train, test, net, evaluations, summary},
  data = GenerateDataset[Lookup[cfg, "TrainingSamples"]];
  split = Round[(1. - Lookup[cfg, "ValidationFraction"]) Length[data]];
  train = Take[data, split];
  test = Drop[data, split];
  net = TrainIdentificationNet[train, cfg];
  evaluations = EvaluateSample[net, #] & /@ test;
  summary = <|
    "Network" -> net,
    "TrainingSet" -> train,
    "TestSet" -> test,
    "Evaluations" -> evaluations,
    "MeanMSE" -> Mean[Lookup[Lookup[evaluations, "Metrics"], "MSEPotential"]],
    "MeanMAPEPercent" -> Mean[Lookup[Lookup[evaluations, "Metrics"], "MAPEPotentialPercent"]],
    "MeanEigenErrorPercent" -> Mean[Lookup[Lookup[evaluations, "Metrics"], "EigenvalueRelativeErrorPercent"]]
  |>;
  summary
];

(* ==================== 13. \:0412\:0456\:0434\:0442\:0432\:043e\:0440\:0435\:043d\:043d\:044f \:043a\:043e\:043d\:0442\:0440\:043e\:043b\:044c\:043d\:0438\:0445 \:043f\:0440\:043e\:0444\:0456\:043b\:0456\:0432 \:0456\:0437 \:0432\:0438\:0445\:0456\:0434\:043d\:043e\:0433\:043e Testing.nb ==================== *)
ClearAll[getQuantumStatesLegacy, makePlotLegacy];
getQuantumStatesLegacy[U_] := Module[{vals, funs, sortedIndices},
  {vals, funs} = NDEigensystem[
    {-cParam f''[x] + U[x] f[x], DirichletCondition[f[x] == 0, True]},
    f[x], {x, -5, 15}, 3,
    Method -> {"SpatialDiscretization" -> {"FiniteElement", "MeshOptions" -> {"MaxCellMeasure" -> 0.01}}}
  ];
  sortedIndices = Ordering[vals];
  {vals[[sortedIndices]], funs[[sortedIndices]]}
];

makePlotLegacy[U_, label_] := Module[{states, vals, funs, plotUTrue, plotUNoisy, plotPsi, plotLevels},
  states = getQuantumStatesLegacy[U];
  vals = states[[1]];
  funs = states[[2]];
  plotUTrue = Plot[U[x], {x, -5, 15}, PlotStyle -> {Thickness[0.008], Darker[Blue]}, Exclusions -> None];
  plotUNoisy = ListPlot[
    Table[{x, U[x] + RandomReal[{-4, 4}]}, {x, -5, 15, 0.25}],
    PlotStyle -> Directive[Red, PointSize[0.01]], DataRange -> {-5, 15}
  ];
  plotPsi = Plot[
    Evaluate@Table[vals[[i]] + 150. (funs[[i]][x]^2), {i, Length[vals]}],
    {x, -5, 15},
    PlotStyle -> Table[Directive[Thickness[0.003], ColorData[97][i]], {i, Length[vals]}],
    Filling -> Table[i -> {Axis, vals[[i]]}, {i, Length[vals]}],
    FillingStyle -> Table[Directive[Opacity[0.35], ColorData[97][i]], {i, Length[vals]}],
    Exclusions -> None, PlotPoints -> 200
  ];
  plotLevels = Graphics@Table[
    {Dashed, GrayLevel[0.3], Thickness[0.003], Line[{{-5, vals[[i]]}, {15, vals[[i]]}}]},
    {i, Length[vals]}
  ];
  Show[
    plotUTrue, plotLevels, plotPsi, plotUNoisy,
    PlotRange -> {{-5, 15}, {-20, 250}}, AspectRatio -> 0.6,
    Frame -> True, FrameLabel -> {"x (nm)", "U (meV)"}, ImageSize -> 500,
    Epilog -> {Text[Style[label, 22, Bold, Black], Scaled[{0.92, 0.9}]]}
  ]
];

ClearAll[BuildLegacyReferencePlots];
BuildLegacyReferencePlots[] := <|
  "a" -> makePlotLegacy[Ua, "a)"],
  "b" -> makePlotLegacy[Ub, "b)"],
  "c" -> makePlotLegacy[Uc, "c)"],
  "d" -> makePlotLegacy[Ud, "d)"],
  "e" -> makePlotLegacy[Ue, "e)"]
|>;

(* ==================== 14. \:041f\:0440\:0438\:043a\:043b\:0430\:0434\:0438 \:0437\:0430\:043f\:0443\:0441\:043a\:0443 ==================== *)
(*
   1) \:0428\:0432\:0438\:0434\:043a\:0430 \:043f\:0435\:0440\:0435\:0432\:0456\:0440\:043a\:0430 \:0441\:043f\:0435\:043a\:0442\:0440\:0430\:043b\:044c\:043d\:043e\:0433\:043e \:043c\:043e\:0434\:0443\:043b\:044f:
      SpectralSolverSelfTest[]

   2) \:0428\:0432\:0438\:0434\:043a\:0438\:0439 \:043d\:0430\:0432\:0447\:0430\:043b\:044c\:043d\:0438\:0439 \:043f\:0440\:043e\:0433\:0456\:043d:
      workflow = RunFullWorkflow[quickConfiguration];
      net = workflow["Network"];
      ValidationDashboard[net, First[workflow["TestSet"]]]

   3) \:041f\:043e\:0432\:043d\:0438\:0439 \:0440\:0435\:0436\:0438\:043c \:0434\:0438\:043f\:043b\:043e\:043c\:043d\:043e\:0457:
      full = RunFullWorkflow[fullConfiguration];

   4) \:0427\:043e\:0442\:0438\:0440\:0438\:043a\:0440\:0430\:0442\:043d\:0430 \:043a\:0440\:043e\:0441-\:0432\:0430\:043b\:0456\:0434\:0430\:0446\:0456\:044f:
      data = GenerateDataset[fullConfiguration["TrainingSamples"]];
      cv = CrossValidateIdentificationNet[data, 4, quickConfiguration];
      Dataset[KeyDrop[#, "Network"] & /@ cv]

   5) \:041a\:043e\:043d\:0442\:0440\:043e\:043b\:044c\:043d\:0456 \:043f\:0440\:043e\:0444\:0456\:043b\:0456 \:0437 \:0432\:0438\:0445\:0456\:0434\:043d\:043e\:0433\:043e Testing.nb:
      legacyPlots = BuildLegacyReferencePlots[];
      legacyPlots["a"]
*)
