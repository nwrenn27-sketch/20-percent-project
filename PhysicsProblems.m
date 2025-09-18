(* Physics Problem Generator *)

(* Kinematics Problem Generator *)
generateKinematicsProblem[] := Module[{initialVelocity, acceleration, time, problemType, question, solution},
  initialVelocity = RandomReal[{0, 50}];
  acceleration = RandomReal[{-10, 10}];
  time = RandomReal[{1, 20}];
  problemType = RandomChoice[{"velocity", "displacement"}];

  Switch[problemType,
    "velocity",
    question = "An object starts with an initial velocity of " <> ToString[NumberForm[initialVelocity, 3]] <> " m/s and accelerates at " <> ToString[NumberForm[acceleration, 3]] <> " m/s² for " <> ToString[NumberForm[time, 3]] <> " seconds. What is the final velocity?";
    solution = initialVelocity + acceleration*time,

    "displacement",
    question = "An object starts with an initial velocity of " <> ToString[NumberForm[initialVelocity, 3]] <> " m/s and accelerates at " <> ToString[NumberForm[acceleration, 3]] <> " m/s² for " <> ToString[NumberForm[time, 3]] <> " seconds. What is the displacement?";
    solution = initialVelocity*time + 0.5*acceleration*time^2
  ];

  {question, NumberForm[solution, 4]}
];

(* Electricity Problem Generator *)
generateElectricityProblem[] := Module[{voltage, resistance, problemType, question, solution},
  voltage = RandomReal[{1, 100}];
  resistance = RandomReal[{1, 1000}];
  problemType = RandomChoice[{"current", "power"}];

  Switch[problemType,
    "current",
    question = "A circuit has a voltage of " <> ToString[NumberForm[voltage, 3]] <> " V and a resistance of " <> ToString[NumberForm[resistance, 3]] <> " Ω. What is the current?";
    solution = voltage/resistance,

    "power",
    question = "A circuit has a voltage of " <> ToString[NumberForm[voltage, 3]] <> " V and a resistance of " <> ToString[NumberForm[resistance, 3]] <> " Ω. What is the power dissipated?";
    solution = voltage^2/resistance
  ];

  {question, NumberForm[solution, 4]}
];

(* Wave Problem Generator *)
generateWaveProblem[] := Module[{frequency, wavelength, speed, problemType, question, solution},
  frequency = RandomReal[{1, 1000}];
  wavelength = RandomReal[{0.1, 10}];
  problemType = RandomChoice[{"speed", "frequency"}];

  Switch[problemType,
    "speed",
    question = "A wave has a frequency of " <> ToString[NumberForm[frequency, 3]] <> " Hz and a wavelength of " <> ToString[NumberForm[wavelength, 3]] <> " m. What is the wave speed?";
    solution = frequency*wavelength,

    "frequency",
    speed = frequency*wavelength;
    question = "A wave has a speed of " <> ToString[NumberForm[speed, 3]] <> " m/s and a wavelength of " <> ToString[NumberForm[wavelength, 3]] <> " m. What is the frequency?";
    solution = speed/wavelength
  ];

  {question, NumberForm[solution, 4]}
];

(* Thermodynamics Problem Generator *)
generateThermodynamicsProblem[] := Module[{mass, specificHeat, deltaTemp, question, solution},
  mass = RandomReal[{0.1, 10}];
  specificHeat = RandomChoice[{4180, 900, 390, 2090}]; (* water, aluminum, copper, ice *)
  deltaTemp = RandomReal[{5, 100}];

  question = "How much heat is required to raise the temperature of " <> ToString[NumberForm[mass, 3]] <> " kg of a substance (specific heat = " <> ToString[specificHeat] <> " J/kg·K) by " <> ToString[NumberForm[deltaTemp, 3]] <> " K?";
  solution = mass*specificHeat*deltaTemp;

  {question, NumberForm[solution, 4]}
];

(* Main Functions *)
generateRandomProblem[] := RandomChoice[{
  generateKinematicsProblem[],
  generateElectricityProblem[],
  generateWaveProblem[],
  generateThermodynamicsProblem[]
}];

generateProblemSet[n_] := Table[generateRandomProblem[], n];

(* Display Functions *)
displayProblem[{question_, solution_}] := Print[question, "\nAnswer: ", solution, "\n"];

showProblem[] := displayProblem[generateRandomProblem[]];

showProblems[n_] := Do[displayProblem[generateRandomProblem[]], {i, n}];

(* Example Usage *)
Print["Physics Problem Generator Loaded!"];
Print["Try: showProblem[] or showProblems[5]"];