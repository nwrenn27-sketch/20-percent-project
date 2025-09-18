(* Physics Problem Generator *)
(* Generates random physics problems across various topics *)

(* Kinematics Problem Generator *)
generateKinematicsProblem[] := Module[{initialVelocity, acceleration, time, problemType, question, solution},
  initialVelocity = RandomReal[{0, 50}];
  acceleration = RandomReal[{-10, 10}];
  time = RandomReal[{1, 20}];
  problemType = RandomChoice[{"velocity", "displacement", "finalVelocity"}];

  Switch[problemType,
    "velocity",
    question = StringTemplate[
      "An object starts with an initial velocity of `1` m/s and accelerates at `2` m/s² for `3` seconds. What is the final velocity?"
    ][NumberForm[initialVelocity, 3], NumberForm[acceleration, 3], NumberForm[time, 3]];
    solution = initialVelocity + acceleration*time,

    "displacement",
    question = StringTemplate[
      "An object starts with an initial velocity of `1` m/s and accelerates at `2` m/s² for `3` seconds. What is the displacement?"
    ][NumberForm[initialVelocity, 3], NumberForm[acceleration, 3], NumberForm[time, 3]];
    solution = initialVelocity*time + 0.5*acceleration*time^2
  ];

  Association[
    "Question" -> question,
    "Solution" -> NumberForm[solution, 4],
    "Type" -> "Kinematics"
  ]
];

(* Electricity Problem Generator *)
generateElectricityProblem[] := Module[{voltage, resistance, current, power, problemType, question, solution},
  voltage = RandomReal[{1, 100}];
  resistance = RandomReal[{1, 1000}];
  problemType = RandomChoice[{"current", "power", "voltage"}];

  Switch[problemType,
    "current",
    question = StringTemplate[
      "A circuit has a voltage of `1` V and a resistance of `2` Ω. What is the current?"
    ][NumberForm[voltage, 3], NumberForm[resistance, 3]];
    solution = voltage/resistance,

    "power",
    question = StringTemplate[
      "A circuit has a voltage of `1` V and a resistance of `2` Ω. What is the power dissipated?"
    ][NumberForm[voltage, 3], NumberForm[resistance, 3]];
    solution = voltage^2/resistance
  ];

  Association[
    "Question" -> question,
    "Solution" -> NumberForm[solution, 4],
    "Type" -> "Electricity"
  ]
];

(* Wave Problem Generator *)
generateWaveProblem[] := Module[{frequency, wavelength, speed, amplitude, problemType, question, solution},
  frequency = RandomReal[{1, 1000}];
  wavelength = RandomReal[{0.1, 10}];
  amplitude = RandomReal[{0.1, 5}];
  problemType = RandomChoice[{"speed", "frequency", "wavelength"}];

  Switch[problemType,
    "speed",
    question = StringTemplate[
      "A wave has a frequency of `1` Hz and a wavelength of `2` m. What is the wave speed?"
    ][NumberForm[frequency, 3], NumberForm[wavelength, 3]];
    solution = frequency*wavelength,

    "frequency",
    speed = frequency*wavelength;
    question = StringTemplate[
      "A wave has a speed of `1` m/s and a wavelength of `2` m. What is the frequency?"
    ][NumberForm[speed, 3], NumberForm[wavelength, 3]];
    solution = speed/wavelength
  ];

  Association[
    "Question" -> question,
    "Solution" -> NumberForm[solution, 4],
    "Type" -> "Waves"
  ]
];

(* Thermodynamics Problem Generator *)
generateThermodynamicsProblem[] := Module[{mass, specificHeat, deltaTemp, heat, question, solution},
  mass = RandomReal[{0.1, 10}];
  specificHeat = RandomChoice[{4180, 900, 390, 2090}]; (* water, aluminum, copper, ice *)
  deltaTemp = RandomReal[{5, 100}];

  question = StringTemplate[
    "How much heat is required to raise the temperature of `1` kg of a substance (specific heat = `2` J/kg·K) by `3` K?"
  ][NumberForm[mass, 3], specificHeat, NumberForm[deltaTemp, 3]];

  solution = mass*specificHeat*deltaTemp;

  Association[
    "Question" -> question,
    "Solution" -> NumberForm[solution, 4],
    "Type" -> "Thermodynamics"
  ]
];

(* Main Problem Generator *)
generateRandomProblem[] := RandomChoice[{
  generateKinematicsProblem[],
  generateElectricityProblem[],
  generateWaveProblem[],
  generateThermodynamicsProblem[]
}];

(* Generate Multiple Problems *)
generateProblemSet[n_] := Table[generateRandomProblem[], n];

(* Display Problem Function *)
displayProblem[problem_] := Column[{
  Style[StringJoin["Problem Type: ", problem["Type"]], Bold],
  problem["Question"],
  Style[StringJoin["Answer: ", ToString[problem["Solution"]]], FontColor -> Blue]
}];

(* Example Usage *)

(* Generate a single problem *)
Print["=== Single Problem Example ==="];
singleProblem = generateRandomProblem[];
Print[displayProblem[singleProblem]];

Print["\n=== Multiple Problems Example ==="];
(* Generate multiple problems *)
problemSet = generateProblemSet[3];
Do[
  Print[displayProblem[problem]];
  Print[""],
  {problem, problemSet}
];

(* Interactive functions for command-line use *)
generateAndDisplayProblem[] := Print[displayProblem[generateRandomProblem[]]];

generateAndDisplayProblems[n_] := Do[
  Print[displayProblem[generateRandomProblem[]]];
  Print[""],
  {i, n}
];

(* Quick access functions *)
kinematicsProblem[] := Print[displayProblem[generateKinematicsProblem[]]];
electricityProblem[] := Print[displayProblem[generateElectricityProblem[]]];
waveProblem[] := Print[displayProblem[generateWaveProblem[]]];
thermoProblem[] := Print[displayProblem[generateThermodynamicsProblem[]]];

Print["=== Physics Problem Generator Loaded ==="];
Print["Available functions:"];
Print["• generateAndDisplayProblem[] - Generate one random problem"];
Print["• generateAndDisplayProblems[n] - Generate n random problems"];
Print["• kinematicsProblem[] - Generate kinematics problem"];
Print["• electricityProblem[] - Generate electricity problem"];
Print["• waveProblem[] - Generate wave problem"];
Print["• thermoProblem[] - Generate thermodynamics problem"];