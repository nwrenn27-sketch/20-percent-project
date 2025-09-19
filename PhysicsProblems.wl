(* Physics Problem Generator *)
(* Generates random physics problems across various topics *)

(* Kinematics Problem Generator *)
(* Generates random problems involving motion with constant acceleration *)
generateKinematicsProblem[] := Module[{initialVelocity, acceleration, time, problemType, question, solution},
  (* Generate random physical parameters within realistic ranges *)
  initialVelocity = RandomReal[{0, 50}];      (* Initial velocity in m/s (0-50 m/s) *)
  acceleration = RandomReal[{-10, 10}];       (* Acceleration in m/s² (-10 to +10 m/s²) *)
  time = RandomReal[{1, 20}];                 (* Time duration in seconds (1-20 s) *)
  problemType = RandomChoice[{"velocity", "displacement", "finalVelocity"}];  (* Randomly select problem type *)

  (* Generate problem based on selected type *)
  Switch[problemType,
    "velocity",
    (* Final velocity problem using equation: v = v₀ + at *)
    question = StringTemplate[
      "An object starts with an initial velocity of `1` m/s and accelerates at `2` m/s² for `3` seconds. What is the final velocity?"
    ][NumberForm[initialVelocity, 3], NumberForm[acceleration, 3], NumberForm[time, 3]];
    solution = initialVelocity + acceleration*time,

    "displacement",
    (* Displacement problem using equation: s = v₀t + ½at² *)
    question = StringTemplate[
      "An object starts with an initial velocity of `1` m/s and accelerates at `2` m/s² for `3` seconds. What is the displacement?"
    ][NumberForm[initialVelocity, 3], NumberForm[acceleration, 3], NumberForm[time, 3]];
    solution = initialVelocity*time + 0.5*acceleration*time^2
  ];

  (* Return structured problem data *)
  Association[
    "Question" -> question,
    "Solution" -> NumberForm[solution, 4],  (* Format solution to 4 significant figures *)
    "Type" -> "Kinematics"
  ]
];

(* Electricity Problem Generator *)
(* Generates random problems involving Ohm's law and electrical power *)
generateElectricityProblem[] := Module[{voltage, resistance, current, power, problemType, question, solution},
  (* Generate random electrical parameters *)
  voltage = RandomReal[{1, 100}];             (* Voltage in volts (1-100 V) *)
  resistance = RandomReal[{1, 1000}];         (* Resistance in ohms (1-1000 Ω) *)
  problemType = RandomChoice[{"current", "power", "voltage"}];  (* Randomly select calculation type *)

  (* Generate problem based on selected type *)
  Switch[problemType,
    "current",
    (* Current calculation using Ohm's law: I = V/R *)
    question = StringTemplate[
      "A circuit has a voltage of `1` V and a resistance of `2` Ω. What is the current?"
    ][NumberForm[voltage, 3], NumberForm[resistance, 3]];
    solution = voltage/resistance,

    "power",
    (* Power calculation using P = V²/R *)
    question = StringTemplate[
      "A circuit has a voltage of `1` V and a resistance of `2` Ω. What is the power dissipated?"
    ][NumberForm[voltage, 3], NumberForm[resistance, 3]];
    solution = voltage^2/resistance
  ];

  (* Return structured problem data *)
  Association[
    "Question" -> question,
    "Solution" -> NumberForm[solution, 4],  (* Format solution to 4 significant figures *)
    "Type" -> "Electricity"
  ]
];

(* Wave Problem Generator *)
(* Generates random problems involving wave properties and wave equation *)
generateWaveProblem[] := Module[{frequency, wavelength, speed, amplitude, problemType, question, solution},
  (* Generate random wave parameters *)
  frequency = RandomReal[{1, 1000}];          (* Frequency in Hz (1-1000 Hz) *)
  wavelength = RandomReal[{0.1, 10}];         (* Wavelength in meters (0.1-10 m) *)
  amplitude = RandomReal[{0.1, 5}];           (* Amplitude in meters (0.1-5 m) *)
  problemType = RandomChoice[{"speed", "frequency", "wavelength"}];  (* Randomly select calculation type *)

  (* Generate problem based on selected type *)
  Switch[problemType,
    "speed",
    (* Wave speed calculation using v = fλ *)
    question = StringTemplate[
      "A wave has a frequency of `1` Hz and a wavelength of `2` m. What is the wave speed?"
    ][NumberForm[frequency, 3], NumberForm[wavelength, 3]];
    solution = frequency*wavelength,

    "frequency",
    (* Frequency calculation using f = v/λ *)
    speed = frequency*wavelength;  (* Calculate speed for the problem *)
    question = StringTemplate[
      "A wave has a speed of `1` m/s and a wavelength of `2` m. What is the frequency?"
    ][NumberForm[speed, 3], NumberForm[wavelength, 3]];
    solution = speed/wavelength
  ];

  (* Return structured problem data *)
  Association[
    "Question" -> question,
    "Solution" -> NumberForm[solution, 4],  (* Format solution to 4 significant figures *)
    "Type" -> "Waves"
  ]
];

(* Thermodynamics Problem Generator *)
(* Generates random problems involving heat capacity and temperature change *)
generateThermodynamicsProblem[] := Module[{mass, specificHeat, deltaTemp, heat, question, solution},
  (* Generate random thermodynamic parameters *)
  mass = RandomReal[{0.1, 10}];               (* Mass in kg (0.1-10 kg) *)
  specificHeat = RandomChoice[{4180, 900, 390, 2090}]; (* Specific heat values for water, aluminum, copper, ice *)
  deltaTemp = RandomReal[{5, 100}];           (* Temperature change in K (5-100 K) *)

  (* Heat calculation using Q = mcΔT *)
  question = StringTemplate[
    "How much heat is required to raise the temperature of `1` kg of a substance (specific heat = `2` J/kg·K) by `3` K?"
  ][NumberForm[mass, 3], specificHeat, NumberForm[deltaTemp, 3]];

  solution = mass*specificHeat*deltaTemp;     (* Apply heat capacity formula *)

  (* Return structured problem data *)
  Association[
    "Question" -> question,
    "Solution" -> NumberForm[solution, 4],    (* Format solution to 4 significant figures *)
    "Type" -> "Thermodynamics"
  ]
];

(* Main Problem Generator *)
(* Randomly selects and generates one problem from all available types *)
generateRandomProblem[] := RandomChoice[{
  generateKinematicsProblem[],       (* Motion problems *)
  generateElectricityProblem[],      (* Electrical circuit problems *)
  generateWaveProblem[],             (* Wave mechanics problems *)
  generateThermodynamicsProblem[]    (* Heat and temperature problems *)
}];

(* Generate Multiple Problems *)
(* Creates a list of n random problems *)
generateProblemSet[n_] := Table[generateRandomProblem[], n];

(* Display Problem Function *)
(* Formats and displays a problem with type, question, and answer *)
displayProblem[problem_] := Column[{
  Style[StringJoin["Problem Type: ", problem["Type"]], Bold],    (* Problem category in bold *)
  problem["Question"],                                          (* The problem statement *)
  Style[StringJoin["Answer: ", ToString[problem["Solution"]]], FontColor -> Blue]  (* Answer in blue *)
}];

(* Example Usage *)
(* Demonstration of how to use the problem generators *)

(* Generate a single problem *)
Print["=== Single Problem Example ==="];
singleProblem = generateRandomProblem[];  (* Create one random problem *)
Print[displayProblem[singleProblem]];     (* Display it formatted *)

Print["\n=== Multiple Problems Example ==="];
(* Generate multiple problems *)
problemSet = generateProblemSet[3];       (* Create set of 3 problems *)
Do[
  Print[displayProblem[problem]];         (* Display each problem *)
  Print[""],                             (* Add blank line between problems *)
  {problem, problemSet}
];

(* Interactive functions for command-line use *)
(* Convenience function to generate and display one problem *)
generateAndDisplayProblem[] := Print[displayProblem[generateRandomProblem[]]];

(* Convenience function to generate and display multiple problems *)
generateAndDisplayProblems[n_] := Do[
  Print[displayProblem[generateRandomProblem[]]];
  Print[""],                             (* Add spacing between problems *)
  {i, n}
];

(* Quick access functions for specific problem types *)
kinematicsProblem[] := Print[displayProblem[generateKinematicsProblem[]]];      (* Motion problems only *)
electricityProblem[] := Print[displayProblem[generateElectricityProblem[]]];    (* Electrical problems only *)
waveProblem[] := Print[displayProblem[generateWaveProblem[]]];                  (* Wave problems only *)
thermoProblem[] := Print[displayProblem[generateThermodynamicsProblem[]]];      (* Thermodynamics problems only *)

(* Startup message and usage instructions *)
Print["=== Physics Problem Generator Loaded ==="];
Print["Available functions:"];
Print["• generateAndDisplayProblem[] - Generate one random problem"];
Print["• generateAndDisplayProblems[n] - Generate n random problems"];
Print["• kinematicsProblem[] - Generate kinematics problem"];
Print["• electricityProblem[] - Generate electricity problem"];
Print["• waveProblem[] - Generate wave problem"];
Print["• thermoProblem[] - Generate thermodynamics problem"];