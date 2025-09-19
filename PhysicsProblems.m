(* Physics Problem Generator *)
(* Simplified version for basic problem generation *)

(* Kinematics Problem Generator *)
(* Generates problems involving motion with constant acceleration *)
generateKinematicsProblem[] := Module[{initialVelocity, acceleration, time, problemType, question, solution},
  (* Generate random physical parameters *)
  initialVelocity = RandomReal[{0, 50}];      (* Initial velocity in m/s *)
  acceleration = RandomReal[{-10, 10}];       (* Acceleration in m/s² *)
  time = RandomReal[{1, 20}];                 (* Time in seconds *)
  problemType = RandomChoice[{"velocity", "displacement"}];  (* Problem type *)

  (* Generate problem based on type *)
  Switch[problemType,
    "velocity",
    (* Final velocity: v = v₀ + at *)
    question = "An object starts with an initial velocity of " <> ToString[NumberForm[initialVelocity, 3]] <> " m/s and accelerates at " <> ToString[NumberForm[acceleration, 3]] <> " m/s² for " <> ToString[NumberForm[time, 3]] <> " seconds. What is the final velocity?";
    solution = initialVelocity + acceleration*time,

    "displacement",
    (* Displacement: s = v₀t + ½at² *)
    question = "An object starts with an initial velocity of " <> ToString[NumberForm[initialVelocity, 3]] <> " m/s and accelerates at " <> ToString[NumberForm[acceleration, 3]] <> " m/s² for " <> ToString[NumberForm[time, 3]] <> " seconds. What is the displacement?";
    solution = initialVelocity*time + 0.5*acceleration*time^2
  ];

  (* Return question and solution *)
  {question, NumberForm[solution, 4]}
];

(* Electricity Problem Generator *)
(* Generates problems involving Ohm's law and electrical power *)
generateElectricityProblem[] := Module[{voltage, resistance, problemType, question, solution},
  (* Generate random electrical parameters *)
  voltage = RandomReal[{1, 100}];           (* Voltage in volts *)
  resistance = RandomReal[{1, 1000}];       (* Resistance in ohms *)
  problemType = RandomChoice[{"current", "power"}];  (* Problem type *)

  (* Generate problem based on type *)
  Switch[problemType,
    "current",
    (* Current: I = V/R *)
    question = "A circuit has a voltage of " <> ToString[NumberForm[voltage, 3]] <> " V and a resistance of " <> ToString[NumberForm[resistance, 3]] <> " Ω. What is the current?";
    solution = voltage/resistance,

    "power",
    (* Power: P = V²/R *)
    question = "A circuit has a voltage of " <> ToString[NumberForm[voltage, 3]] <> " V and a resistance of " <> ToString[NumberForm[resistance, 3]] <> " Ω. What is the power dissipated?";
    solution = voltage^2/resistance
  ];

  (* Return question and solution *)
  {question, NumberForm[solution, 4]}
];

(* Wave Problem Generator *)
(* Generates problems involving wave properties and wave equation *)
generateWaveProblem[] := Module[{frequency, wavelength, speed, problemType, question, solution},
  (* Generate random wave parameters *)
  frequency = RandomReal[{1, 1000}];        (* Frequency in Hz *)
  wavelength = RandomReal[{0.1, 10}];       (* Wavelength in meters *)
  problemType = RandomChoice[{"speed", "frequency"}];  (* Problem type *)

  (* Generate problem based on type *)
  Switch[problemType,
    "speed",
    (* Wave speed: v = fλ *)
    question = "A wave has a frequency of " <> ToString[NumberForm[frequency, 3]] <> " Hz and a wavelength of " <> ToString[NumberForm[wavelength, 3]] <> " m. What is the wave speed?";
    solution = frequency*wavelength,

    "frequency",
    (* Frequency: f = v/λ *)
    speed = frequency*wavelength;  (* Calculate speed for problem *)
    question = "A wave has a speed of " <> ToString[NumberForm[speed, 3]] <> " m/s and a wavelength of " <> ToString[NumberForm[wavelength, 3]] <> " m. What is the frequency?";
    solution = speed/wavelength
  ];

  (* Return question and solution *)
  {question, NumberForm[solution, 4]}
];

(* Thermodynamics Problem Generator *)
(* Generates problems involving heat capacity and temperature change *)
generateThermodynamicsProblem[] := Module[{mass, specificHeat, deltaTemp, question, solution},
  (* Generate random thermodynamic parameters *)
  mass = RandomReal[{0.1, 10}];             (* Mass in kg *)
  specificHeat = RandomChoice[{4180, 900, 390, 2090}]; (* Specific heat: water, aluminum, copper, ice *)
  deltaTemp = RandomReal[{5, 100}];         (* Temperature change in K *)

  (* Heat calculation: Q = mcΔT *)
  question = "How much heat is required to raise the temperature of " <> ToString[NumberForm[mass, 3]] <> " kg of a substance (specific heat = " <> ToString[specificHeat] <> " J/kg·K) by " <> ToString[NumberForm[deltaTemp, 3]] <> " K?";
  solution = mass*specificHeat*deltaTemp;   (* Apply heat capacity formula *)

  (* Return question and solution *)
  {question, NumberForm[solution, 4]}
];

(* Main Functions *)
(* Randomly selects one problem type and generates it *)
generateRandomProblem[] := RandomChoice[{
  generateKinematicsProblem[],       (* Motion problems *)
  generateElectricityProblem[],      (* Electrical problems *)
  generateWaveProblem[],             (* Wave problems *)
  generateThermodynamicsProblem[]    (* Heat problems *)
}];

(* Creates a list of n random problems *)
generateProblemSet[n_] := Table[generateRandomProblem[], n];

(* Display Functions *)
(* Displays a problem with its solution *)
displayProblem[{question_, solution_}] := Print[question, "\nAnswer: ", solution, "\n"];

(* Convenience function to generate and display one problem *)
showProblem[] := displayProblem[generateRandomProblem[]];

(* Convenience function to generate and display multiple problems *)
showProblems[n_] := Do[displayProblem[generateRandomProblem[]], {i, n}];

(* Example Usage and Startup Message *)
Print["Physics Problem Generator Loaded!"];
Print["Try: showProblem[] or showProblems[5]"];