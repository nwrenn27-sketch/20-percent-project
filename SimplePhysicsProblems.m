(* Simple Physics Problem Generator *)
(* Basic version with immediate display of problems *)

(* Kinematics Problem Function *)
(* Generates and displays a simple motion problem *)
kinematicsProblem[] := Module[{v0, a, t, vf},
  (* Generate random motion parameters *)
  v0 = RandomReal[{0, 50}];                   (* Initial velocity in m/s *)
  a = RandomReal[{-10, 10}];                  (* Acceleration in m/s² *)
  t = RandomReal[{1, 20}];                    (* Time in seconds *)
  vf = v0 + a*t;                              (* Calculate final velocity using v = v₀ + at *)

  (* Display problem and solution *)
  Print["Problem: An object starts with velocity ", v0, " m/s"];
  Print["and accelerates at ", a, " m/s² for ", t, " seconds."];
  Print["What is the final velocity?"];
  Print["Answer: ", vf, " m/s"];
];

(* Electricity Problem Function *)
(* Generates and displays a simple electrical circuit problem *)
electricityProblem[] := Module[{V, R, I},
  (* Generate random electrical parameters *)
  V = RandomReal[{1, 100}];                  (* Voltage in volts *)
  R = RandomReal[{1, 1000}];                 (* Resistance in ohms *)
  I = V/R;                                    (* Calculate current using Ohm's law: I = V/R *)

  (* Display problem and solution *)
  Print["Problem: A circuit has voltage ", V, " V"];
  Print["and resistance ", R, " Ω."];
  Print["What is the current?"];
  Print["Answer: ", I, " A"];
];

(* Wave Problem Function *)
(* Generates and displays a simple wave mechanics problem *)
waveProblem[] := Module[{f, lambda, v},
  (* Generate random wave parameters *)
  f = RandomReal[{1, 1000}];                 (* Frequency in Hz *)
  lambda = RandomReal[{0.1, 10}];            (* Wavelength in meters *)
  v = f*lambda;                              (* Calculate wave speed using v = fλ *)

  (* Display problem and solution *)
  Print["Problem: A wave has frequency ", f, " Hz"];
  Print["and wavelength ", lambda, " m."];
  Print["What is the wave speed?"];
  Print["Answer: ", v, " m/s"];
];

(* Random Problem Function *)
(* Randomly selects and displays one of the three problem types *)
randomProblem[] := RandomChoice[{kinematicsProblem[], electricityProblem[], waveProblem[]}];

(* Startup message and usage instructions *)
Print["Physics Problem Generator Ready!"];
Print["Use: kinematicsProblem[], electricityProblem[], waveProblem[], or randomProblem[]"];