(* Simple Physics Problem Generator *)

kinematicsProblem[] := Module[{v0, a, t, vf},
  v0 = RandomReal[{0, 50}];
  a = RandomReal[{-10, 10}];
  t = RandomReal[{1, 20}];
  vf = v0 + a*t;
  Print["Problem: An object starts with velocity ", v0, " m/s"];
  Print["and accelerates at ", a, " m/s² for ", t, " seconds."];
  Print["What is the final velocity?"];
  Print["Answer: ", vf, " m/s"];
];

electricityProblem[] := Module[{V, R, I},
  V = RandomReal[{1, 100}];
  R = RandomReal[{1, 1000}];
  I = V/R;
  Print["Problem: A circuit has voltage ", V, " V"];
  Print["and resistance ", R, " Ω."];
  Print["What is the current?"];
  Print["Answer: ", I, " A"];
];

waveProblem[] := Module[{f, lambda, v},
  f = RandomReal[{1, 1000}];
  lambda = RandomReal[{0.1, 10}];
  v = f*lambda;
  Print["Problem: A wave has frequency ", f, " Hz"];
  Print["and wavelength ", lambda, " m."];
  Print["What is the wave speed?"];
  Print["Answer: ", v, " m/s"];
];

randomProblem[] := RandomChoice[{kinematicsProblem[], electricityProblem[], waveProblem[]}];

Print["Physics Problem Generator Ready!"];
Print["Use: kinematicsProblem[], electricityProblem[], waveProblem[], or randomProblem[]"];