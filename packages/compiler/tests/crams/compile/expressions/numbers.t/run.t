Ambiguous suffix, out-of-range literal and invalid separator :

  $ publicodes compile invalid -t debug_eval_tree -o - 2> errors
  [123]
  $ sed '/^$/d' errors
  E018
  suffixe ambigu après l’exposant. Séparez l’unité ou l’opérateur (5e10 kg, 5e10 + 2) ou espacez avant le e (5 e10kg, 5 e10+2)
  [lexer error]
       ╒══  invalid/rules.publicodes:1:4 ══
     1 │ a: 5e10kg
       │    ˘˘˘˘˘˘
  E018 nombre hors des limites représentables [lexer
  error]
       ╒══  invalid/rules.publicodes:3:11 ══
     2 │ b:
     3 │   valeur: 1e-400
       │           ˘˘˘˘˘˘
  E018 expression invalide [lexer error]
       ╒══  invalid/rules.publicodes:4:11 ══
     3 │   valeur: 1e-400
     4 │ c: 5 € + 1__2
       │           ˘
