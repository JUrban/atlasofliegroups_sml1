(*
  Compiles the FPP checker to x64 assembly by evaluating the verified
  CakeML compiler inside the logic.  Produces fpp.S and the theorem
  fpp_compiled, which states that fpp.S is the compiler's output on
  fppProg$fpp_prog.
*)
Theory fppCompile
Ancestors
  fppProg
Libs
  preamble eval_cake_compile_x64Lib

Theorem fpp_compiled =
  eval_cake_compile_x64 "" fpp_prog_def "fpp.S";
