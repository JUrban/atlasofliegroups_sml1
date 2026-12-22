(*
  Compiles the lazy FPP checker to x64 assembly by evaluating the verified
  CakeML compiler inside the logic.  Produces fpp2.S and the theorem
  fpp2_compiled, which states that fpp2.S is the compiler's output on
  fppLazyProg$fpp2_prog.
*)
Theory fpp2Compile
Ancestors
  fppLazyProg
Libs
  preamble eval_cake_compile_x64Lib

Theorem fpp2_compiled =
  eval_cake_compile_x64 "" fpp2_prog_def "fpp2.S";
