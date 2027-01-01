fun runAllSuites () =
  ( Harness.reset ()
  ; MiddlewareTests.run ()
  ; FeatureTests.run ()
  ; Harness.run () )

fun main () =
  OS.Process.exit
    (if runAllSuites () then OS.Process.success else OS.Process.failure)
