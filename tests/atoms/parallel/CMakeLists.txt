
IF(HAVE_GUILE)
	ADD_CXXTEST(ParallelUTest)
	ADD_CXXTEST(ThreadedUTest)
	ADD_GUILE_TEST(ParallelExitTest parallel-exit-test.scm)
ENDIF(HAVE_GUILE)
