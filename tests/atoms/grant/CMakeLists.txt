
ADD_CXXTEST(DefineLinkUTest)
ADD_CXXTEST(StateLinkUTest)
ADD_CXXTEST(DefinedProcedureRecursionUTest)

IF(HAVE_GUILE)
	ADD_GUILE_TEST(GrantTest grant-test.scm)
ENDIF(HAVE_GUILE)
