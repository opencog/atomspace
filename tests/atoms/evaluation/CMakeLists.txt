
ADD_CXXTEST(EqualLinkUTest)
ADD_CXXTEST(IdenticalLinkUTest)
ADD_CXXTEST(ExclusiveLinkUTest)
ADD_CXXTEST(EvaluationArityCycleUTest)
ADD_CXXTEST(EvaluatableLinkUTest)

ADD_CXXTEST(MemberLinkUTest)
ADD_CXXTEST(SubsetLinkUTest)

IF(HAVE_GUILE)
	ADD_GUILE_TEST(StrEqualLinkTest str-equal-link-test.scm)
ENDIF(HAVE_GUILE)
