
ADD_GUILE_MODULE (FILES
	opencog.scm
	opencog/base/atom-cache.scm
	opencog/base/core-docs.scm
	opencog/base/utilities.scm
	DEPENDS opencog_atom_types smob
	COMPILE
	# opencog.scm pulls in core_types.scm via include-from-path, and
	# the guile compiler reads it from the build directory.  Depend on
	# the build-directory copy of core_types.scm explicitly: it is
	# copied there by the ADD_GUILE_MODULE call in
	# opencog/atoms/atom_types/CMakeLists.txt, and it is regenerated
	# whenever atom_types.script is edited.  Without this dependency,
	# adding a new atom type to atom_types.script would not recompile
	# opencog.go, and guile would be left running stale bytecode,
	# producing baffling errors such as unbound variables for the new
	# atom types.
	COMPILE_DEPENDS ${GUILE_BIN_DIR}/opencog/base/core_types.scm
)

# Each of the files below are distinct modules. They need to be
# compiled separately.

ADD_GUILE_MODULE (FILES
	opencog/extension.scm
	COMPILE
)

ADD_GUILE_MODULE (FILES
	opencog/test-runner.scm
#	COMPILE
)
