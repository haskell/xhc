# With -freuse-definitions, GHC says for each function with a signature if it can store its result, and how many functions
# it reaches. An instance or a synonym can reach a function that the source does not name.
test('ReuseReach', normal, compile, ['-freuse-definitions -ddump-reused-definitions -dsuppress-uniques'])

# After an edit, GHC reuses the functions that the edit does not reach. The result is the same as that of a new build. GHC
# must refuse a proof about a local method or a synonym after a change of a function that the proof does not name, and two
# functions that call each other lose their verdict together. GHC must also refuse a stored proof after a change of a function
# in an imported module, with --make and with -c.
test('ReuseEdits', [extra_files(['edits']), only_ways(['normal'])], makefile_test, ['ReuseEdits'])
