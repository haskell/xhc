# Roadmap tests.
#
# One group per card of the Dependent Haskell roadmap (https://ghc.serokell.io/dh),
# in the order of that page. Each card has at least one test here.
# A test without a marker checks a behaviour that works. A test name that ends in Broken always has a marker. A test with
# expect_broken or expect_fail states a behaviour that the card asks for and
# that GHC does not have yet: a fix shows up as an unexpected pass, and then
# the marker goes. expect_broken names an upstream GHC issue; expect_fail marks
# a gap without an upstream issue. The stderr of a compile_fail test is
# reduced to its diagnostic codes, so no test depends on message text.

# --- dependent-haskell: Dependent Haskell (upstream: pending; this fork: Partial)
# Aggregate card: see the groups of its subtasks for the gaps.
# the card example `index :: foreach (xs :: List a) -> Fin (length xs) -> a`, with a static and a run-time list.
test('RoadmapDependentHaskell', [only_ways(['normal'])], compile_and_run, [''])

# --- dependent-retained-quantifiers: Dependent retained quantifiers (upstream: pending; this fork: Implemented)
# Aggregate card: both dependent-products and dependent-sums are implemented.
# a retained foreach argument and a retained some package in one program.
test('RoadmapDependentRetainedQuantifiers', [only_ways(['normal'])], compile_and_run, [''])

# --- dependent-products: Dependent products (upstream: pending; this fork: Implemented)
# foreach with a run-time argument, a dependent match, foreach callbacks, and a certified call as the argument.
test('RoadmapDependentProducts', [only_ways(['normal'])], compile_and_run, [''])
# a call of a function without checked equations as a retained argument (see LIMITATIONS L3). GHC Proposal #378 allows `f (reverse xs)`.
test('RoadmapDependentProductsUncertifiedCall', [only_ways(['normal'])], compile_and_run, [''])

# --- dependent-sums: Dependent sums (upstream: pending; this fork: Implemented)
# some (a :: Bool) | F a with refinement on a match, and a single dependent field projection.
test('RoadmapDependentSums', [only_ways(['normal'])], compile_and_run, [''])
# a nested dot projection of a dependent field, b.inner.letters (GHC Proposal #282).
test('RoadmapDependentSumsNestedDot', [only_ways(['normal'])], compile_and_run, [''])
# a dependent field projection through a let-bound inner record without a signature.
test('RoadmapDependentSumsLetDot', [only_ways(['normal'])], compile_and_run, [''])
# a record type with two constructors that share a dependent field, and an update of it.
test('RoadmapDependentSumsMultiCon', [only_ways(['normal'])], compile_and_run, [''])

# --- dependent-core-language: Dependent Core language (upstream: pending; this fork: Partial)
# Open: CORE.md specifies the typing rules and homogeneous equality is implemented; the mechanized model covers the core fragment while GHC extensions are checked by Core Lint.
# native dependent Core passes Core, STG and Cmm Lint at -O2 and runs.
test('RoadmapDependentCoreLanguage', [only_ways(['normal'])], compile_and_run, ['-O2 -dcore-lint -dstg-lint -dcmm-lint'])

# --- universal-promotion: Universal promotion (upstream: pending; this fork: Implemented)
# Aggregate card: function promotion, syntactic sugar, data family promotion, literals, unboxed types, and classes are implemented.
# term-level definitions in types: a constructor with an Int field, a structural function, and a method at a known instance.
test('RoadmapUniversalPromotion', [only_ways(['normal'])], compile, [''])

# --- promote-literals: Promote literals (upstream: pending; this fork: Implemented)
# Int numerals (also negative) at kind Int, Char and Symbol literals, and numerals at a user Peano type through its Num instance.
test('RoadmapPromoteLiterals', [only_ways(['normal'])], compile_and_run, [''])
# a string literal at kind String is the list of its characters (GHC #10776).
test('RoadmapPromoteLiteralsString', [only_ways(['normal'])], compile, [''])
# numerals at kind Integer, also negative.
test('RoadmapPromoteLiteralsInteger', [only_ways(['normal'])], compile, [''])
# a fractional literal at kind Double, in a type and as a retained argument.
test('RoadmapPromoteLiteralsFractional', [only_ways(['normal'])], compile, [''])
# an overloaded numeral at an abstract Num type in a type, as 3 :: a in a term.
test('RoadmapPromoteLiteralsPoly', [only_ways(['normal'])], compile, [''])
# numerals at a user Peano type whose fromInteger uses an if expression (the guard form works).
test('RoadmapPromoteLiteralsUserNumIf', [only_ways(['normal'])], compile_and_run, [''])

# --- promote-char: Promote Char (upstream: completed; this fork: Upstream completed)
# a character literal as a type of kind Char, read back with charVal.
test('RoadmapPromoteChar', [only_ways(['normal'])], compile_and_run, [''])

# --- promote-natural: Promote Natural (upstream: completed; this fork: Upstream completed)
# Natural and Nat are the same kind.
test('RoadmapPromoteNatural', [only_ways(['normal'])], compile_and_run, [''])

# --- promote-unboxed-types: Promote unboxed types (upstream: pending; this fork: Implemented)
# a promoted constructor with an Int field, and a closed family that matches I# 3#.
test('RoadmapPromoteUnboxedTypes', [only_ways(['normal'])], compile, [''])
# a promoted constructor with an Integer field and a numeral argument.
test('RoadmapPromoteUnboxedTypesIntegerField', [only_ways(['normal'])], compile, [''])
# a type family over the unlifted kind Int# (GHC #14180).
test('RoadmapPromoteUnboxedTypesUnliftedKind', [only_ways(['normal'])], compile, [''])
test('RoadmapInferPromotedUnboxedKinds', [only_ways(['normal'])], compile, ['-dcore-lint -dstg-lint'])

# --- homogeneous-equality: Homogeneous equality (upstream: pending; this fork: Implemented)
# the Core equality (~#) is homogeneous: one kind binder and two types (GHC #17368).
test('RoadmapHomogeneousEquality', [only_ways(['normal'])], compile_and_run, ['-package ghc'])

# --- promote-classes: Promote classes (upstream: pending; this fork: Implemented)
# a class method at a known instance in an index, also for a retained receiver and a let-bound receiver; (==) at Bool.
test('RoadmapPromoteClasses', [only_ways(['normal'])], compile_and_run, [''])
# a class method in a type that gets its dictionary from a constraint (LIMITATIONS L5); rigid dictionaries stay abstract until evidence selects an instance.
test('RoadmapPromoteClassesDictionary', [only_ways(['normal'])], compile_and_run, [''])
# Prelude foldr with an unannotated [] reduces in a type.
test('RoadmapPromoteClassesFoldrNil', [only_ways(['normal'])], compile, [''])

# --- function-promotion: Function promotion (upstream: pending; this fork: Implemented)
# structural functions, Prelude list functions, lambdas, a user fold and qualified names reduce in types; a wrong equation is rejected elsewhere.
test('RoadmapFunctionPromotion', [only_ways(['normal'])], compile, [''])
# a top-level constant in a type unfolds, alone and under a function (constructor-only constants unfold, as local constructor lets do).
test('RoadmapFunctionPromotionConstant', [only_ways(['normal'])], compile, [''])
# a nullary Int constant as the argument of a closed call in a type (LIMITATIONS L6).
test('RoadmapFunctionPromotionIntConstant', [only_ways(['normal'])], compile, [''])
# an imported top-level constant as a retained argument whose result type mentions it.
test('RoadmapFunctionPromotionImportedConstant', [only_ways(['normal']), extra_files(['RoadmapFunctionPromotionImportedConstantLib.hs'])], multimod_compile_and_run, ['RoadmapFunctionPromotionImportedConstant', ''])

# --- promote-syntactic-sugar: Promote syntactic sugar (upstream: pending; this fork: Implemented)
# a direct finite range in a guarded list comprehension
test('RoadmapPromoteSyntacticSugar', [only_ways(['normal'])], compile, [''])

# --- data-family-promotion: Data family promotion (upstream: pending; this fork: Implemented)
# a data-instance constructor is promoted and matched by a closed type family.
test('RoadmapDataFamilyPromotion', [only_ways(['normal'])], compile, [''])
# a dependent match on a retained value of a boxed data-family type refines the types; unlifted fields, class contexts and retained representation binders remain restricted.
test('RoadmapDataFamilyPromotionDependentMatch', [only_ways(['normal'])], compile_and_run, [''])

# --- closed-term-evaluator: Closed term evaluator (upstream: pending; this fork: Implemented)
# the card example Vec (length [1, 2, 3]) Bool, and the #378 collatz on Natural, evaluated on closed inputs.
test('RoadmapClosedTermEvaluator', [only_ways(['normal'])], compile_and_run, [''])
# a closed call over Word in a type (LIMITATIONS L6).
test('RoadmapClosedTermEvaluatorWord', [only_ways(['normal'])], compile, [''])
# a closed call over Integer in a type (LIMITATIONS L6).
test('RoadmapClosedTermEvaluatorInteger', [only_ways(['normal'])], compile, [''])
# a list of Int numerals on the left of a closed call over List Int; the order of the two sides must not matter.
test('RoadmapClosedTermEvaluatorNumeralFirst', [only_ways(['normal'])], compile, [''])
# a closed call of a function that converts with fromIntegral.
test('RoadmapClosedTermEvaluatorFromIntegral', [only_ways(['normal'])], compile, [''])

# --- open-term-evaluator: Open term evaluator (upstream: pending; this fork: Implemented)
# Boot-library rewrite rules of map and (++) are trusted (see LIMITATIONS L4). Prelude foldr with an unannotated [] is in promote-classes.
# the card example `x :: forall a. Num a => id a`, open list equations, and an inductive proof over a retained callback.
test('RoadmapOpenTermEvaluator', [only_ways(['normal'])], compile_and_run, [''])

# --- type-level-lambdas: Type-level lambdas (upstream: pending; this fork: Implemented)
# The card writes Map :: (a -> b) -> ...; Proposal #242 makes that arrow matchable, so a lambda needs %U, %m or no signature.
# the card example Map (\f -> f Int) [Maybe, Either String, IO], with an unmatchable, a matchability-polymorphic and an unannotated Map.
test('RoadmapTypeLevelLambdas', [only_ways(['normal'])], compile, [''])

# --- type-level-let-bindings: Type-level let-bindings (upstream: pending; this fork: Implemented)
# the card example `type F a = let b = G a in H b b`, and a let in an expression signature.
test('RoadmapTypeLevelLetBindings', [only_ways(['normal'])], compile_and_run, [''])

# --- type-level-case-expressions: Type-level case-expressions (upstream: pending; this fork: Implemented)
# the card example `type F a = case a of True -> Int; False -> Bool`, and a case inside a type-level lambda.
test('RoadmapTypeLevelCaseExpressions', [only_ways(['normal'])], compile, [''])

# --- clean-up-the-language: Clean up the language (upstream: pending; this fork: Partial)
# Aggregate card: see its subtasks for the gaps.
# several cleaned-up features together: a standalone kind signature, an @k binder, a namespaced import, the tilde operator and NoListTuplePuns.
test('RoadmapCleanUpTheLanguage', [only_ways(['normal'])], compile, [''])

# --- dependency-analysis: Dependency analysis (upstream: accepted; this fork: Implemented)
# Upstream tests for the ordering of type declarations: T12088a and the other T12088* tests, T14668a, T16410 (dependent/should_compile).
# a data declaration uses a term function declared later, and a term -> type -> term -> type chain.
test('RoadmapDependencyAnalysis', [only_ways(['normal'])], compile_and_run, [''])

# --- existential-quantification: Existential quantification (upstream: pending; this fork: Implemented)
# exists a. Show a /\ a opened with withEvidence, Pack @Int with the | form, and implicit opening of a plain exists.
test('RoadmapExistentialQuantification', [only_ways(['normal'])], compile_and_run, [''])
# implicit opening of a qualified pair C /\ t in applications.
test('RoadmapExistentialQuantificationQualifiedOpen', [only_ways(['normal'])], compile_and_run, [''])

# --- unsaturated-type-families: Unsaturated type families (upstream: accepted; this fork: Implemented)
# a %U Map takes a partially applied type family and a partially applied type synonym.
test('RoadmapUnsaturatedTypeFamilies', [only_ways(['normal'])], compile, [''])

# --- constrained-type-families: Constrained type families (upstream: pending; this fork: Implemented)
# an associated family is well-kinded under its class constraint and reduces at an instance.
test('RoadmapConstrainedTypeFamilies', [only_ways(['normal'])], compile, [''])
# an associated family at a type without a class instance is rejected (no instance C Char).
test('RoadmapConstrainedTypeFamiliesReject', [only_ways(['normal']), grep_errmsg(r'(GHC-[0-9]{5})', [1])], compile_fail, [''])

# --- modifiers-syntax: Modifiers syntax (upstream: completed; this fork: Upstream completed)
# a linear arrow %1 and a multiplicity-polymorphic arrow with an explicit Multiplicity kind.
test('RoadmapModifiersSyntax', [only_ways(['normal'])], compile_and_run, [''])

# --- standalone-kind-signatures: Standalone kind signatures (upstream: completed; this fork: Upstream completed)
# standalone kind signatures, also for polymorphic recursion.
test('RoadmapStandaloneKindSignatures', [only_ways(['normal'])], compile, [''])

# --- deprecate-cusks: Deprecate CUSKs (upstream: accepted; this fork: Implemented)
# -Wcusks reports a declaration that relies on a CUSK (here as an error with -Werror).
test('RoadmapDeprecateCusks', [only_ways(['normal']), grep_errmsg(r'(GHC-[0-9]{5})', [1])], compile_fail, ['-Wcusks -Werror'])
# -Wcompat includes -Wcusks, so this module fails with -Wcompat -Werror.
test('RoadmapDeprecateCusksCompat', [only_ways(['normal']), grep_errmsg(r'(GHC-[0-9]{5})', [1])], compile_fail, ['-Wcompat -Werror'])
# enabling -XCUSKs emits -Wdeprecated-flags (here as an error with -Werror=deprecated-flags).
test('RoadmapDeprecateCusksFlag', [only_ways(['normal']), grep_errmsg(r'(GHC-[0-9]{5})', [1])], compile_fail, ['-Werror=deprecated-flags'])
# disabling -XNoCUSKs does not emit -Wdeprecated-flags.
test('RoadmapDeprecateNoCusksFlag', [only_ways(['normal'])], compile, ['-Werror=deprecated-flags'])

# --- invisible-type-arguments: Invisible type arguments (upstream: completed; this fork: Upstream completed)
# a visible type application f @Int and a type abstraction \ @b -> in a lambda.
test('RoadmapInvisibleTypeArguments', [only_ways(['normal'])], compile_and_run, [''])

# --- invisible-binders-in-types: Invisible binders in types (upstream: completed; this fork: Upstream completed)
# an @k binder in a data declaration with a standalone kind signature.
test('RoadmapInvisibleBindersInTypes', [only_ways(['normal'])], compile, [''])

# --- invisible-binders-in-functions: Invisible binders in functions (upstream: completed; this fork: Upstream completed)
# an @a binder in a function equation.
test('RoadmapInvisibleBindersInFunctions', [only_ways(['normal'])], compile_and_run, [''])

# --- invisible-binders-in-constructors: Invisible binders in constructors (upstream: completed; this fork: Upstream completed)
# an @a binder in a constructor pattern.
test('RoadmapInvisibleBindersInConstructors', [only_ways(['normal'])], compile_and_run, [''])
# an @a binder in a pattern synonym (GHC #27642).
test('RoadmapInvisibleBindersInConstructorsBroken', [expect_broken(27642), only_ways(['normal'])], compile, [''])

# --- visible-type-applications: Visible type applications (upstream: completed; this fork: Upstream completed)
# a visible type application read @Int.
test('RoadmapVisibleTypeApplications', [only_ways(['normal'])], compile_and_run, [''])

# --- visible-kind-applications: Visible kind applications (upstream: completed; this fork: Upstream completed)
# a visible kind application P1 @Bool True in a type.
test('RoadmapVisibleKindApplications', [only_ways(['normal'])], compile, [''])

# --- syntactic-unification: Syntactic unification (upstream: accepted; this fork: Partial)
# Surface term-argument type syntax works, while HsExpr and HsType remain distinct internal ASTs (#25121).
# Not tested as gaps: exists and some need the type herald in term syntax (they are variables there, by design),
# and a type outside an argument (f x = Int -> Int) is a parse error by an upstream grammar choice (#24159).
# type syntax in term syntax: an arrow, a list type, foreach and the product sign as arguments, and exists and some with the type herald.
test('RoadmapSyntacticUnification', [only_ways(['normal'])], compile_and_run, [''])

# --- namespace-management: Namespace management (upstream: accepted; this fork: Implemented)
# Upstream tests: T14032a (TH quote with namespaced fixities), T24396 (namespaced WARNING pragmas).
# namespaced fixity declarations for a punned operator, and the data herald in a type.
test('RoadmapNamespaceManagement', [only_ways(['normal'])], compile_and_run, [''])

# --- pun-warnings: Pun warnings (upstream: accepted; this fork: Implemented)
# -Wpun-bindings reports data T = T, and -Wpun-uses reports a use that depends on two namespaces (as errors with -Werror).
test('RoadmapPunWarnings', [only_ways(['normal']), grep_errmsg(r'(GHC-[0-9]{5})', [1])], compile_fail, ['-Wpun-bindings -Wpun-uses -Werror'])

# --- namespace-specified-imports: Namespace-specified imports (upstream: completed; this fork: Upstream completed)
# import items with the type and data namespace specifiers.
test('RoadmapNamespaceSpecifiedImports', [only_ways(['normal']), extra_files(['RoadmapNamespaceSpecifiedImportsLib.hs'])], multimod_compile_and_run, ['RoadmapNamespaceSpecifiedImports', ''])

# --- no-list-or-tuple-puns: No list or tuple puns (upstream: completed; this fork: Upstream completed)
# List, Tuple2 and Unit in types under NoListTuplePuns.
test('RoadmapNoListOrTuplePuns', [only_ways(['normal'])], compile_and_run, [''])

# --- visible-forall: Visible forall (upstream: pending; this fork: Partial)
# Aggregate card: kinds, functions, GADTs, class method headers, and prefix pattern synonyms work; syntactic-unification remains Partial and interleaved pattern-synonym binders remain limited.
# visible forall in a kind, in a function type and in a data constructor.
test('RoadmapVisibleForall', [only_ways(['normal'])], compile_and_run, [''])

# --- visible-forall-in-kinds: Visible forall in kinds (upstream: completed; this fork: Upstream completed)
# the card example `type TypeRepV :: forall k -> k -> Type`, used as TypeRepV Type Int.
test('RoadmapVisibleForallInKinds', [only_ways(['normal'])], compile, [''])

# --- required-type-arguments: Required type arguments (upstream: completed; this fork: Upstream completed)
# a required type argument: sizeOf :: forall a -> Storable a => Int, called as sizeOf Int.
test('RoadmapRequiredTypeArguments', [only_ways(['normal'])], compile_and_run, [''])

# --- visible-class-variables: Visible class variables (upstream: pending; this fork: Implemented)
# a class method header binds the class variable visibly (proposal #267, GHC #25352).
test('RoadmapVisibleClassVariables', [only_ways(['normal'])], compile_and_run, [''])

# --- visible-forall-in-gadts: Visible forall in GADTs (upstream: completed; this fork: Upstream completed)
# a data constructor with a visible forall: MkT :: forall a -> a -> T a.
test('RoadmapVisibleForallInGadts', [only_ways(['normal'])], compile_and_run, [''])

# --- visible-forall-in-pattern-synonyms: Visible forall in pattern synonyms (upstream: pending; this fork: Implemented)
# the card example: a pattern synonym with a visible forall (GHC #23704).
test('RoadmapVisibleForallInPatternSynonyms', [only_ways(['normal'])], compile_and_run, [''])

# --- visibility-coercions: Visibility coercions (upstream: completed; this fork: Upstream completed)
# visible and invisible foralls in kinds, functions and constructors pass Core Lint at -O1.
test('RoadmapVisibilityCoercions', [only_ways(['normal'])], compile_and_run, ['-O1 -dcore-lint'])

# --- nested-quantification-in-gadts: Nested quantification in GADTs (upstream: accepted; this fork: Implemented)
# A forall or a class constraint after a foreach field works; see IMPLEMENTATION-NOTES C1.
# the card example Y :: forall a. Int -> forall b -> G a b, a parenthesised forall, curried contexts, and a context before a nested forall.
test('RoadmapNestedQuantificationInGadts', [only_ways(['normal'])], compile_and_run, [''])

# --- embed-types: Embed types (upstream: completed; this fork: Upstream completed)
# the type herald embeds a type in an expression: f (type Int).
test('RoadmapEmbedTypes', [only_ways(['normal'])], compile_and_run, [''])

# --- term-variable-capture: Term variable capture (upstream: completed; this fork: Upstream completed)
# Under DependentTypes the same signature is an error by design (the name a refers to the term).
# -Wterm-variable-capture reports an implicitly quantified type variable that has the name of a term in scope (as an error with -Werror).
test('RoadmapTermVariableCapture', [only_ways(['normal']), grep_errmsg(r'(GHC-[0-9]{5})', [1])], compile_fail, ['-Wterm-variable-capture -Werror'])

# --- no-star-kind-syntax: No star kind syntax (upstream: completed; this fork: Upstream completed)
# with NoStarIsType, * is the multiplication of type-level naturals, and Type is the kind of types.
test('RoadmapNoStarKindSyntax', [only_ways(['normal'])], compile_and_run, [''])

# --- the-forall-keyword: The forall keyword (upstream: completed; this fork: Upstream completed)
# Upstream test: T20609 (parser/should_fail).
# forall is a keyword in terms: it cannot name a variable.
test('RoadmapTheForallKeyword', [only_ways(['normal']), grep_errmsg(r'(GHC-[0-9]{5})', [1])], compile_fail, [''])

# --- the-tilde-operator: The tilde operator (upstream: completed; this fork: Upstream completed)
# a ~ Int as an ordinary type operator, without GADTs or TypeFamilies.
test('RoadmapTheTildeOperator', [only_ways(['normal'])], compile_and_run, [''])

# --- the-dot-type-operator: The dot type operator (upstream: completed; this fork: Upstream completed)
# a type operator named (.).
test('RoadmapTheDotTypeOperator', [only_ways(['normal'])], compile_and_run, [''])

# --- whitespace-sensitive-operators: Whitespace-sensitive operators (upstream: completed; this fork: Upstream completed)
# prefix occurrences: a bang pattern !x, a lazy pattern ~x, a negation -x, and an infix operator ~~.
test('RoadmapWhitespaceSensitiveOperators', [only_ways(['normal'])], compile_and_run, [''])

# --- unify-type-and-kind-variables: Unify type and kind variables (upstream: completed; this fork: Upstream completed)
# a variable bound as a type is used as the kind of a later binder.
test('RoadmapUnifyTypeAndKindVariables', [only_ways(['normal'])], compile, [''])

# --- unify-types-and-kinds: Unify types and kinds (upstream: completed; this fork: Upstream completed)
# Type :: Type, and Type as an ordinary type argument.
test('RoadmapUnifyTypesAndKinds', [only_ways(['normal'])], compile, [''])
