#lang racket
(require SMathML
         "styles.rkt"
         "index.rkt"
         "linear_algebra.rkt"
         "brzozowski.rkt"
         "programming.rkt"
         "some_programs.rkt"
         "sicm.rkt"
         "linear_algebra_exercises.rkt"
         "eopl.rkt"
         "smathml.rkt"
         "geometric_algebra.rkt"
         "lem_editor.rkt"
         "zil.rkt"
         "curry-howard.rkt"
         "Ship-of-Theseus.rkt"
         "misc.rkt"
         "computation_structures.rkt"
         "books.rkt"
         "rss.xml.rkt"
         "links.rkt"
         "smathml_ref.rkt"
         "ilinks.rkt"
         "smathml_everything.rkt"
         "smathml_comments.rkt"
         "hoffman.rkt"
         "linear_algebra_contents.rkt"
         "intro.rkt"
         "sos.rkt"
         "prot.rkt"
         "fdg.rkt"
         "sewpr.rkt"
         "dsaa.rkt"
         "timp.rkt"
         "induc.rkt"
         "ds.rkt"
         "tg.rkt"
         "sdf.rkt"
         "bps.rkt"
         "synclo.rkt"
         "topos.rkt"
         "mop.rkt"
         "mop_racket.rkt"
         "series.rkt"
         "abel.rkt"
         "calculus.rkt"
         "sml-history.rkt"
         "macro.rkt"
         "huyan.rkt"
         "french.rkt"
         "maxima.rkt"
         "scheme_cg.rkt"
         "analysis1_amann.rkt"
         "cad.rkt"
         "synsem.rkt"
         "cmu15122.rkt"
         "corewar.rkt"
         "lapb.rkt"
         "order.rkt"
         "lattices.rkt"
         "lambda.rkt"
         "calculus_dieudonne.rkt"
         "oplss.rkt"
         "session_mailbox_01.rkt"
         "session_mailbox_02.rkt"
         "jones.rkt"
         "pe_jones.rkt"
         "fp_domain.rkt"
         "spt.rkt"
         "analysis_dieudonne.rkt"
         "illustrations.rkt"
         "analysis3_amann.rkt"
         "classical_complex_analysis.rkt"
         "analysis_notes.rkt"
         "fdvs.rkt"
         "linear_algebra_notes.rkt"
         "cat_awodey.rkt"
         "combinatorics_notes.rkt"
         "denotational_semantics_notes.rkt"
         "hott.rkt"
         "useless.rkt"
         "ai_translations.rkt"
         "exercises_in_analysis.rkt"
         "blind.rkt"
         "lattice_theory_notes.rkt"
         "lattice_notes.rkt"
         "hocl.rkt"
         "macro_notes.rkt"
         "macro_dsl.rkt"
         "algebra.rkt"
         "p423.rkt"
         "clos.rkt"
         "little_typer.rkt"
         "game_design.rkt"
         "cmu15210.rkt"
         "proof_theory.rkt"
         "kerodon.rkt"
         "cltt.rkt"
         "logic.rkt"
         "metaocaml.rkt"
         "zork.rkt"
         "monad.rkt"
         "polynomial_computation.rkt"
         "measure.rkt"
         "elements_knopp.rkt"
         "classical_ai.rkt"
         "stone.rkt"
         "pointless.rkt"
         "refal.rkt"
         "zipper.rkt"
         "generic_zipper.rkt"
         "delimited_control.rkt"
         "types.rkt"
         "aimtr.rkt"
         "simple-ad.rkt"
         "linear_logic_notes.rkt"
         "qualitative_representations.rkt"
         "boolean.rkt"
         "game_semantics.rkt"
         "pihkal.rkt"
         "continuation.rkt"
         "cmu15458.rkt"
         "picture.rkt"
         "catlog.rkt"
         "game_programming.rkt"
         "implicit.rkt"
         "manifolds.rkt"
         "set_theory.rkt"
         "godel.rkt"
         "fear-of-macros.rkt"
         "reviews.rkt"
         "exercises_in_lattice_theory.rkt"
         "tspl4.rkt"
         "commalg.rkt"
         "lazy_eager_greedy.rkt"
         "nlab.rkt"
         "plan.rkt"
         "csug.rkt"
         "3imp.rkt"
         "plane_algebraic_curves.rkt"
         "game_programming_notes.rkt"
         "prafm.rkt"
         "engine.rkt"
         "ski.rkt"
         "cmu15150.rkt"
         "extensible_spec.rkt"
         "extensible_modern.rkt"
         "language_cognitive.rkt"
         "papers_plan.rkt"
         "having_an_effect.rkt"
         "haskell_music.rkt"
         "array.rkt"
         "algebraic_topology.rkt"
         "analysis1_godement.rkt"
         "machine_logic.rkt"
         "control.rkt"
         "control_structures.rkt"
         "automated.rkt"
         "rewrite.rkt"
         "pfpl.rkt"
         "manifolds_and_geometry.rkt"
         "msp.rkt"
         "vector_analysis.rkt"
         "abstract.rkt"
         "domain.rkt"
         "unified.rkt"
         "topology_via_logic.rkt"
         "practical_implementation.rkt"
         "object.rkt"
         "spec.rkt"
         "substructural.rkt"
         "proof-tree.rkt"
         "algebraic_subtyping.rkt"
         "constructive_logic_notes.rkt"
         "tapl.rkt"
         "aczel1997.rkt"
         "universal_coalgebra.rkt"
         "cmu.rkt"
         "cml.rkt"
         "modal_types.rkt"
         "proof_theory_and_algebra_in_logic.rkt"
         "atitapl.rkt"
         "hott_intro.rkt"
         "lattice_theory.rkt"
         "inverse.rkt"
         "twolevel.rkt"
         "habil.rkt"
         "hot.rkt"
         "hot_01_sax.rkt"
         "hot_02_typechecking.rkt"
         "hot_glossary.rkt"
         "modal_analysis.rkt"
         "modal_type_theory.rkt"
         "unification.rkt"
         "galgame.rkt"
         "lcf.rkt"
         "continuous_lattices.rkt"
         "real.rkt"
         "agca.rkt"
         "modal_logic.rkt"
         "nuprl.rkt"
         "realizability.rkt"
         "logical_relations.rkt"
         "abstract_continuation.rkt"
         "galois_connections.rkt"
         "tropical.rkt"
         "coalgebra.rkt"
         "coalgebra_tutorial.rkt"
         "napier.rkt"
         "contract.rkt"
         "smathml0.rkt"
         "exercises_in_programming.rkt"
         "gtm5.rkt"
         "smathml1.rkt"
         "context.rkt"
         "imperative.rkt"
         "kailai.rkt"
         "aitr794.rkt"
         "smathml_guide0.rkt"
         "diary.rkt"
         "global_calculus.rkt"
         "matrix.rkt"
         "differential.rkt"
         "seplogic.rkt"
         "lax.rkt"
         "seplogic_notes.rkt"
         "ptlp.rkt"
         "linearlisp.rkt"
         "reversegc.rkt"
         "computability_and_complexity.rkt"
         "algorithms_parallel_and_sequential.rkt"
         "rabbit.rkt"
         "rabbit_explained.rkt"
         "three_implementation_models_for_scheme.rkt"
         "design_of_lisp_based_processors.rkt"
         "scheme86.rkt"
         "security_kernel.rkt"
         "shonan_tensor.rkt"
         "pcb_layout.rkt"
         "planner.rkt"
         "understanding_natural_language.rkt"
         "hakmem.rkt"
         "partial_evaluation_and_automatic_program_generation.rkt"
         "substructural_logics.rkt"
         "monadic.rkt"
         "judgmental.rkt"
         "modality_for_recursion.rkt"
         "domain_theory.rkt"
         "proofs_and_types.rkt"
         "principles_of_dependent_type_theory.rkt"
         "cbpv_siglog.rkt"
         "bunched_implications.rkt"
         "cbn_cbv.rkt"
         "lcf_programming_language.rkt"
         "formulae_as_types_control.rkt"
         "data_representations.rkt"
         "next_700.rkt"
         "syntactic_type_soundness.rkt"
         "expressive_power.rkt"
         "notions_of_computation.rkt"
         "reynolds_discoveries.rkt"
         "definitional_interpreters.rkt"
         "shift_reset_tutorial.rkt"
         "intensional_functionals.rkt"
         "system_t.rkt"
         "ownership.rkt"
         "cbpv.rkt"
         "control0.rkt"
         "type_theory.rkt"
         "method_of_coalgebra.rkt"
         "strange.rkt"
         "term_of_commutative_algebra.rkt"
         "hoare.rkt"
         "vostd.rkt"
         "plcat.rkt"
         "introduction_to_logical_relations.rkt"
         "iris.rkt"
         "semantics_of_type_systems.rkt"
         "semantics_of_type_systems_lecture_notes.rkt"
         "iris-lecture-notes.rkt"
         "iris-reference.rkt"
         "pli.rkt"
         "iris-notes.rkt"
         "conceptual.rkt"
         "conceptual2.rkt"
         "notes0.rkt"
         "cps.rkt"
         "residuated.rkt"
         "cv.rkt"
         "type_theory_and_homotopy.rkt"
         "abstract_sl.rkt"
         "locally_nameless.rkt"
         "map_monoid_reduce.rkt"
         "PrincipiaMathematica.rkt"
         "voevodsky_motivic.rkt"
         "lambda_calc.rkt"
         "nbe.rkt"
         "generalization.rkt"
         "type_theory_and_category_theory.rkt"
         "functorial_semantics.rkt"
         "p523.rkt"
         "p523_assign1.rkt"
         "p523_assign2.rkt"
         "p523_assign3.rkt"
         "p523_assign4.rkt"
         "p523_assign5.rkt"
         "p523_assign6.rkt"
         "p523_assign7.rkt"
         "p523_assign8.rkt"
         "p523_assign9.rkt"
         "p523_assign10.rkt"
         "p523_assign11.rkt"
         "p523_assign13.rkt"
         "p523_assign14.rkt"
         "p523_assign15.rkt"
         "dsh.rkt"
         "dsh0.rkt"
         "dsh1.rkt"
         "dsh2.rkt"
         "ai.rkt"
         "context_OS.rkt"
         "pl0.rkt"
         "basic_cat.rkt"
         "cordis.rkt"
         "cordis_paper.rkt"
         "cordis_paper_zh.rkt"
         "cht.rkt"
         "nondet_paper.rkt"
         "freer_monads.rkt"
         "reconciling_abstraction_with_high_performance.rkt"
         "core_calculus_for_documents.rkt"
         "synthetic_guarded_domain_theory.rkt"
         "categorical_logic.rkt"
         "seemingly_impossible_functional_programs.rkt"
         "evaluators_abstract_machines.rkt"
         "abstracting_definitional_interpreters.rkt"
         "abstracting_abstract_machines.rkt"
         "mystery_tower.rkt"
         "datatypes.rkt"
         "pl_reading.rkt"
         "ucam_cl_tr_77.rkt"
         "notion_of_proof.rkt"
         "hol_logic.rkt"
         "meanings_logical_constants.rkt"
         "pl1.rkt"
         "pl_classics.rkt"
         "iris_gu.rkt"
         "user_defined_effects.rkt"
         "hott_rijke.rkt"
         "cats_for_pl.rkt"
         "materials.rkt"
         
         )
(define emitXml (emit XML))
(define emitXml-thunk (emit-thunk XML))
(define (emit-web)
  (parameterize ([replace? #t])
    (emitXml materials.html "../materials.html")
    (emitXml hott_rijke.html "../hott_rijke.html")
    (emitXml cats_for_pl.html "../cats_for_pl.html")
    (emitXml iris_gu.html "../iris_gu.html")
    (emitXml user_defined_effects.html "../user_defined_effects.html")
    (emitXml pl_classics.html
             "../pl_classics.html")
    (emitXml pl1.html "../pl1.html")
    (emitXml meanings_logical_constants.html
             "../meanings_logical_constants.html")
    (emitXml ucam_cl_tr_77.html "../ucam_cl_tr_77.html")
    (emitXml notion_of_proof.html "../notion_of_proof.html")
    (emitXml hol_logic.html "../hol_logic.html")
    (emitXml pl_reading.html "../pl_reading.html")
    (emitXml datatypes.html "../datatypes.html")
    (emitXml-thunk thunk:nondet_paper.html "../nondet_paper.html")
    (emitXml-thunk thunk:freer_monads.html "../freer_monads.html")
    (emitXml-thunk thunk:reconciling_abstraction_with_high_performance.html
                   "../reconciling_abstraction_with_high_performance.html")
    (emitXml-thunk thunk:synthetic_guarded_domain_theory.html
                   "../synthetic_guarded_domain_theory.html")
    (emitXml-thunk thunk:categorical_logic.html
                   "../categorical_logic.html")
    (emitXml-thunk thunk:core_calculus_for_documents.html
                   "../core_calculus_for_documents.html")
    (emitXml seemingly_impossible_functional_programs.html
             "../seemingly_impossible_functional_programs.html")
    (emitXml-thunk thunk:evaluators_abstract_machines.html
                   "../evaluators_abstract_machines.html")
    (emitXml-thunk thunk:abstracting_definitional_interpreters.html
                   "../abstracting_definitional_interpreters.html")
    (emitXml-thunk thunk:abstracting_abstract_machines.html
                   "../abstracting_abstract_machines.html")
    (emitXml-thunk thunk:mystery_tower.html "../mystery_tower.html")
    (emitXml cht.html "../cht.html")
    (emitXml-thunk thunk:cordis_paper_zh.html "../cordis_paper_zh.html")
    (emitXml-thunk thunk:cordis_paper.html "../cordis_paper.html")
    (emitXml cordis.html "../cordis.html")
    (emitXml basic_cat.html "../basic_cat.html")
    (emitXml pl0.html "../pl0.html")
    (emitXml context_OS.html "../context_OS.html")
    (emitXml ai.html "../ai.html")
    (emitXml dsh2.html "../dsh2.html")
    (emitXml dsh1.html "../dsh1.html")
    (emitXml dsh0.html "../dsh0.html")
    (emitXml dsh.html "../dsh.html")
    (emitXml extensible_spec.html
             "../extensible_spec.html")
    (emitXml extensible_modern.html
             "../extensible_modern.html")
    (emitXml locally_nameless.html
             "../locally_nameless.html")
    (emitXml abstract_sl.html
             "../abstract_sl.html")
    (emitXml type_theory_and_homotopy.html
             "../type_theory_and_homotopy.html")
    (emitXml cv.html "../cv.html")
    (emitXml residuated.html
             "../residuated.html")
    (emitXml cps.html "../cps.html")
    (emitXml notes0.html "../notes0.html")
    (emitXml conceptual2.html
             "../conceptual2.html")
    (emitXml conceptual.html
             "../conceptual.html")
    (emitXml iris-notes.html
             "../iris-notes.html")
    (emitXml pli.html "../pli.html")
    (emitXml iris-reference.html
             "../iris-reference.html")
    (emitXml-thunk thunk:iris-lecture-notes.html
             "../iris-lecture-notes.html")
    (emitXml semantics_of_type_systems.html
             "../semantics_of_type_systems.html")
    (emitXml semantics_of_type_systems_lecture_notes.html
             "../semantics_of_type_systems_lecture_notes.html")
    (emitXml iris.html "../iris.html")
    (emitXml introduction_to_logical_relations.html
             "../introduction_to_logical_relations.html")
    (emitXml plcat.html "../plcat.html")
    (emitXml vostd.html "../vostd.html")
    (emitXml hoare.html "../hoare.html")
    (emitXml term_of_commutative_algebra.html
             "../term_of_commutative_algebra.html")
    (emitXml strange.html
             "../strange.html")
    (emitXml method_of_coalgebra.html
             "../method_of_coalgebra.html")
    (emitXml type_theory.html
             "../type_theory.html")
    (emitXml control0.html "../control0.html")
    (emitXml cbpv.html "../cbpv.html")
    (emitXml ownership.html
             "../ownership.html")
    (emitXml-thunk thunk:shift_reset_tutorial.html
                   "../shift_reset_tutorial.html")
    (emitXml intensional_functionals.html "../intensional_functionals.html")
    (emitXml system_t.html "../system_t.html")
    (emitXml-thunk thunk:judgmental.html
                   "../judgmental.html")
    (emitXml-thunk thunk:modality_for_recursion.html
                   "../modality_for_recursion.html")
    (emitXml-thunk thunk:domain_theory.html
                   "../domain_theory.html")
    (emitXml proofs_and_types.html "../proofs_and_types.html")
    (emitXml-thunk thunk:principles_of_dependent_type_theory.html
                   "../principles_of_dependent_type_theory.html")
    (emitXml-thunk thunk:cbpv_siglog.html
                   "../cbpv_siglog.html")
    (emitXml-thunk thunk:bunched_implications.html
                   "../bunched_implications.html")
    (emitXml-thunk thunk:cbn_cbv.html
                   "../cbn_cbv.html")
    (emitXml lcf_programming_language.html "../lcf_programming_language.html")
    (emitXml-thunk thunk:formulae_as_types_control.html
                   "../formulae_as_types_control.html")
    (emitXml data_representations.html "../data_representations.html")
    (emitXml next_700.html "../next_700.html")
    (emitXml-thunk thunk:syntactic_type_soundness.html
                   "../syntactic_type_soundness.html")
    (emitXml-thunk thunk:expressive_power.html
                   "../expressive_power.html")
    (emitXml-thunk thunk:notions_of_computation.html
                   "../notions_of_computation.html")
    (emitXml reynolds_discoveries.html "../reynolds_discoveries.html")
    (emitXml definitional_interpreters.html "../definitional_interpreters.html")
    (emitXml monadic.html "../monadic.html")
    (emitXml linearlisp.html
             "../linearlisp.html")
    (emitXml reversegc.html "../reversegc.html")
    (emitXml algorithms_parallel_and_sequential.html
             "../algorithms_parallel_and_sequential.html")
    (emitXml rabbit.html "../rabbit.html")
    (emitXml rabbit_explained.html "../rabbit_explained.html")
    (emitXml three_implementation_models_for_scheme.html
             "../three_implementation_models_for_scheme.html")
    (emitXml design_of_lisp_based_processors.html
             "../design_of_lisp_based_processors.html")
    (emitXml scheme86.html "../scheme86.html")
    (emitXml security_kernel.html "../security_kernel.html")
    (emitXml shonan_tensor.html "../shonan_tensor.html")
    (emitXml pcb_layout.html "../pcb_layout.html")
    (emitXml planner.html "../planner.html")
    (emitXml understanding_natural_language.html "../understanding_natural_language.html")
    (emitXml hakmem.html "../hakmem.html")
    (emitXml computability_and_complexity.html
             "../computability_and_complexity.html")
    (emitXml partial_evaluation_and_automatic_program_generation.html
             "../partial_evaluation_and_automatic_program_generation.html")
    (emitXml substructural_logics.html
             "../substructural_logics.html")
    (emitXml ptlp.html "../ptlp.html")
    (emitXml seplogic_notes.html
             "../seplogic_notes.html")
    (emitXml lax.html "../lax.html")
    (emitXml seplogic.html "../seplogic.html")
    (emitXml differential.html
             "../differential.html")
    (emitXml matrix.html "../matrix.html")
    (emitXml global_calculus.html
             "../global_calculus.html")
    (emitXml diary.html "../diary.html")
    (emitXml smathml_guide0.html
             "../smathml_guide0.html")
    (emitXml aitr794.html "../aitr794.html")
    (emitXml kailai.html "../kailai.html")
    (emitXml imperative.html "../imperative.html")
    (emitXml context.html "../context.html")
    (emitXml gtm5.html "../gtm5.html")
    (emitXml exercises_in_programming.html
             "../exercises_in_programming.html")
    (emitXml contract.html
             "../contract.html")
    (emitXml napier.html "../napier.html")
    (emitXml coalgebra.html
             "../coalgebra.html")
    (emitXml coalgebra_tutorial.html
             "../coalgebra_tutorial.html")
    (emitXml tropical.html "../tropical.html")
    (emitXml galois_connections.html
             "../galois_connections.html")
    (emitXml abstract_continuation.html
             "../abstract_continuation.html")
    (emitXml logical_relations.html
             "../logical_relations.html")
    (emitXml realizability.html
             "../realizability.html")
    (emitXml nuprl.html "../nuprl.html")
    (emitXml modal_logic.html
             "../modal_logic.html")
    (emitXml agca.html "../agca.html")
    (emitXml real.html "../real.html")
    (emitXml continuous_lattices.html
             "../continuous_lattices.html")
    (emitXml lcf.html "../lcf.html")
    (emitXml manifolds.html "../manifolds.html")
    (emitXml galgame.html "../galgame.html")
    (emitXml unification.html
             "../unification.html")
    (emitXml modal_type_theory.html
             "../modal_type_theory.html")
    (emitXml modal_analysis.html
             "../modal_analysis.html")
    (emitXml cmu15122.html "../cmu15122.html")
    (emitXml lattice_theory.html
             "../lattice_theory.html")
    (emitXml hott_intro.html "../hott_intro.html")
    (emitXml atitapl.html "../atitapl.html")
    (emitXml modal_types.html
             "../modal_types.html")
    (emitXml cml.html "../cml.html")
    (emitXml cmu.html "../cmu.html")
    (emitXml macro.html "../macro.html")
    (emitXml universal_coalgebra.html
             "../universal_coalgebra.html")
    (emitXml aczel1997.html
             "../aczel1997.html")
    (emitXml constructive_logic_notes.html
             "../constructive_logic_notes.html")
    (emitXml algebraic_subtyping.html
             "../algebraic_subtyping.html")
    (emitXml pfpl.html "../pfpl.html")
    (emitXml rewrite.html "../rewrite.html")
    (emitXml automated.html "../automated.html")
    (emitXml control.html "../control.html")
    (emitXml control_structures.html "../control_structures.html")
    (emitXml logic.html "../logic.html")
    (emitXml plan.html "../plan.html")
    (emitXml huyan.html "../huyan.html")
    (emitXml index.html "../index.html")
    (emitXml useless.html "../useless.html")
    (emitXml ai_translations.html "../ai_translations.html")
    (emitCss styles.css "../styles.css")
    (emitXml rss.xml "../rss.xml"))
  (parameterize ([replace? #f])
    (emitXml picture.html "../picture.html"))
  (emitXml-thunk
   thunk:topos.html
   "../topos.html")
  (emitXml-thunk
   thunk:proof_theory_and_algebra_in_logic.html
   "../proof_theory_and_algebra_in_logic.html")
  (emitXml-thunk thunk:measure.html
                 "../measure.html")
  (emitXml-thunk
   thunk:denotational_semantics_notes.html
   "../denotational_semantics_notes.html")
  (emitXml-thunk thunk:tapl.html
                 "../tapl.html")
  (emitXml-thunk thunk:cat_awodey.html
                 "../cat_awodey.html")
  (emitXml ds.html "../ds.html")
  (emitXml domain.html "../domain.html")
  (emitXml analysis1_amann.html
           "../analysis1_amann.html")
  (emitXml abstract.html "../abstract.html")
  (emitXml abel.html "../abel.html")
  (emitXml vector_analysis.html
           "../vector_analysis.html")
  (emitXml msp.html "../msp.html")
  (emitXml manifolds_and_geometry.html
           "../manifolds_and_geometry.html")
  (emitXml boolean.html "../boolean.html")
  (emitXml sicm.html "../sicm.html")
  (emitXml analysis1_godement.html
           "../analysis1_godement.html")
  (emitXml bps.html "../bps.html")
  (emitXml zork.html "../zork.html")
  (emitXml metaocaml.html "../metaocaml.html")
  (emitXml hot.html "../hot.html")
  (emitXml hot_01_sax.html "../hot_01_sax.html")
  (emitXml hot_02_typechecking.html "../hot_02_typechecking.html")
  (emitXml hot_glossary.html "../hot_glossary.html")
  (emitXml habil.html "../habil.html")
  (emitXml twolevel.html "../twolevel.html")
  (emitXml inverse.html "../inverse.html")
  (emitXml jones.html "../jones.html")
  (emitXml cltt.html "../cltt.html")
  (emitXml smathml1.html "../smathml1.html")
  (emitXml smathml0.html "../smathml0.html")
  (emitXml some_programs.html "../some_programs.html")
  (emitXml brzozowski.html "../brzozowski.html")
  (emitXml programming.html "../programming.html")
  (emitXml linear_algebra.html "../linear_algebra.html")
  (emitXml-thunk
   thunk:linear_algebra_exercises.html
   "../linear_algebra_exercises.html")
  (emitXml eopl.html "../eopl.html")
  (emitXml smathml.html "../smathml.html")
  (emitXml geometric_algebra.html "../geometric_algebra.html")
  (emitXml lem_editor.html "../lem_editor.html")
  (emitXml zil.html "../zil.html")
  (emitXml-thunk thunk:curry-howard.html
                 "../curry-howard.html")
  (emitXml Ship-of-Theseus.html "../Ship-of-Theseus.html")
  (emitXml misc.html "../misc.html")
  (emitXml computation_structures.html "../computation_structures.html")
  (emitXml books.html "../books.html")
  (emitXml links.html "../links.html")
  (emitXml smathml_ref.html "../smathml_ref.html")
  (emitXml ilinks.html "../ilinks.html")
  (emitXml smathml_comments.html "../smathml_comments.html")
  (emitXml hoffman.html "../hoffman.html")
  (emitXml linear_algebra_contents.html "../linear_algebra_contents.html")
  (emitXml hoffman_ch1.html "../hoffman_ch1.html")
  (emitXml hoffman_ch2.html "../hoffman_ch2.html")
  (emitXml hoffman_ch3.html "../hoffman_ch3.html")
  (emitXml hoffman_ch4.html "../hoffman_ch4.html")
  (emitXml hoffman_ch5.html "../hoffman_ch5.html")
  (emitXml hoffman_ch6.html "../hoffman_ch6.html")
  (emitXml hoffman_ch7.html "../hoffman_ch7.html")
  (emitXml hoffman_ch8.html "../hoffman_ch8.html")
  (emitXml hoffman_ch9.html "../hoffman_ch9.html")
  (emitXml hoffman_ch10.html "../hoffman_ch10.html")
  (emitXml intro.html "../intro.html")
  (emitXml sos.html "../sos.html")
  (emitXml prot.html "../prot.html")
  (emitXml fdg.html "../fdg.html")
  (emitXml sewpr.html "../sewpr.html")
  (emitXml dsaa.html "../dsaa.html")
  (emitXml timp.html "../timp.html")
  (emitXml tg.html "../tg.html")
  (emitXml sdf.html "../sdf.html")
  (emitXml synclo.html "../synclo.html")
  (emitXml series.html "../series.html")
  (emitXml calculus.html "../calculus.html")
  (emitXml sml-history.html "../sml-history.html")
  (emitXml french.html "../french.html")
  (emitXml maxima.html "../maxima.html")
  (emitXml scheme_cg.html "../scheme_cg.html")
  (emitXml cad.html "../cad.html")
  (emitXml synsem.html "../synsem.html")
  (emitXml corewar.html "../corewar.html")
  (emitXml lapb.html "../lapb.html")
  (emitXml order.html "../order.html")
  (emitXml lattices.html "../lattices.html")
  (emitXml lambda.html "../lambda.html")
  (emitXml calculus_dieudonne.html "../calculus_dieudonne.html")
  (emitXml oplss.html "../oplss.html")
  (emitXml session_mailbox_01.html "../session_mailbox_01.html")
  (emitXml session_mailbox_02.html "../session_mailbox_02.html")
  (emitXml pe_jones.html "../pe_jones.html")
  (emitXml fp_domain.html "../fp_domain.html")
  (emitXml analysis_dieudonne.html "../analysis_dieudonne.html")
  (emitXml illustrations.html "../illustrations.html")
  (emitXml analysis3_amann.html "../analysis3_amann.html")
  (emitXml classical_complex_analysis.html "../classical_complex_analysis.html")
  (emitXml hoffman_appendix.html "../hoffman_appendix.html")
  (emitXml analysis_notes.html "../analysis_notes.html")
  (emitXml fdvs.html "../fdvs.html")
  (emitXml linear_algebra_notes.html "../linear_algebra_notes.html")
  (emitXml hoffman_preface.html "../hoffman_preface.html")
  (emitXml combinatorics_notes.html "../combinatorics_notes.html")
  (emitXml-thunk thunk:hott.html
                 "../hott.html")
  (emitXml-thunk
   thunk:exercises_in_analysis.html
   "../exercises_in_analysis.html")
  (emitXml blind.html "../blind.html")
  (emitCss french.css "../french.css")
  (emitXml lattice_theory_notes.html "../lattice_theory_notes.html")
  (emitXml lattice_notes.html "../lattice_notes.html")
  (emitXml hocl.html "../hocl.html")
  (emitXml macro_notes.html "../macro_notes.html")
  (emitXml macro_dsl.html "../macro_dsl.html")
  (emitXml algebra.html "../algebra.html")
  (emitXml-thunk thunk:p423.html
                 "../p423.html")
  (emitXml clos.html "../clos.html")
  (emitXml-thunk thunk:little_typer.html
                 "../little_typer.html")
  (emitXml game_design.html "../game_design.html")
  (emitXml cmu15210.html "../cmu15210.html")
  (emitXml proof_theory.html "../proof_theory.html")
  (emitXml kerodon.html "../kerodon.html")
  (emitXml-thunk thunk:monad.html "../monad.html")
  (emitXml polynomial_computation.html "../polynomial_computation.html")
  (emitXml elements_knopp.html "../elements_knopp.html")
  (emitXml classical_ai.html "../classical_ai.html")
  (emitXml pointless.html "../pointless.html")
  (emitXml refal.html "../refal.html")
  (emitXml zipper.html "../zipper.html")
  (emitXml generic_zipper.html "../generic_zipper.html")
  (emitXml delimited_control.html "../delimited_control.html")
  (emitXml types.html "../types.html")
  (emitXml aimtr.html "../aimtr.html")
  (emitXml simple-ad.html "../simple-ad.html")
  (emitXml-thunk
   thunk:linear_logic_notes.html
   "../linear_logic_notes.html")
  (emitXml qualitative_representations.html "../qualitative_representations.html")
  (emitXml game_semantics.html "../game_semantics.html")
  (emitXml pihkal.html "../pihkal.html")
  (emitXml continuation.html "../continuation.html")
  (emitXml cmu15458.html "../cmu15458.html")
  (emitXml catlog.html "../catlog.html")
  (emitXml game_programming.html "../game_programming.html")
  (emitXml implicit.html "../implicit.html")
  (emitXml set_theory.html "../set_theory.html")
  (emitXml godel.html "../godel.html")
  (emitXml fear-of-macros.html "../fear-of-macros.html")
  (emitXml reviews.html "../reviews.html")
  (emitXml exercises_in_lattice_theory.html
           "../exercises_in_lattice_theory.html")
  (emitXml tspl4.html "../tspl4.html")
  (emitXml commalg.html "../commalg.html")
  (emitXml lazy_eager_greedy.html "../lazy_eager_greedy.html")
  (emitXml nlab.html "../nlab.html")
  (emitXml csug.html "../csug.html")
  (emitXml 3imp.html "../3imp.html")
  (emitXml plane_algebraic_curves.html
           "../plane_algebraic_curves.html")
  (emitXml game_programming_notes.html
           "../game_programming_notes.html")
  (emitXml prafm.html "../prafm.html")
  (emitXml engine.html "../engine.html")
  (emitXml ski.html "../ski.html")
  (emitXml cmu15150.html "../cmu15150.html")
  (emitXml language_cognitive.html "../language_cognitive.html")
  (emitXml papers_plan.html "../papers_plan.html")
  (emitXml having_an_effect.html "../having_an_effect.html")
  (emitXml array.html "../array.html")
  (emitXml algebraic_topology.html
           "../algebraic_topology.html")
  (emitXml machine_logic.html
           "../machine_logic.html")
  (emitXml induc.html "../induc.html")
  (emitXml smathml_everything.html
           "../smathml_everything.html")
  (emitXml proof_tree_test.html
           "../proof_tree_test.html")
  (emitXml spt.html "../spt.html")
  (emitXml substructural.html
           "../substructural.html")
  (emitXml spec.html "../spec.html")
  (emitXml object.html "../object.html")
  (emitXml practical_implementation.html
           "../practical_implementation.html")
  (emitXml haskell_music.html "../haskell_music.html")
  (emitXml mop.html "../mop.html")
  (emitXml mop_racket.html "../mop_racket.html")
  (emitXml stone.html "../stone.html")
  (emitXml topology_via_logic.html
           "../topology_via_logic.html")
  (emitXml unified.html "../unified.html")
  (emitXml map_monoid_reduce.html "../map_monoid_reduce.html")
  (emitXml PrincipiaMathematica.html "../PrincipiaMathematica.html")
  (emitXml voevodsky_motivic.html "../voevodsky_motivic.html")
  (emitXml lambda_calc.html "../lambda_calc.html")
  (emitXml nbe.html "../nbe.html")
  (emitXml generalization.html "../generalization.html")
  (emitXml type_theory_and_category_theory.html
           "../type_theory_and_category_theory.html")
  (emitXml functorial_semantics.html "../functorial_semantics.html")
  (emitXml p523.html "../p523.html")
  (emitXml p523_assign1.html "../p523_assign1.html")
  (emitXml p523_assign2.html "../p523_assign2.html")
  (emitXml p523_assign3.html "../p523_assign3.html")
  (emitXml p523_assign4.html "../p523_assign4.html")
  (emitXml p523_assign5.html "../p523_assign5.html")
  (emitXml p523_assign6.html "../p523_assign6.html")
  (emitXml p523_assign7.html "../p523_assign7.html")
  (emitXml p523_assign8.html "../p523_assign8.html")
  (emitXml p523_assign9.html "../p523_assign9.html")
  (emitXml p523_assign10.html "../p523_assign10.html")
  (emitXml p523_assign11.html "../p523_assign11.html")
  (emitXml p523_assign13.html "../p523_assign13.html")
  (emitXml p523_assign14.html "../p523_assign14.html")
  (emitXml p523_assign15.html "../p523_assign15.html")
  )
#;
(time (emit-web))
;#;
(time (parameterize ([replace? #t]
                     [compute-size? #t])
        (emit-web)))
(define (iterate thunk n)
  (if (= n 0)
      (void)
      (begin
        (thunk)
        (iterate thunk (- n 1)))))
;(time (iterate thunk:cat_awodey.html 500))
