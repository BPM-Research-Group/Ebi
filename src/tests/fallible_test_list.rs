use crate::{
    ebi_commands::{
        ebi_command_analyse::{EBI_ANALYSE_MEDOID, EBI_ANALYSE_MINPROB},
        ebi_command_analyse_non_stochastic::{
            EBI_ANALYSE_NON_STOCHASTIC_CLUSTER, EBI_ANALYSE_NON_STOCHASTIC_EXECUTIONS,
            EBI_ANALYSE_NON_STOCHASTIC_MEDOID,
        },
        ebi_command_association::EBI_ASSOCIATION_ATTRIBUTE,
        ebi_command_conformance::{
            EBI_CONFORMANCE_CHI_SQUARED_SAMPLE, EBI_CONFORMANCE_EARTH_MOVERS,
            EBI_CONFORMANCE_EARTH_MOVERS_SAMPLE, EBI_CONFORMANCE_GAIN_PRECISION,
            EBI_CONFORMANCE_GAIN_RECALL, EBI_CONFORMANCE_HELLINGER_SAMPLE,
            EBI_CONFORMANCE_JSSC_SAMPLE, EBI_CONFORMANCE_UEMSC_SAMPLE,
        },
        ebi_command_conformance_non_stochastic::{
            EBI_CONFORMANCE_NON_STOCHASTIC_ALIGNMENTS,
            EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
            EBI_CONFORMANCE_NON_STOCHASTIC_SET_ALIGNMENTS,
        },
        ebi_command_discover::{
            EBI_DISCOVER_ALIGNMENTS_BPMN, EBI_DISCOVER_ALIGNMENTS_DFG, EBI_DISCOVER_ALIGNMENTS_LPN,
            EBI_DISCOVER_ALIGNMENTS_TREE,
        },
        ebi_command_sample::EBI_SAMPLE_TRACES,
        ebi_command_test::{EBI_TEST_BOOTSTRAP, EBI_TEST_LOG_ATTRIBUTE},
    },
    ebi_framework::EbiCommand,
};

/// these tests are known, accepted and required to fail
pub(crate) const FALLIBLE_TESTS: &'static [(&'static EbiCommand, &'static [&'static str])] = &[
    (
        &EBI_ANALYSE_MEDOID,
        &[
            "trait finite stochastic language#./testfiles/empty.xes",
            "*",
        ],
    ),
    (
        &EBI_ANALYSE_MEDOID,
        &[
            "trait finite stochastic language#./testfiles/empty.slang",
            "usize 1",
        ],
    ),
    (
        &EBI_ANALYSE_MINPROB,
        &[
            "trait stochastic deterministic semantics#./testfiles/empty.xes",
            "*",
        ],
    ),
    (
        &EBI_ANALYSE_MINPROB,
        &[
            "trait stochastic deterministic semantics#./testfiles/empty.sdfa",
            "*",
        ],
    ),
    (
        &EBI_ANALYSE_MINPROB,
        &[
            "trait stochastic deterministic semantics#./testfiles/all_operators.sptree",
            "fraction 0",
        ],
    ),
    (
        &EBI_ANALYSE_MINPROB,
        &[
            "trait stochastic deterministic semantics#./testfiles/fig_c.sdfa",
            "fraction 0",
        ],
    ),
    (
        &EBI_ANALYSE_MINPROB,
        &[
            "trait stochastic deterministic semantics#./testfiles/aa-ab-ba.sdfm",
            "fraction 0",
        ],
    ),
    (
        &EBI_ANALYSE_MINPROB,
        &[
            "trait stochastic deterministic semantics#./testfiles/aa-ab-ba.dfg",
            "fraction 0",
        ],
    ),
    (
        &EBI_ANALYSE_NON_STOCHASTIC_CLUSTER,
        &["trait finite language#./testfiles/empty.xes", "usize 1"],
    ),
    (
        &EBI_ANALYSE_NON_STOCHASTIC_CLUSTER,
        &["trait finite language#./testfiles/empty.slang", "usize 1"],
    ),
    (
        &EBI_ANALYSE_NON_STOCHASTIC_EXECUTIONS,
        &["*", "trait semantics#./testfiles/empty_2.ptree"],
    ),
    (
        &EBI_ANALYSE_NON_STOCHASTIC_EXECUTIONS,
        &["*", "trait semantics#./testfiles/empty.sdfa"],
    ),
    (
        &EBI_ANALYSE_NON_STOCHASTIC_EXECUTIONS,
        &["*", "trait semantics#./testfiles/empty.dfm"],
    ),
    (
        &EBI_ANALYSE_NON_STOCHASTIC_MEDOID,
        &["trait finite language#./testfiles/empty.xes", "usize 1"],
    ),
    (
        &EBI_ANALYSE_NON_STOCHASTIC_MEDOID,
        &["trait finite language#./testfiles/empty.slang", "usize 1"],
    ),
    (
        &EBI_ASSOCIATION_ATTRIBUTE,
        &["*", "string some string", "*"],
    ),
    (
        &EBI_CONFORMANCE_CHI_SQUARED_SAMPLE,
        &[
            "*",
            "trait finite stochastic language#./testfiles/empty.xes",
            "usize 1",
        ],
    ),
    (
        &EBI_CONFORMANCE_CHI_SQUARED_SAMPLE,
        &[
            "*",
            "trait finite stochastic language#./testfiles/empty.slang",
            "usize 1",
        ],
    ),
    (
        &EBI_CONFORMANCE_EARTH_MOVERS,
        &[
            "*",
            "trait finite stochastic language#./testfiles/empty.xes",
        ],
    ),
    (
        &EBI_CONFORMANCE_EARTH_MOVERS,
        &[
            "*",
            "trait finite stochastic language#./testfiles/empty.slang",
        ],
    ),
    (
        &EBI_CONFORMANCE_EARTH_MOVERS_SAMPLE,
        &[
            "*",
            "trait finite stochastic language#./testfiles/empty.xes",
            "*",
        ],
    ),
    (
        &EBI_CONFORMANCE_EARTH_MOVERS_SAMPLE,
        &[
            "*",
            "trait finite stochastic language#./testfiles/empty.slang",
            "usize 1",
        ],
    ),
    (
        &EBI_CONFORMANCE_GAIN_PRECISION,
        &[
            "*",
            "object stochastic deterministic finite automaton#./testfiles/empty.sdfa",
            "fraction 0",
        ],
    ),
    (
        &EBI_CONFORMANCE_GAIN_PRECISION,
        &[
            "*",
            "object stochastic deterministic finite automaton#./testfiles/empty.slang",
            "fraction 0",
        ],
    ),
    (
        &EBI_CONFORMANCE_GAIN_PRECISION,
        &[
            "*",
            "object stochastic deterministic finite automaton#./testfiles/empty_trace.slang",
            "fraction 0",
        ],
    ),
    (
        &EBI_CONFORMANCE_GAIN_PRECISION,
        &[
            "*",
            "object stochastic deterministic finite automaton#./testfiles/a-b_multiple_separators.csv",
            "fraction 0",
        ],
    ),
    (
        &EBI_CONFORMANCE_GAIN_PRECISION,
        &[
            "*",
            "object stochastic deterministic finite automaton#./testfiles/aa.slang",
            "fraction 0",
        ],
    ),
    (
        &EBI_CONFORMANCE_GAIN_PRECISION,
        &[
            "*",
            "object stochastic deterministic finite automaton#./testfiles/a-b_multiple_separators.csv",
            "fraction 0",
        ],
    ),
    (
        &EBI_CONFORMANCE_GAIN_PRECISION,
        &[
            "*",
            "object stochastic deterministic finite automaton#./testfiles/aa.slang",
            "fraction 0",
        ],
    ),
    (
        &EBI_CONFORMANCE_GAIN_PRECISION,
        &[
            "*",
            "object stochastic deterministic finite automaton#./testfiles/empty.xes",
            "fraction 0",
        ],
    ),
    (
        &EBI_CONFORMANCE_GAIN_PRECISION,
        &[
            "*",
            "object stochastic deterministic finite automaton#./testfiles/a-b.csv",
            "fraction 0",
        ],
    ),
    (
        &EBI_CONFORMANCE_GAIN_PRECISION,
        &[
            "*",
            "object stochastic deterministic finite automaton#./testfiles/bb.slang",
            "fraction 0",
        ],
    ),
    (
        &EBI_CONFORMANCE_GAIN_PRECISION,
        &[
            "*",
            "object stochastic deterministic finite automaton#./testfiles/oc-log.ocel",
            "fraction 0",
        ],
    ),
    (
        &EBI_CONFORMANCE_GAIN_PRECISION,
        &[
            "*",
            "object stochastic deterministic finite automaton#./testfiles/ba.slang",
            "fraction 0",
        ],
    ),
    (
        &EBI_CONFORMANCE_GAIN_RECALL,
        &[
            "trait finite stochastic language#./testfiles/a-b.csv",
            "*",
            "fraction 0",
        ],
    ),
    (
        &EBI_CONFORMANCE_HELLINGER_SAMPLE,
        &[
            "*",
            "trait finite stochastic language#./testfiles/empty.xes",
            "usize 1",
        ],
    ),
    (
        &EBI_CONFORMANCE_HELLINGER_SAMPLE,
        &[
            "*",
            "trait finite stochastic language#./testfiles/empty.slang",
            "usize 1",
        ],
    ),
    (
        &EBI_CONFORMANCE_JSSC_SAMPLE,
        &[
            "*",
            "trait finite stochastic language#./testfiles/empty.xes",
            "usize 1",
        ],
    ),
    (
        &EBI_CONFORMANCE_JSSC_SAMPLE,
        &[
            "*",
            "trait finite stochastic language#./testfiles/empty.slang",
            "usize 1",
        ],
    ),
    (
        &EBI_CONFORMANCE_UEMSC_SAMPLE,
        &[
            "*",
            "trait finite stochastic language#./testfiles/empty.slang",
            "usize 1",
        ],
    ),
    (
        &EBI_CONFORMANCE_UEMSC_SAMPLE,
        &[
            "*",
            "trait finite stochastic language#./testfiles/empty.xes",
            "usize 1",
        ],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ALIGNMENTS,
        &["*", "trait semantics#./testfiles/empty.xes", "string auto"],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ALIGNMENTS,
        &["*", "object process tree#./testfiles/empty.ptree", "string auto"],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ALIGNMENTS,
        &["*", "trait semantics#./testfiles/empty_2.ptree", "string auto"],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ALIGNMENTS,
        &["*", "object process tree#./testfiles/empty_2.ptree", "string auto"]
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ALIGNMENTS,
        &["*", "trait semantics#./testfiles/empty.dfm", "string auto"],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ALIGNMENTS,
        &["*", "trait semantics#./testfiles/empty.sdfa", "string auto"],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ALIGNMENTS,
        &["*", "trait semantics#./testfiles/empty.lang", "string auto"],
    ),
    (
        &EBI_ANALYSE_NON_STOCHASTIC_CLUSTER,
        &["trait finite language#./testfiles/empty.lang", "usize 1"],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/BPI_Challenge_2013_closed_problems.xes.gz-dfg.dfg",
        ],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/bpic12-a.xes.gz-dfg.dfg",
        ],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &["*", "trait semantics#./testfiles/a-b_star_empty.dfm"],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/a-b.xes.gz",
        ],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/a-b.xes",
        ],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/a-b-flower.ptree",
        ],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/a-b-double.xes",
        ],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/aa-ab-ba.dfa",
        ],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/a.pnml",
        ],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/aa-aaa-bb.slpn",
        ],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/a-b_star.dfm",
        ],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/bb.slang",
        ],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/acb-abc-ad-aded-adeded-adededed.slang",
        ],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &["*", "trait semantics#./testfiles/empty.xes"],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &["*", "trait semantics#./testfiles/empty_2.ptree"],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &["*", "trait semantics#./testfiles/empty.lang"],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/flower.bpmn",
        ],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/aa-ab-ba.ptree",
        ],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/seq(a-xor(b-c)).sptree",
        ],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/ba-aa-ab.slang",
        ],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/a-b.slang",
        ],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/simple_markovian_abstraction.slpn",
        ],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/all_operators.ptree",
        ],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/aa-ab-ba.lang",
        ],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/model.sbpmn.spolang",
        ],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/all_operators.sptree",
        ],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &["*", "trait semantics#./testfiles/empty.lpn"],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &["*", "trait semantics#./testfiles/empty.dfm"],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/a-b_star_empty_trace.dfm",
        ],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &["*", "trait semantics#./testfiles/empty.sdfa"],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/a-aa-bb.slpn",
        ],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/aa-ab-ba.dfg",
        ],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/aa-ab-ba.lpn",
        ],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/aa-ab-ba.ptml",
        ],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/aa-ab-ba.sdfa",
        ],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/aa-ab-ba.sdfm",
        ],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/aa-ab-ba.slang",
        ],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/aa-ab-ba.slang.dfm",
        ],
    ),
    (
		&EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/aa-ab-ba.nfa"			
        ]
		),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/a.powl"
        ]
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/a_skippable.powl"
        ]
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/a-b.csv"
        ]
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_ESCAPING_EDGES_PRECISION,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "trait semantics#./testfiles/a-b_multiple_separators.csv"
        ]
    ),
    (
        &EBI_ANALYSE_NON_STOCHASTIC_EXECUTIONS,
        &["*", "trait semantics#./testfiles/empty.xes"],
    ),
    (
        &EBI_ANALYSE_NON_STOCHASTIC_EXECUTIONS,
        &["*", "trait semantics#./testfiles/empty.lang"],
    ),
    (
        &EBI_ANALYSE_NON_STOCHASTIC_MEDOID,
        &["trait finite language#./testfiles/empty.lang", "*"],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_SET_ALIGNMENTS,
        &["*", "trait semantics#./testfiles/empty.xes"],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_SET_ALIGNMENTS,
        &["*", "trait semantics#./testfiles/empty_2.ptree"],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_SET_ALIGNMENTS,
        &["*", "trait semantics#./testfiles/empty.dfm"],
    ),
    (
        &EBI_CONFORMANCE_NON_STOCHASTIC_SET_ALIGNMENTS,
        &["*", "trait semantics#./testfiles/empty.sdfa"],
    ),
    (
			&EBI_DISCOVER_ALIGNMENTS_BPMN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object business process model and notation#./testfiles/a-b-flower.ptree"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_BPMN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object business process model and notation#./testfiles/a-b_star.dfm"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_BPMN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object business process model and notation#./testfiles/a-b_star_empty.dfm"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_BPMN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object business process model and notation#./testfiles/a-b_star_empty_trace.dfm"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_BPMN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object business process model and notation#./testfiles/a.pnml"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_BPMN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object business process model and notation#./testfiles/a.powl"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_BPMN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object business process model and notation#./testfiles/a_skippable.powl"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_BPMN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object business process model and notation#./testfiles/aa-aaa-bb.slpn"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_BPMN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object business process model and notation#./testfiles/aa-ab-ba.dfa"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_BPMN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object business process model and notation#./testfiles/aa-ab-ba.dfg"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_BPMN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object business process model and notation#./testfiles/aa-ab-ba.lpn"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_BPMN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object business process model and notation#./testfiles/aa-ab-ba.nfa"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_BPMN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object business process model and notation#./testfiles/aa-ab-ba.ptml"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_BPMN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object business process model and notation#./testfiles/aa-ab-ba.sdfa"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_BPMN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object business process model and notation#./testfiles/aa-ab-ba.sdfm"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_BPMN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object business process model and notation#./testfiles/aa-ab-ba.slang.dfm"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_BPMN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object business process model and notation#./testfiles/aa-ab-ba_ali.slpn"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_BPMN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object business process model and notation#./testfiles/aa-ab-ba_occ-f64.slpn"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_BPMN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object business process model and notation#./testfiles/aa-ab-ba_occ.slpn"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_BPMN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object business process model and notation#./testfiles/aa-ab-ba_uni.slpn"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_BPMN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object business process model and notation#./testfiles/aa.ptree"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_BPMN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object business process model and notation#./testfiles/acb-abc-ad-aded-adeded-adededed.slang.sdfa"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_BPMN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object business process model and notation#./testfiles/all_operators.ptree"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_BPMN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object business process model and notation#./testfiles/aa-ab-ba.ptree"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_BPMN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object business process model and notation#./testfiles/a-aa-bb.slpn"			
			]
		),
        (
        &EBI_DISCOVER_ALIGNMENTS_DFG,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "object directly follows graph#./testfiles/aa-ab-ba.dfg"
        ]
    ),
        (
        &EBI_DISCOVER_ALIGNMENTS_DFG,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "object directly follows graph#./testfiles/bpic12-a.xes.gz-dfg.dfg"
        ]
    ),
    (
        &EBI_DISCOVER_ALIGNMENTS_LPN,
        &[
            "object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
            "object labelled Petri net#./testfiles/a_skippable.powl"			
        ]
    ),
    (
			&EBI_DISCOVER_ALIGNMENTS_LPN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object labelled Petri net#./testfiles/a.powl"			
			]
		),
    (
			&EBI_DISCOVER_ALIGNMENTS_LPN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object labelled Petri net#./testfiles/a.pnml"			
			]
		),
    (
			&EBI_DISCOVER_ALIGNMENTS_LPN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object labelled Petri net#./testfiles/aa.ptree"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_LPN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object labelled Petri net#./testfiles/a-aa-bb.slpn"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_LPN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object labelled Petri net#./testfiles/aa-ab-ba.dfa"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_LPN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object labelled Petri net#./testfiles/aa-aaa-bb.slpn"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_LPN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object labelled Petri net#./testfiles/a-b_star_empty_trace.dfm"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_LPN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object labelled Petri net#./testfiles/a-b_star_empty.dfm"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_LPN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object labelled Petri net#./testfiles/acb-abc-ad-aded-adeded-adededed.slang.sdfa"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_LPN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object labelled Petri net#./testfiles/aa-ab-ba_unreachable_final_state.dfa"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_LPN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object labelled Petri net#./testfiles/aa-ab-ba_uni.slpn"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_LPN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object labelled Petri net#./testfiles/aa-ab-ba_occ.slpn"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_LPN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object labelled Petri net#./testfiles/a-b_star.dfm"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_LPN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object labelled Petri net#./testfiles/aa-ab-ba_occ-f64.slpn"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_LPN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object labelled Petri net#./testfiles/aa-ab-ba_ali.slpn"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_LPN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object labelled Petri net#./testfiles/aa-ab-ba.slang.dfm"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_LPN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object labelled Petri net#./testfiles/aa-ab-ba.sdfm"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_LPN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object labelled Petri net#./testfiles/aa-ab-ba.sdfa"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_LPN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object labelled Petri net#./testfiles/aa-ab-ba.ptree"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_LPN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object labelled Petri net#./testfiles/aa-ab-ba.ptml"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_LPN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object labelled Petri net#./testfiles/aa-ab-ba.nfa"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_LPN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object labelled Petri net#./testfiles/aa-ab-ba.lpn"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_LPN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object labelled Petri net#./testfiles/aa-ab-ba.dfg"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_LPN,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object labelled Petri net#./testfiles/a-b-flower.ptree"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_TREE,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object process tree#./testfiles/aa.ptree"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_TREE,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object process tree#./testfiles/seq(a-xor(b-c)).ptree"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_TREE,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object process tree#./testfiles/seq(a-xor(b-c))-uniform.sptree"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_TREE,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object process tree#./testfiles/all_operators.sptree"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_TREE,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object process tree#./testfiles/all_operators.ptree"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_TREE,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object process tree#./testfiles/aa-ab-ba.ptree"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_TREE,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object process tree#./testfiles/tree.ptree"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_TREE,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object process tree#./testfiles/seq(a-xor(b-c)).sptree"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_TREE,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object process tree#./testfiles/aa-ab-ba.ptml"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_TREE,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object process tree#./testfiles/a-b-flower.ptree"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_TREE,
			&[
				"object stochastic language of alignments#./testfiles/aa-ab-ba.sali",
				"object process tree#./testfiles/valid nested.ptml"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_TREE,
			&[
				"*",
				"object process tree#./testfiles/empty.ptree"			
			]
		),
        (
			&EBI_DISCOVER_ALIGNMENTS_TREE,
			&[
				"*",
				"object process tree#./testfiles/empty_2.ptree"			
			]
		),
    (
        &EBI_SAMPLE_TRACES,
        &[
            "trait finite stochastic language#./testfiles/empty.xes",
            "*",
        ],
    ),
    (
        &EBI_SAMPLE_TRACES,
        &[
            "trait finite stochastic language#./testfiles/empty.slang",
            "*",
        ],
    ),
    (
        &EBI_TEST_BOOTSTRAP,
        &[
            "*",
            "trait finite stochastic language#./testfiles/empty.xes",
            "usize 10",
            "fraction 0.05",
        ],
    ),
    (
        &EBI_TEST_BOOTSTRAP,
        &[
            "*",
            "trait finite stochastic language#./testfiles/empty.xes",
            "usize 10",
            "fraction 1/20"			
        ]
    ),
    (
        &EBI_TEST_BOOTSTRAP,
        &[
            "*",
            "trait finite stochastic language#./testfiles/empty.slang",
            "usize 10",
            "fraction 0.05",
        ],
    ),
    (
        &EBI_TEST_BOOTSTRAP,
        &[
            "trait finite stochastic language#./testfiles/a-b-double.xes",
            "trait finite stochastic language#./testfiles/empty.slang",
            "usize 10",
            "fraction 1/20"			
        ]
    ),
    (
        &EBI_TEST_LOG_ATTRIBUTE,
        &["*", "string some string", "*", "*"],
    ),

];
