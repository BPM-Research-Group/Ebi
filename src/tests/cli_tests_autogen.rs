// This file has been automatically generated. Manual changes will be overridden.

use crate::tests::cli_test_support::assert_cli_reads_inputs;
use ntest::timeout;

	// ==== command ana all ====
	#[test]
	#[timeout(30000)]
	pub fn ana_all_cli_0() {
		assert_cli_reads_inputs(&["ana", "all"], &["./testfiles/a-b-double.xes"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn ana_all_cli_1() {
		assert_cli_reads_inputs(&["ana", "all"], &["./testfiles/simple_log_markovian_abstraction.xes"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn ana_all_cli_2() {
		assert_cli_reads_inputs(&["ana", "all"], &["./testfiles/all_operators.sptree"]);
	}

	// ==== command ana ca ====
	#[test]
	#[timeout(30000)]
	pub fn ana_ca_cli_0() {
		assert_cli_reads_inputs(&["ana", "ca"], &["./testfiles/a-b-double.xes", "10", "1/20"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn ana_ca_cli_1() {
		assert_cli_reads_inputs(&["ana", "ca"], &["./testfiles/alergia.xes", "10", "1/20"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn ana_ca_cli_2() {
		assert_cli_reads_inputs(&["ana", "ca"], &["./testfiles/fig_a.xes", "10", "1/20"]);
	}

	// ==== command ana comp ====
	#[test]
	#[timeout(30000)]
	pub fn ana_comp_cli_0() {
		assert_cli_reads_inputs(&["ana", "comp"], &["./testfiles/a-b-double.xes"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn ana_comp_cli_1() {
		assert_cli_reads_inputs(&["ana", "comp"], &["./testfiles/a-b_multiple_separators.csv"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn ana_comp_cli_2() {
		assert_cli_reads_inputs(&["ana", "comp"], &["./testfiles/fig_a.xes"]);
	}

	// ==== command ana cov ====
	#[test]
	#[timeout(30000)]
	pub fn ana_cov_cli_0() {
		assert_cli_reads_inputs(&["ana", "cov"], &["./testfiles/a-b-double.xes", "0"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn ana_cov_cli_1() {
		assert_cli_reads_inputs(&["ana", "cov"], &["./testfiles/simple_log_markovian_abstraction.xes", "0"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn ana_cov_cli_2() {
		assert_cli_reads_inputs(&["ana", "cov"], &["./testfiles/all_operators.sptree", "0"]);
	}

	// ==== command ana dfgedi ====
	#[test]
	#[timeout(30000)]
	pub fn ana_dfgedi_cli_0() {
		assert_cli_reads_inputs(&["ana", "dfgedi"], &["./testfiles/aa-ab-ba.dfg", "./testfiles/aa-ab-ba.dfg"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn ana_dfgedi_cli_1() {
		assert_cli_reads_inputs(&["ana", "dfgedi"], &["./testfiles/aa-ab-ba.dfg", "./testfiles/bpic12-a.xes.gz-dfg.dfg"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn ana_dfgedi_cli_2() {
		assert_cli_reads_inputs(&["ana", "dfgedi"], &["./testfiles/bpic12-a.xes.gz-dfg.dfg", "./testfiles/aa-ab-ba.dfg"]);
	}

	// ==== command ana dfgedi-nf ====
	#[test]
	#[timeout(30000)]
	pub fn ana_dfgedi_nf_cli_0() {
		assert_cli_reads_inputs(&["ana", "dfgedi-nf"], &["./testfiles/aa-ab-ba.dfg", "./testfiles/aa-ab-ba.dfg"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn ana_dfgedi_nf_cli_1() {
		assert_cli_reads_inputs(&["ana", "dfgedi-nf"], &["./testfiles/aa-ab-ba.dfg", "./testfiles/bpic12-a.xes.gz-dfg.dfg"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn ana_dfgedi_nf_cli_2() {
		assert_cli_reads_inputs(&["ana", "dfgedi-nf"], &["./testfiles/bpic12-a.xes.gz-dfg.dfg", "./testfiles/aa-ab-ba.dfg"]);
	}

	// ==== command ana en ====
	#[test]
	#[timeout(30000)]
	pub fn ana_en_cli_0() {
		assert_cli_reads_inputs(&["ana", "en"], &["./testfiles/a-b-double.xes"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn ana_en_cli_1() {
		assert_cli_reads_inputs(&["ana", "en"], &["./testfiles/bpic12-a.xes.gz-dfg.dfg"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn ana_en_cli_2() {
		assert_cli_reads_inputs(&["ana", "en"], &["./testfiles/aa.slang"]);
	}

	// ==== command ana med ====
	#[test]
	#[timeout(30000)]
	pub fn ana_med_cli_0() {
		assert_cli_reads_inputs(&["ana", "med"], &["./testfiles/a-b-double.xes", "1"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn ana_med_cli_1() {
		assert_cli_reads_inputs(&["ana", "med"], &["./testfiles/ab-acd-abbb-2.slang", "1"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn ana_med_cli_2() {
		assert_cli_reads_inputs(&["ana", "med"], &["./testfiles/carrasco.slang", "1"]);
	}

	// ==== command ana minprob ====
	#[test]
	#[timeout(30000)]
	pub fn ana_minprob_cli_0() {
		assert_cli_reads_inputs(&["ana", "minprob"], &["./testfiles/a-aa-bb.slpn", "0"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn ana_minprob_cli_1() {
		assert_cli_reads_inputs(&["ana", "minprob"], &["./testfiles/aa-ab-ba_uni.slpn", "0"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn ana_minprob_cli_2() {
		assert_cli_reads_inputs(&["ana", "minprob"], &["./testfiles/carrasco.slang", "0"]);
	}

	// ==== command ana mode ====
	#[test]
	#[timeout(30000)]
	pub fn ana_mode_cli_0() {
		assert_cli_reads_inputs(&["ana", "mode"], &["./testfiles/a-b-double.xes"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn ana_mode_cli_1() {
		assert_cli_reads_inputs(&["ana", "mode"], &["./testfiles/simple_log_markovian_abstraction.xes"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn ana_mode_cli_2() {
		assert_cli_reads_inputs(&["ana", "mode"], &["./testfiles/all_operators.sptree"]);
	}

	// ==== command ana mostlikely ====
	#[test]
	#[timeout(30000)]
	pub fn ana_mostlikely_cli_0() {
		assert_cli_reads_inputs(&["ana", "mostlikely"], &["./testfiles/a-b-double.xes", "1"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn ana_mostlikely_cli_1() {
		assert_cli_reads_inputs(&["ana", "mostlikely"], &["./testfiles/simple_log_markovian_abstraction.xes", "1"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn ana_mostlikely_cli_2() {
		assert_cli_reads_inputs(&["ana", "mostlikely"], &["./testfiles/all_operators.sptree", "1"]);
	}

	// ==== command ana div ====
	#[test]
	#[timeout(30000)]
	pub fn ana_div_cli_0() {
		assert_cli_reads_inputs(&["ana", "div"], &["./testfiles/a-b-double.xes"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn ana_div_cli_1() {
		assert_cli_reads_inputs(&["ana", "div"], &["./testfiles/ab-acd-abbb-2.slang"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn ana_div_cli_2() {
		assert_cli_reads_inputs(&["ana", "div"], &["./testfiles/carrasco.slang"]);
	}

	// ==== command anans act ====
	#[test]
	#[timeout(30000)]
	pub fn anans_act_cli_0() {
		assert_cli_reads_inputs(&["anans", "act"], &["./testfiles/a-aa-bb.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn anans_act_cli_1() {
		assert_cli_reads_inputs(&["anans", "act"], &["./testfiles/aa-ab-ba_occ.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn anans_act_cli_2() {
		assert_cli_reads_inputs(&["anans", "act"], &["./testfiles/empty.ptree"]);
	}

	// ==== command anans at ====
	#[test]
	#[timeout(30000)]
	pub fn anans_at_cli_0() {
		assert_cli_reads_inputs(&["anans", "at"], &["./testfiles/a-b-double.xes"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn anans_at_cli_1() {
		assert_cli_reads_inputs(&["anans", "at"], &["./testfiles/fig_a.xes"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn anans_at_cli_2() {
		assert_cli_reads_inputs(&["anans", "at"], &["./testfiles/a-b.csv"]);
	}

	// ==== command anans bnd ====
	#[test]
	#[timeout(30000)]
	pub fn anans_bnd_cli_0() {
		assert_cli_reads_inputs(&["anans", "bnd"], &["./testfiles/a-b-double.xes"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn anans_bnd_cli_1() {
		assert_cli_reads_inputs(&["anans", "bnd"], &["./testfiles/fig_a.xes"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn anans_bnd_cli_2() {
		assert_cli_reads_inputs(&["anans", "bnd"], &["./testfiles/a-b.csv"]);
	}

	// ==== command anans clus ====
	#[test]
	#[timeout(30000)]
	pub fn anans_clus_cli_0() {
		assert_cli_reads_inputs(&["anans", "clus"], &["./testfiles/a-b-double.xes", "1"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn anans_clus_cli_1() {
		assert_cli_reads_inputs(&["anans", "clus"], &["./testfiles/ab-acd-abbb-2.slang", "1"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn anans_clus_cli_2() {
		assert_cli_reads_inputs(&["anans", "clus"], &["./testfiles/carrasco.slang", "1"]);
	}

	// ==== command anans et ====
	#[test]
	#[timeout(30000)]
	pub fn anans_et_cli_0() {
		assert_cli_reads_inputs(&["anans", "et"], &["./testfiles/a-b-flower.ptree"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn anans_et_cli_1() {
		assert_cli_reads_inputs(&["anans", "et"], &["./testfiles/aa.ptree"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn anans_et_cli_2() {
		assert_cli_reads_inputs(&["anans", "et"], &["./testfiles/empty.dfa"]);
	}

	// ==== command anans exs ====
	#[test]
	#[timeout(30000)]
	pub fn anans_exs_cli_0() {
		assert_cli_reads_inputs(&["anans", "exs"], &["./testfiles/a-b-double.xes", "./testfiles/a-aa-bb.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn anans_exs_cli_1() {
		assert_cli_reads_inputs(&["anans", "exs"], &["./testfiles/a-b_multiple_separators.csv", "./testfiles/a-aa-bb.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn anans_exs_cli_2() {
		assert_cli_reads_inputs(&["anans", "exs"], &["./testfiles/fig_a.xes", "./testfiles/a-aa-bb.slpn"]);
	}

	// ==== command anans inft ====
	#[test]
	#[timeout(30000)]
	pub fn anans_inft_cli_0() {
		assert_cli_reads_inputs(&["anans", "inft"], &["./testfiles/a-aa-bb.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn anans_inft_cli_1() {
		assert_cli_reads_inputs(&["anans", "inft"], &["./testfiles/or_a_b.powl"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn anans_inft_cli_2() {
		assert_cli_reads_inputs(&["anans", "inft"], &["./testfiles/empty.lang"]);
	}

	// ==== command anans med ====
	#[test]
	#[timeout(30000)]
	pub fn anans_med_cli_0() {
		assert_cli_reads_inputs(&["anans", "med"], &["./testfiles/a-b-double.xes", "1"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn anans_med_cli_1() {
		assert_cli_reads_inputs(&["anans", "med"], &["./testfiles/ab-acd-abbb-2.slang", "1"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn anans_med_cli_2() {
		assert_cli_reads_inputs(&["anans", "med"], &["./testfiles/carrasco.slang", "1"]);
	}

	// ==== command anans to ====
	#[test]
	#[timeout(30000)]
	pub fn anans_to_cli_0() {
		assert_cli_reads_inputs(&["anans", "to"], &["./testfiles/a-b.exs"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn anans_to_cli_1() {
		assert_cli_reads_inputs(&["anans", "to"], &["./testfiles/a-b.xes"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn anans_to_cli_2() {
		assert_cli_reads_inputs(&["anans", "to"], &["./testfiles/empty.xes"]);
	}

	// ==== command asso att ====
	#[test]
	#[timeout(30000)]
	pub fn asso_att_cli_0() {
		assert_cli_reads_inputs(&["asso", "att"], &["./testfiles/a-b-double.xes", "some string", "10"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn asso_att_cli_1() {
		assert_cli_reads_inputs(&["asso", "att"], &["./testfiles/alergia.xes", "some string", "10"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn asso_att_cli_2() {
		assert_cli_reads_inputs(&["asso", "att"], &["./testfiles/fig_a.xes", "some string", "10"]);
	}

	// ==== command asso atts ====
	#[test]
	#[timeout(30000)]
	pub fn asso_atts_cli_0() {
		assert_cli_reads_inputs(&["asso", "atts"], &["./testfiles/a-b-double.xes", "10"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn asso_atts_cli_1() {
		assert_cli_reads_inputs(&["asso", "atts"], &["./testfiles/alergia.xes", "10"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn asso_atts_cli_2() {
		assert_cli_reads_inputs(&["asso", "atts"], &["./testfiles/fig_a.xes", "10"]);
	}

	// ==== command conf cssc ====
	#[test]
	#[timeout(30000)]
	pub fn conf_cssc_cli_0() {
		assert_cli_reads_inputs(&["conf", "cssc"], &["./testfiles/a-b-double.xes", "./testfiles/a-aa-bb.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conf_cssc_cli_1() {
		assert_cli_reads_inputs(&["conf", "cssc"], &["./testfiles/ab-acd-abbb-2.slang", "./testfiles/aa-ab-ba_uni.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conf_cssc_cli_2() {
		assert_cli_reads_inputs(&["conf", "cssc"], &["./testfiles/carrasco.slang", "./testfiles/carrasco.slang"]);
	}

	// ==== command conf cssc-sample ====
	#[test]
	#[timeout(30000)]
	pub fn conf_cssc_sample_cli_0() {
		assert_cli_reads_inputs(&["conf", "cssc-sample"], &["./testfiles/a-b-double.xes", "./testfiles/a-b-double.xes", "1"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conf_cssc_sample_cli_1() {
		assert_cli_reads_inputs(&["conf", "cssc-sample"], &["./testfiles/simple_log_markovian_abstraction.xes", "./testfiles/a-b-double.xes", "1"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conf_cssc_sample_cli_2() {
		assert_cli_reads_inputs(&["conf", "cssc-sample"], &["./testfiles/all_operators.sptree", "./testfiles/a-b-double.xes", "1"]);
	}

	// ==== command conf emsc ====
	#[test]
	#[timeout(30000)]
	pub fn conf_emsc_cli_0() {
		assert_cli_reads_inputs(&["conf", "emsc"], &["./testfiles/flower.sbpmn.spolang", "./testfiles/flower.sbpmn.spolang"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conf_emsc_cli_1() {
		assert_cli_reads_inputs(&["conf", "emsc"], &["./testfiles/ab-acd-abbb-1.slang", "./testfiles/flower.sbpmn.spolang"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conf_emsc_cli_2() {
		assert_cli_reads_inputs(&["conf", "emsc"], &["./testfiles/carrasco.slang", "./testfiles/flower.sbpmn.spolang"]);
	}

	// ==== command conf emsc-sample ====
	#[test]
	#[timeout(30000)]
	pub fn conf_emsc_sample_cli_0() {
		assert_cli_reads_inputs(&["conf", "emsc-sample"], &["./testfiles/a-b-double.xes", "./testfiles/a-b-double.xes", "1"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conf_emsc_sample_cli_1() {
		assert_cli_reads_inputs(&["conf", "emsc-sample"], &["./testfiles/simple_log_markovian_abstraction.xes", "./testfiles/a-b-double.xes", "1"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conf_emsc_sample_cli_2() {
		assert_cli_reads_inputs(&["conf", "emsc-sample"], &["./testfiles/all_operators.sptree", "./testfiles/a-b-double.xes", "1"]);
	}

	// ==== command conf er ====
	#[test]
	#[timeout(30000)]
	pub fn conf_er_cli_0() {
		assert_cli_reads_inputs(&["conf", "er"], &["./testfiles/a-b-double.xes", "./testfiles/a-aa-bb.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conf_er_cli_1() {
		assert_cli_reads_inputs(&["conf", "er"], &["./testfiles/ab-acd-abbb-2.slang", "./testfiles/aa-ab-ba_uni.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conf_er_cli_2() {
		assert_cli_reads_inputs(&["conf", "er"], &["./testfiles/carrasco.slang", "./testfiles/carrasco.slang"]);
	}

	// ==== command conf gp ====
	#[test]
	#[timeout(30000)]
	pub fn conf_gp_cli_0() {
		assert_cli_reads_inputs(&["conf", "gp"], &["./testfiles/a-b-double.xes", "./testfiles/a-b-double.xes", "0"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conf_gp_cli_1() {
		assert_cli_reads_inputs(&["conf", "gp"], &["./testfiles/ab-acd-abbb-2.slang", "./testfiles/ab-acd-abbb-2.slang", "0"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conf_gp_cli_2() {
		assert_cli_reads_inputs(&["conf", "gp"], &["./testfiles/carrasco.slang", "./testfiles/carrasco.slang", "0"]);
	}

	// ==== command conf gr ====
	#[test]
	#[timeout(30000)]
	pub fn conf_gr_cli_0() {
		assert_cli_reads_inputs(&["conf", "gr"], &["./testfiles/a-b-double.xes", "./testfiles/a-b-double.xes", "0"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conf_gr_cli_1() {
		assert_cli_reads_inputs(&["conf", "gr"], &["./testfiles/ab-acd-abbb-2.slang", "./testfiles/ab-acd-abbb-2.slang", "0"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conf_gr_cli_2() {
		assert_cli_reads_inputs(&["conf", "gr"], &["./testfiles/carrasco.slang", "./testfiles/carrasco.slang", "0"]);
	}

	// ==== command conf hsc ====
	#[test]
	#[timeout(30000)]
	pub fn conf_hsc_cli_0() {
		assert_cli_reads_inputs(&["conf", "hsc"], &["./testfiles/a-b-double.xes", "./testfiles/a-aa-bb.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conf_hsc_cli_1() {
		assert_cli_reads_inputs(&["conf", "hsc"], &["./testfiles/ab-acd-abbb-2.slang", "./testfiles/aa-ab-ba_uni.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conf_hsc_cli_2() {
		assert_cli_reads_inputs(&["conf", "hsc"], &["./testfiles/carrasco.slang", "./testfiles/carrasco.slang"]);
	}

	// ==== command conf hsc-sample ====
	#[test]
	#[timeout(30000)]
	pub fn conf_hsc_sample_cli_0() {
		assert_cli_reads_inputs(&["conf", "hsc-sample"], &["./testfiles/a-b-double.xes", "./testfiles/a-b-double.xes", "1"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conf_hsc_sample_cli_1() {
		assert_cli_reads_inputs(&["conf", "hsc-sample"], &["./testfiles/simple_log_markovian_abstraction.xes", "./testfiles/a-b-double.xes", "1"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conf_hsc_sample_cli_2() {
		assert_cli_reads_inputs(&["conf", "hsc-sample"], &["./testfiles/all_operators.sptree", "./testfiles/a-b-double.xes", "1"]);
	}

	// ==== command conf jssc ====
	#[test]
	#[timeout(30000)]
	pub fn conf_jssc_cli_0() {
		assert_cli_reads_inputs(&["conf", "jssc"], &["./testfiles/a-b-double.xes", "./testfiles/a-b-double.xes"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conf_jssc_cli_1() {
		assert_cli_reads_inputs(&["conf", "jssc"], &["./testfiles/ab-acd-abbb-2.slang", "./testfiles/simple_log_markovian_abstraction.xes"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conf_jssc_cli_2() {
		assert_cli_reads_inputs(&["conf", "jssc"], &["./testfiles/carrasco.slang", "./testfiles/all_operators.sptree"]);
	}

	// ==== command conf jssc-sample ====
	#[test]
	#[timeout(30000)]
	pub fn conf_jssc_sample_cli_0() {
		assert_cli_reads_inputs(&["conf", "jssc-sample"], &["./testfiles/a-b-double.xes", "./testfiles/a-b-double.xes", "1"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conf_jssc_sample_cli_1() {
		assert_cli_reads_inputs(&["conf", "jssc-sample"], &["./testfiles/simple_log_markovian_abstraction.xes", "./testfiles/a-b-double.xes", "1"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conf_jssc_sample_cli_2() {
		assert_cli_reads_inputs(&["conf", "jssc-sample"], &["./testfiles/all_operators.sptree", "./testfiles/a-b-double.xes", "1"]);
	}

	// ==== command conf ma ====
	#[test]
	#[timeout(30000)]
	pub fn conf_ma_cli_0() {
		assert_cli_reads_inputs(&["conf", "ma"], &["./testfiles/a-aa-bb.slpn", "./testfiles/a-aa-bb.slpn", "1", "cssc"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conf_ma_cli_1() {
		assert_cli_reads_inputs(&["conf", "ma"], &["./testfiles/aa-ab-ba.snfa", "./testfiles/a-aa-bb.slpn", "1", "cssc"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conf_ma_cli_2() {
		assert_cli_reads_inputs(&["conf", "ma"], &["./testfiles/svn60.xes", "./testfiles/a-aa-bb.slpn", "1", "cssc"]);
	}

	// ==== command conf uemsc ====
	#[test]
	#[timeout(30000)]
	pub fn conf_uemsc_cli_0() {
		assert_cli_reads_inputs(&["conf", "uemsc"], &["./testfiles/a-b-double.xes", "./testfiles/a-aa-bb.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conf_uemsc_cli_1() {
		assert_cli_reads_inputs(&["conf", "uemsc"], &["./testfiles/ab-acd-abbb-2.slang", "./testfiles/aa-ab-ba_uni.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conf_uemsc_cli_2() {
		assert_cli_reads_inputs(&["conf", "uemsc"], &["./testfiles/carrasco.slang", "./testfiles/carrasco.slang"]);
	}

	// ==== command conf uemsc-sample ====
	#[test]
	#[timeout(30000)]
	pub fn conf_uemsc_sample_cli_0() {
		assert_cli_reads_inputs(&["conf", "uemsc-sample"], &["./testfiles/a-b-double.xes", "./testfiles/a-b-double.xes", "1"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conf_uemsc_sample_cli_1() {
		assert_cli_reads_inputs(&["conf", "uemsc-sample"], &["./testfiles/simple_log_markovian_abstraction.xes", "./testfiles/a-b-double.xes", "1"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conf_uemsc_sample_cli_2() {
		assert_cli_reads_inputs(&["conf", "uemsc-sample"], &["./testfiles/all_operators.sptree", "./testfiles/a-b-double.xes", "1"]);
	}

	// ==== command confns ali ====
	#[test]
	#[timeout(30000)]
	pub fn confns_ali_cli_0() {
		assert_cli_reads_inputs(&["confns", "ali"], &["./testfiles/a-b-double.xes", "./testfiles/a-b-flower.ptree", "auto"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn confns_ali_cli_1() {
		assert_cli_reads_inputs(&["confns", "ali"], &["./testfiles/ab-acd-abbb-2.slang", "./testfiles/aa-ab-ba.sdfa", "auto"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn confns_ali_cli_2() {
		assert_cli_reads_inputs(&["confns", "ali"], &["./testfiles/carrasco.slang", "./testfiles/empty.dfm", "auto"]);
	}

	// ==== command confns eep ====
	#[test]
	#[timeout(30000)]
	pub fn confns_eep_cli_0() {
		assert_cli_reads_inputs(&["confns", "eep"], &["./testfiles/aa-ab-ba.sali", "./testfiles/a-aa-bb.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn confns_eep_cli_1() {
		assert_cli_reads_inputs(&["confns", "eep"], &["./testfiles/ab-acd-abbb-1.slang", "./testfiles/empty.ptree"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn confns_eep_cli_2() {
		assert_cli_reads_inputs(&["confns", "eep"], &["./testfiles/carrasco.slang", "./testfiles/aa-ab-ba_unreachable_final_state.dfa"]);
	}

	// ==== command confns fitt ====
	#[test]
	#[timeout(30000)]
	pub fn confns_fitt_cli_0() {
		assert_cli_reads_inputs(&["confns", "fitt"], &["./testfiles/aa-ab-ba.sali"]);
	}

	// ==== command confns setali ====
	#[test]
	#[timeout(30000)]
	pub fn confns_setali_cli_0() {
		assert_cli_reads_inputs(&["confns", "setali"], &["./testfiles/a-b-double.xes", "./testfiles/a-aa-bb.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn confns_setali_cli_1() {
		assert_cli_reads_inputs(&["confns", "setali"], &["./testfiles/ab-acd-abbb-2.slang", "./testfiles/a-aa-bb.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn confns_setali_cli_2() {
		assert_cli_reads_inputs(&["confns", "setali"], &["./testfiles/carrasco.slang", "./testfiles/a-aa-bb.slpn"]);
	}

	// ==== command confns tfit ====
	#[test]
	#[timeout(30000)]
	pub fn confns_tfit_cli_0() {
		assert_cli_reads_inputs(&["confns", "tfit"], &["./testfiles/aa-ab-ba.sali"]);
	}

	// ==== command conv bpmn ====
	#[test]
	#[timeout(30000)]
	pub fn conv_bpmn_cli_0() {
		assert_cli_reads_inputs(&["conv", "bpmn"], &["./testfiles/a-aa-bb.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conv_bpmn_cli_1() {
		assert_cli_reads_inputs(&["conv", "bpmn"], &["./testfiles/aa-ab-ba.sdfm"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conv_bpmn_cli_2() {
		assert_cli_reads_inputs(&["conv", "bpmn"], &["./testfiles/fig_c.sdfa"]);
	}

	// ==== command conv lang ====
	#[test]
	#[timeout(30000)]
	pub fn conv_lang_cli_0() {
		assert_cli_reads_inputs(&["conv", "lang"], &["./testfiles/a-b-double.xes"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conv_lang_cli_1() {
		assert_cli_reads_inputs(&["conv", "lang"], &["./testfiles/aa-ab-ba.lang"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conv_lang_cli_2() {
		assert_cli_reads_inputs(&["conv", "lang"], &["./testfiles/empty.lang"]);
	}

	// ==== command conv log ====
	#[test]
	#[timeout(30000)]
	pub fn conv_log_cli_0() {
		assert_cli_reads_inputs(&["conv", "log"], &["./testfiles/a-b-double.xes"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conv_log_cli_1() {
		assert_cli_reads_inputs(&["conv", "log"], &["./testfiles/a-b_multiple_separators.csv"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conv_log_cli_2() {
		assert_cli_reads_inputs(&["conv", "log"], &["./testfiles/fig_a.xes"]);
	}

	// ==== command conv lpn ====
	#[test]
	#[timeout(30000)]
	pub fn conv_lpn_cli_0() {
		assert_cli_reads_inputs(&["conv", "lpn"], &["./testfiles/a-aa-bb.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conv_lpn_cli_1() {
		assert_cli_reads_inputs(&["conv", "lpn"], &["./testfiles/aa-ab-ba.slang.dfm"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conv_lpn_cli_2() {
		assert_cli_reads_inputs(&["conv", "lpn"], &["./testfiles/empty.pnml"]);
	}

	// ==== command conv slang ====
	#[test]
	#[timeout(30000)]
	pub fn conv_slang_cli_0() {
		assert_cli_reads_inputs(&["conv", "slang"], &["./testfiles/a-b-double.xes"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conv_slang_cli_1() {
		assert_cli_reads_inputs(&["conv", "slang"], &["./testfiles/ab-acd-abbb-2.slang"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conv_slang_cli_2() {
		assert_cli_reads_inputs(&["conv", "slang"], &["./testfiles/carrasco.slang"]);
	}

	// ==== command conv sdfa ====
	#[test]
	#[timeout(30000)]
	pub fn conv_sdfa_cli_0() {
		assert_cli_reads_inputs(&["conv", "sdfa"], &["./testfiles/a-b-double.xes"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conv_sdfa_cli_1() {
		assert_cli_reads_inputs(&["conv", "sdfa"], &["./testfiles/ab-acd-abbb-2.slang"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conv_sdfa_cli_2() {
		assert_cli_reads_inputs(&["conv", "sdfa"], &["./testfiles/carrasco.slang"]);
	}

	// ==== command conv sdfm ====
	#[test]
	#[timeout(30000)]
	pub fn conv_sdfm_cli_0() {
		assert_cli_reads_inputs(&["conv", "sdfm"], &["./testfiles/aa-ab-ba.dfg"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conv_sdfm_cli_1() {
		assert_cli_reads_inputs(&["conv", "sdfm"], &["./testfiles/aa-ab-ba.sdfm"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conv_sdfm_cli_2() {
		assert_cli_reads_inputs(&["conv", "sdfm"], &["./testfiles/bpic12-a.xes.gz-dfg.dfg"]);
	}

	// ==== command conv slpn ====
	#[test]
	#[timeout(30000)]
	pub fn conv_slpn_cli_0() {
		assert_cli_reads_inputs(&["conv", "slpn"], &["./testfiles/a-aa-bb.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conv_slpn_cli_1() {
		assert_cli_reads_inputs(&["conv", "slpn"], &["./testfiles/aa-ab-ba_ali.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conv_slpn_cli_2() {
		assert_cli_reads_inputs(&["conv", "slpn"], &["./testfiles/bpic12-a.xes.gz-dfg.sdfm"]);
	}

	// ==== command conv snfa ====
	#[test]
	#[timeout(30000)]
	pub fn conv_snfa_cli_0() {
		assert_cli_reads_inputs(&["conv", "snfa"], &["./testfiles/a-aa-bb.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conv_snfa_cli_1() {
		assert_cli_reads_inputs(&["conv", "snfa"], &["./testfiles/a-b-double.xes"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn conv_snfa_cli_2() {
		assert_cli_reads_inputs(&["conv", "snfa"], &["./testfiles/ba.slang"]);
	}

	// ==== command disc al ====
	#[test]
	#[timeout(30000)]
	pub fn disc_al_cli_0() {
		assert_cli_reads_inputs(&["disc", "al"], &["./testfiles/a-b-double.xes", "1/20"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_al_cli_1() {
		assert_cli_reads_inputs(&["disc", "al"], &["./testfiles/a-b_multiple_separators.csv", "1/20"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_al_cli_2() {
		assert_cli_reads_inputs(&["disc", "al"], &["./testfiles/fig_a.xes", "1/20"]);
	}

	// ==== command disc ali bpmn ====
	#[test]
	#[timeout(30000)]
	pub fn disc_ali_bpmn_cli_0() {
		assert_cli_reads_inputs(&["disc", "ali", "bpmn"], &["./testfiles/aa-ab-ba.sali", "./testfiles/a-aa-bb.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_ali_bpmn_cli_1() {
		assert_cli_reads_inputs(&["disc", "ali", "bpmn"], &["./testfiles/ab-acd-abbb-1.slang", "./testfiles/fig_c.sdfa"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_ali_bpmn_cli_2() {
		assert_cli_reads_inputs(&["disc", "ali", "bpmn"], &["./testfiles/carrasco.slang", "./testfiles/aa-ab-ba.sdfm"]);
	}

	// ==== command disc ali dfg ====
	#[test]
	#[timeout(30000)]
	pub fn disc_ali_dfg_cli_0() {
		assert_cli_reads_inputs(&["disc", "ali", "dfg"], &["./testfiles/aa-ab-ba.sali", "./testfiles/aa-ab-ba.dfg"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_ali_dfg_cli_1() {
		assert_cli_reads_inputs(&["disc", "ali", "dfg"], &["./testfiles/ab-acd-abbb-1.slang", "./testfiles/bpic12-a.xes.gz-dfg.dfg"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_ali_dfg_cli_2() {
		assert_cli_reads_inputs(&["disc", "ali", "dfg"], &["./testfiles/carrasco.slang", "./testfiles/aa-ab-ba.dfg"]);
	}

	// ==== command disc ali lpn ====
	#[test]
	#[timeout(30000)]
	pub fn disc_ali_lpn_cli_0() {
		assert_cli_reads_inputs(&["disc", "ali", "lpn"], &["./testfiles/aa-ab-ba.sali", "./testfiles/a-aa-bb.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_ali_lpn_cli_1() {
		assert_cli_reads_inputs(&["disc", "ali", "lpn"], &["./testfiles/ab-acd-abbb-1.slang", "./testfiles/empty.pnml"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_ali_lpn_cli_2() {
		assert_cli_reads_inputs(&["disc", "ali", "lpn"], &["./testfiles/carrasco.slang", "./testfiles/aa-ab-ba.slang.dfm"]);
	}

	// ==== command disc ali tree ====
	#[test]
	#[timeout(30000)]
	pub fn disc_ali_tree_cli_0() {
		assert_cli_reads_inputs(&["disc", "ali", "tree"], &["./testfiles/aa-ab-ba.sali", "./testfiles/a-b-flower.ptree"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_ali_tree_cli_1() {
		assert_cli_reads_inputs(&["disc", "ali", "tree"], &["./testfiles/ab-acd-abbb-1.slang", "./testfiles/seq(a-xor(b-c))-uniform.sptree"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_ali_tree_cli_2() {
		assert_cli_reads_inputs(&["disc", "ali", "tree"], &["./testfiles/carrasco.slang", "./testfiles/all_operators.ptree"]);
	}

	// ==== command disc cibdo ====
	#[test]
	#[timeout(30000)]
	pub fn disc_cibdo_cli_0() {
		assert_cli_reads_inputs(&["disc", "cibdo"], &["./testfiles/a-b-double.xes", "./testfiles/a-aa-bb.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_cibdo_cli_1() {
		assert_cli_reads_inputs(&["disc", "cibdo"], &["./testfiles/ab-acd-abbb-2.slang", "./testfiles/aa-ab-ba.slang.dfm"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_cibdo_cli_2() {
		assert_cli_reads_inputs(&["disc", "cibdo"], &["./testfiles/carrasco.slang", "./testfiles/empty.pnml"]);
	}

	// ==== command disc dfg ====
	#[test]
	#[timeout(30000)]
	pub fn disc_dfg_cli_0() {
		assert_cli_reads_inputs(&["disc", "dfg"], &["./testfiles/a-b-double.xes", "1"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_dfg_cli_1() {
		assert_cli_reads_inputs(&["disc", "dfg"], &["./testfiles/a-b.csv", "1"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_dfg_cli_2() {
		assert_cli_reads_inputs(&["disc", "dfg"], &["./testfiles/ba.slang", "1"]);
	}

	// ==== command disc occ bpmn ====
	#[test]
	#[timeout(30000)]
	pub fn disc_occ_bpmn_cli_0() {
		assert_cli_reads_inputs(&["disc", "occ", "bpmn"], &["./testfiles/a-b-double.xes", "./testfiles/a-aa-bb.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_occ_bpmn_cli_1() {
		assert_cli_reads_inputs(&["disc", "occ", "bpmn"], &["./testfiles/ab-acd-abbb-2.slang", "./testfiles/aa-ab-ba.sdfm"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_occ_bpmn_cli_2() {
		assert_cli_reads_inputs(&["disc", "occ", "bpmn"], &["./testfiles/carrasco.slang", "./testfiles/fig_c.sdfa"]);
	}

	// ==== command disc occ lpn ====
	#[test]
	#[timeout(30000)]
	pub fn disc_occ_lpn_cli_0() {
		assert_cli_reads_inputs(&["disc", "occ", "lpn"], &["./testfiles/a-b-double.xes", "./testfiles/a-aa-bb.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_occ_lpn_cli_1() {
		assert_cli_reads_inputs(&["disc", "occ", "lpn"], &["./testfiles/ab-acd-abbb-2.slang", "./testfiles/aa-ab-ba.slang.dfm"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_occ_lpn_cli_2() {
		assert_cli_reads_inputs(&["disc", "occ", "lpn"], &["./testfiles/carrasco.slang", "./testfiles/empty.pnml"]);
	}

	// ==== command disc occ tree ====
	#[test]
	#[timeout(30000)]
	pub fn disc_occ_tree_cli_0() {
		assert_cli_reads_inputs(&["disc", "occ", "tree"], &["./testfiles/a-b-double.xes", "./testfiles/a-b-flower.ptree"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_occ_tree_cli_1() {
		assert_cli_reads_inputs(&["disc", "occ", "tree"], &["./testfiles/ab-acd-abbb-2.slang", "./testfiles/all_operators.ptree"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_occ_tree_cli_2() {
		assert_cli_reads_inputs(&["disc", "occ", "tree"], &["./testfiles/carrasco.slang", "./testfiles/seq(a-xor(b-c))-uniform.sptree"]);
	}

	// ==== command disc rnd bpmn ====
	#[test]
	#[timeout(30000)]
	pub fn disc_rnd_bpmn_cli_0() {
		assert_cli_reads_inputs(&["disc", "rnd", "bpmn"], &["./testfiles/a-aa-bb.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_rnd_bpmn_cli_1() {
		assert_cli_reads_inputs(&["disc", "rnd", "bpmn"], &["./testfiles/aa-ab-ba.sdfm"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_rnd_bpmn_cli_2() {
		assert_cli_reads_inputs(&["disc", "rnd", "bpmn"], &["./testfiles/fig_c.sdfa"]);
	}

	// ==== command disc rnd lpn ====
	#[test]
	#[timeout(30000)]
	pub fn disc_rnd_lpn_cli_0() {
		assert_cli_reads_inputs(&["disc", "rnd", "lpn"], &["./testfiles/a-aa-bb.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_rnd_lpn_cli_1() {
		assert_cli_reads_inputs(&["disc", "rnd", "lpn"], &["./testfiles/aa-ab-ba.slang.dfm"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_rnd_lpn_cli_2() {
		assert_cli_reads_inputs(&["disc", "rnd", "lpn"], &["./testfiles/empty.pnml"]);
	}

	// ==== command disc rnd tree ====
	#[test]
	#[timeout(30000)]
	pub fn disc_rnd_tree_cli_0() {
		assert_cli_reads_inputs(&["disc", "rnd", "tree"], &["./testfiles/a-b-flower.ptree"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_rnd_tree_cli_1() {
		assert_cli_reads_inputs(&["disc", "rnd", "tree"], &["./testfiles/all_operators.ptree"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_rnd_tree_cli_2() {
		assert_cli_reads_inputs(&["disc", "rnd", "tree"], &["./testfiles/seq(a-xor(b-c))-uniform.sptree"]);
	}

	// ==== command disc uni bpmn ====
	#[test]
	#[timeout(30000)]
	pub fn disc_uni_bpmn_cli_0() {
		assert_cli_reads_inputs(&["disc", "uni", "bpmn"], &["./testfiles/a-aa-bb.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_uni_bpmn_cli_1() {
		assert_cli_reads_inputs(&["disc", "uni", "bpmn"], &["./testfiles/aa-ab-ba.sdfm"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_uni_bpmn_cli_2() {
		assert_cli_reads_inputs(&["disc", "uni", "bpmn"], &["./testfiles/fig_c.sdfa"]);
	}

	// ==== command disc uni lpn ====
	#[test]
	#[timeout(30000)]
	pub fn disc_uni_lpn_cli_0() {
		assert_cli_reads_inputs(&["disc", "uni", "lpn"], &["./testfiles/a-aa-bb.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_uni_lpn_cli_1() {
		assert_cli_reads_inputs(&["disc", "uni", "lpn"], &["./testfiles/aa-ab-ba.slang.dfm"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_uni_lpn_cli_2() {
		assert_cli_reads_inputs(&["disc", "uni", "lpn"], &["./testfiles/empty.pnml"]);
	}

	// ==== command disc uni tree ====
	#[test]
	#[timeout(30000)]
	pub fn disc_uni_tree_cli_0() {
		assert_cli_reads_inputs(&["disc", "uni", "tree"], &["./testfiles/a-b-flower.ptree"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_uni_tree_cli_1() {
		assert_cli_reads_inputs(&["disc", "uni", "tree"], &["./testfiles/all_operators.ptree"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn disc_uni_tree_cli_2() {
		assert_cli_reads_inputs(&["disc", "uni", "tree"], &["./testfiles/seq(a-xor(b-c))-uniform.sptree"]);
	}

	// ==== command dins flw dfa ====
	#[test]
	#[timeout(30000)]
	pub fn dins_flw_dfa_cli_0() {
		assert_cli_reads_inputs(&["dins", "flw", "dfa"], &["./testfiles/a-aa-bb.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn dins_flw_dfa_cli_1() {
		assert_cli_reads_inputs(&["dins", "flw", "dfa"], &["./testfiles/aa-ab-ba_occ.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn dins_flw_dfa_cli_2() {
		assert_cli_reads_inputs(&["dins", "flw", "dfa"], &["./testfiles/empty.ptree"]);
	}

	// ==== command dins flw ptree ====
	#[test]
	#[timeout(30000)]
	pub fn dins_flw_ptree_cli_0() {
		assert_cli_reads_inputs(&["dins", "flw", "ptree"], &["./testfiles/a-aa-bb.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn dins_flw_ptree_cli_1() {
		assert_cli_reads_inputs(&["dins", "flw", "ptree"], &["./testfiles/aa-ab-ba_occ.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn dins_flw_ptree_cli_2() {
		assert_cli_reads_inputs(&["dins", "flw", "ptree"], &["./testfiles/empty.ptree"]);
	}

	// ==== command dins pfxt dfa ====
	#[test]
	#[timeout(30000)]
	pub fn dins_pfxt_dfa_cli_0() {
		assert_cli_reads_inputs(&["dins", "pfxt", "dfa"], &["./testfiles/a-b-double.xes"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn dins_pfxt_dfa_cli_1() {
		assert_cli_reads_inputs(&["dins", "pfxt", "dfa"], &["./testfiles/ab-acd-abbb-2.slang"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn dins_pfxt_dfa_cli_2() {
		assert_cli_reads_inputs(&["dins", "pfxt", "dfa"], &["./testfiles/carrasco.slang"]);
	}

	// ==== command dins pfxt ptree ====
	#[test]
	#[timeout(30000)]
	pub fn dins_pfxt_ptree_cli_0() {
		assert_cli_reads_inputs(&["dins", "pfxt", "ptree"], &["./testfiles/a-b-double.xes"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn dins_pfxt_ptree_cli_1() {
		assert_cli_reads_inputs(&["dins", "pfxt", "ptree"], &["./testfiles/ab-acd-abbb-2.slang"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn dins_pfxt_ptree_cli_2() {
		assert_cli_reads_inputs(&["dins", "pfxt", "ptree"], &["./testfiles/carrasco.slang"]);
	}

	// ==== command dins tm ====
	#[test]
	#[timeout(30000)]
	pub fn dins_tm_cli_0() {
		assert_cli_reads_inputs(&["dins", "tm"], &["./testfiles/a-b-double.xes"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn dins_tm_cli_1() {
		assert_cli_reads_inputs(&["dins", "tm"], &["./testfiles/ab-acd-abbb-2.slang"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn dins_tm_cli_2() {
		assert_cli_reads_inputs(&["dins", "tm"], &["./testfiles/carrasco.slang"]);
	}

	// ==== command dins im ====
	#[test]
	#[timeout(30000)]
	pub fn dins_im_cli_0() {
		assert_cli_reads_inputs(&["dins", "im"], &["./testfiles/a-b-double.xes"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn dins_im_cli_1() {
		assert_cli_reads_inputs(&["dins", "im"], &["./testfiles/ab-acd-abbb-2.slang"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn dins_im_cli_2() {
		assert_cli_reads_inputs(&["dins", "im"], &["./testfiles/carrasco.slang"]);
	}

	// ==== command dins imf ====
	#[test]
	#[timeout(30000)]
	pub fn dins_imf_cli_0() {
		assert_cli_reads_inputs(&["dins", "imf"], &["./testfiles/a-b-double.xes", "1/5"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn dins_imf_cli_1() {
		assert_cli_reads_inputs(&["dins", "imf"], &["./testfiles/ab-acd-abbb-2.slang", "1/5"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn dins_imf_cli_2() {
		assert_cli_reads_inputs(&["dins", "imf"], &["./testfiles/carrasco.slang", "1/5"]);
	}

	// ==== command dins ipa ====
	#[test]
	#[timeout(30000)]
	pub fn dins_ipa_cli_0() {
		assert_cli_reads_inputs(&["dins", "ipa"], &["./testfiles/a-b-double.xes"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn dins_ipa_cli_1() {
		assert_cli_reads_inputs(&["dins", "ipa"], &["./testfiles/ab-acd-abbb-2.slang"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn dins_ipa_cli_2() {
		assert_cli_reads_inputs(&["dins", "ipa"], &["./testfiles/carrasco.slang"]);
	}

	// ==== command dins sm ====
	#[test]
	#[timeout(30000)]
	pub fn dins_sm_cli_0() {
		assert_cli_reads_inputs(&["dins", "sm"], &["./testfiles/a-b-double.xes", "1/10", "2/5"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn dins_sm_cli_1() {
		assert_cli_reads_inputs(&["dins", "sm"], &["./testfiles/ab-acd-abbb-2.slang", "1/10", "2/5"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn dins_sm_cli_2() {
		assert_cli_reads_inputs(&["dins", "sm"], &["./testfiles/carrasco.slang", "1/10", "2/5"]);
	}

	// ==== command fil lang tr empty ====
	#[test]
	#[timeout(30000)]
	pub fn fil_lang_tr_empty_cli_0() {
		assert_cli_reads_inputs(&["fil", "lang", "tr", "empty"], &["./testfiles/a-b-double.xes"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn fil_lang_tr_empty_cli_1() {
		assert_cli_reads_inputs(&["fil", "lang", "tr", "empty"], &["./testfiles/ab-acd-abbb-2.slang"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn fil_lang_tr_empty_cli_2() {
		assert_cli_reads_inputs(&["fil", "lang", "tr", "empty"], &["./testfiles/carrasco.slang"]);
	}

	// ==== command fil lang tr len ====
	#[test]
	#[timeout(30000)]
	pub fn fil_lang_tr_len_cli_0() {
		assert_cli_reads_inputs(&["fil", "lang", "tr", "len"], &["./testfiles/a-b-double.xes", "<", "0"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn fil_lang_tr_len_cli_1() {
		assert_cli_reads_inputs(&["fil", "lang", "tr", "len"], &["./testfiles/ab-acd-abbb-2.slang", "<", "0"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn fil_lang_tr_len_cli_2() {
		assert_cli_reads_inputs(&["fil", "lang", "tr", "len"], &["./testfiles/carrasco.slang", "<", "0"]);
	}

	// ==== command fil lang tr event act ====
	#[test]
	#[timeout(30000)]
	pub fn fil_lang_tr_event_act_cli_0() {
		assert_cli_reads_inputs(&["fil", "lang", "tr", "event", "act"], &["./testfiles/a-b-double.xes", "any", "some string"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn fil_lang_tr_event_act_cli_1() {
		assert_cli_reads_inputs(&["fil", "lang", "tr", "event", "act"], &["./testfiles/ab-acd-abbb-2.slang", "any", "some string"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn fil_lang_tr_event_act_cli_2() {
		assert_cli_reads_inputs(&["fil", "lang", "tr", "event", "act"], &["./testfiles/carrasco.slang", "any", "some string"]);
	}

	// ==== command fil log tr empty ====
	#[test]
	#[timeout(30000)]
	pub fn fil_log_tr_empty_cli_0() {
		assert_cli_reads_inputs(&["fil", "log", "tr", "empty"], &["./testfiles/a-b-double.xes"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn fil_log_tr_empty_cli_1() {
		assert_cli_reads_inputs(&["fil", "log", "tr", "empty"], &["./testfiles/a-b.xes.gz"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn fil_log_tr_empty_cli_2() {
		assert_cli_reads_inputs(&["fil", "log", "tr", "empty"], &["./testfiles/empty.xes"]);
	}

	// ==== command fil log tr len ====
	#[test]
	#[timeout(30000)]
	pub fn fil_log_tr_len_cli_0() {
		assert_cli_reads_inputs(&["fil", "log", "tr", "len"], &["./testfiles/a-b-double.xes", "<", "0"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn fil_log_tr_len_cli_1() {
		assert_cli_reads_inputs(&["fil", "log", "tr", "len"], &["./testfiles/a-b.xes.gz", "<", "0"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn fil_log_tr_len_cli_2() {
		assert_cli_reads_inputs(&["fil", "log", "tr", "len"], &["./testfiles/empty.xes", "<", "0"]);
	}

	// ==== command fil log tr event act ====
	#[test]
	#[timeout(30000)]
	pub fn fil_log_tr_event_act_cli_0() {
		assert_cli_reads_inputs(&["fil", "log", "tr", "event", "act"], &["./testfiles/a-b-double.xes", "any", "some string"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn fil_log_tr_event_act_cli_1() {
		assert_cli_reads_inputs(&["fil", "log", "tr", "event", "act"], &["./testfiles/a-b.xes.gz", "any", "some string"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn fil_log_tr_event_act_cli_2() {
		assert_cli_reads_inputs(&["fil", "log", "tr", "event", "act"], &["./testfiles/empty.xes", "any", "some string"]);
	}

	// ==== command fil slang tr empty ====
	#[test]
	#[timeout(30000)]
	pub fn fil_slang_tr_empty_cli_0() {
		assert_cli_reads_inputs(&["fil", "slang", "tr", "empty"], &["./testfiles/a-b-double.xes"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn fil_slang_tr_empty_cli_1() {
		assert_cli_reads_inputs(&["fil", "slang", "tr", "empty"], &["./testfiles/ab-acd-abbb-2.slang"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn fil_slang_tr_empty_cli_2() {
		assert_cli_reads_inputs(&["fil", "slang", "tr", "empty"], &["./testfiles/carrasco.slang"]);
	}

	// ==== command fil slang tr ll ====
	#[test]
	#[timeout(30000)]
	pub fn fil_slang_tr_ll_cli_0() {
		assert_cli_reads_inputs(&["fil", "slang", "tr", "ll"], &["./testfiles/a-b-double.xes", "0"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn fil_slang_tr_ll_cli_1() {
		assert_cli_reads_inputs(&["fil", "slang", "tr", "ll"], &["./testfiles/ab-acd-abbb-2.slang", "0"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn fil_slang_tr_ll_cli_2() {
		assert_cli_reads_inputs(&["fil", "slang", "tr", "ll"], &["./testfiles/carrasco.slang", "0"]);
	}

	// ==== command fil slang tr len ====
	#[test]
	#[timeout(30000)]
	pub fn fil_slang_tr_len_cli_0() {
		assert_cli_reads_inputs(&["fil", "slang", "tr", "len"], &["./testfiles/a-b-double.xes", "<", "0"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn fil_slang_tr_len_cli_1() {
		assert_cli_reads_inputs(&["fil", "slang", "tr", "len"], &["./testfiles/ab-acd-abbb-2.slang", "<", "0"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn fil_slang_tr_len_cli_2() {
		assert_cli_reads_inputs(&["fil", "slang", "tr", "len"], &["./testfiles/carrasco.slang", "<", "0"]);
	}

	// ==== command fil slang tr ml ====
	#[test]
	#[timeout(30000)]
	pub fn fil_slang_tr_ml_cli_0() {
		assert_cli_reads_inputs(&["fil", "slang", "tr", "ml"], &["./testfiles/a-b-double.xes", "0"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn fil_slang_tr_ml_cli_1() {
		assert_cli_reads_inputs(&["fil", "slang", "tr", "ml"], &["./testfiles/ab-acd-abbb-2.slang", "0"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn fil_slang_tr_ml_cli_2() {
		assert_cli_reads_inputs(&["fil", "slang", "tr", "ml"], &["./testfiles/carrasco.slang", "0"]);
	}

	// ==== command fil slang tr event act ====
	#[test]
	#[timeout(30000)]
	pub fn fil_slang_tr_event_act_cli_0() {
		assert_cli_reads_inputs(&["fil", "slang", "tr", "event", "act"], &["./testfiles/a-b-double.xes", "any", "some string"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn fil_slang_tr_event_act_cli_1() {
		assert_cli_reads_inputs(&["fil", "slang", "tr", "event", "act"], &["./testfiles/ab-acd-abbb-2.slang", "any", "some string"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn fil_slang_tr_event_act_cli_2() {
		assert_cli_reads_inputs(&["fil", "slang", "tr", "event", "act"], &["./testfiles/carrasco.slang", "any", "some string"]);
	}

	// ==== command info ====
	#[test]
	#[timeout(30000)]
	pub fn info_cli_0() {
		assert_cli_reads_inputs(&["info"], &["./testfiles/flower.bpmn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn info_cli_1() {
		assert_cli_reads_inputs(&["info"], &["./testfiles/a-b.slang"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn info_cli_2() {
		assert_cli_reads_inputs(&["info"], &["./testfiles/a-b-flower.ptree"]);
	}

	// ==== command prob lang ====
	#[test]
	#[timeout(30000)]
	pub fn prob_lang_cli_0() {
		assert_cli_reads_inputs(&["prob", "lang"], &["./testfiles/a-aa-bb.slpn", "./testfiles/a-b-double.xes"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn prob_lang_cli_1() {
		assert_cli_reads_inputs(&["prob", "lang"], &["./testfiles/aa-ab-ba_uni.slpn", "./testfiles/carrasco.slang"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn prob_lang_cli_2() {
		assert_cli_reads_inputs(&["prob", "lang"], &["./testfiles/carrasco.slang", "./testfiles/ab-acd-abbb-2.slang"]);
	}

	// ==== command prob trac ====
	#[test]
	#[timeout(30000)]
	pub fn prob_trac_cli_0() {
		assert_cli_reads_inputs(&["prob", "trac"], &["./testfiles/a-aa-bb.slpn", "a b"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn prob_trac_cli_1() {
		assert_cli_reads_inputs(&["prob", "trac"], &["./testfiles/aa-ab-ba_uni.slpn", "a b"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn prob_trac_cli_2() {
		assert_cli_reads_inputs(&["prob", "trac"], &["./testfiles/carrasco.slang", "a b"]);
	}

	// ==== command prob exptra ====
	#[test]
	#[timeout(30000)]
	pub fn prob_exptra_cli_0() {
		assert_cli_reads_inputs(&["prob", "exptra"], &["./testfiles/a-aa-bb.slpn", "0", "a b"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn prob_exptra_cli_1() {
		assert_cli_reads_inputs(&["prob", "exptra"], &["./testfiles/aa-ab-ba_uni.slpn", "0", "a b"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn prob_exptra_cli_2() {
		assert_cli_reads_inputs(&["prob", "exptra"], &["./testfiles/carrasco.slang", "0", "a b"]);
	}

	// ==== command red lpn ====
	#[test]
	#[timeout(30000)]
	pub fn red_lpn_cli_0() {
		assert_cli_reads_inputs(&["red", "lpn"], &["./testfiles/a-aa-bb.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn red_lpn_cli_1() {
		assert_cli_reads_inputs(&["red", "lpn"], &["./testfiles/aa-ab-ba.slang.dfm"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn red_lpn_cli_2() {
		assert_cli_reads_inputs(&["red", "lpn"], &["./testfiles/empty.pnml"]);
	}

	// ==== command red tau ====
	#[test]
	#[timeout(30000)]
	pub fn red_tau_cli_0() {
		assert_cli_reads_inputs(&["red", "tau"], &["./testfiles/a-b-double.xes"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn red_tau_cli_1() {
		assert_cli_reads_inputs(&["red", "tau"], &["./testfiles/ab-acd-abbb-2.slang"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn red_tau_cli_2() {
		assert_cli_reads_inputs(&["red", "tau"], &["./testfiles/carrasco.slang"]);
	}

	// ==== command red ptr ====
	#[test]
	#[timeout(30000)]
	pub fn red_ptr_cli_0() {
		assert_cli_reads_inputs(&["red", "ptr"], &["./testfiles/a-b-flower.ptree"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn red_ptr_cli_1() {
		assert_cli_reads_inputs(&["red", "ptr"], &["./testfiles/all_operators.ptree"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn red_ptr_cli_2() {
		assert_cli_reads_inputs(&["red", "ptr"], &["./testfiles/seq(a-xor(b-c))-uniform.sptree"]);
	}

	// ==== command sam folds ====
	#[test]
	#[timeout(30000)]
	pub fn sam_folds_cli_0() {
		assert_cli_reads_inputs(&["sam", "folds"], &["./testfiles/a-b-double.xes", "1", "0", "0"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn sam_folds_cli_1() {
		assert_cli_reads_inputs(&["sam", "folds"], &["./testfiles/a-b_multiple_separators.csv", "1", "0", "0"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn sam_folds_cli_2() {
		assert_cli_reads_inputs(&["sam", "folds"], &["./testfiles/fig_a.xes", "1", "0", "0"]);
	}

	// ==== command sam potr ====
	#[test]
	#[timeout(30000)]
	pub fn sam_potr_cli_0() {
		assert_cli_reads_inputs(&["sam", "potr"], &["./testfiles/flower.sbpmn", "1"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn sam_potr_cli_1() {
		assert_cli_reads_inputs(&["sam", "potr"], &["./testfiles/model.sbpmn", "1"]);
	}

	// ==== command sam tra ====
	#[test]
	#[timeout(30000)]
	pub fn sam_tra_cli_0() {
		assert_cli_reads_inputs(&["sam", "tra"], &["./testfiles/a-b-double.xes", "1"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn sam_tra_cli_1() {
		assert_cli_reads_inputs(&["sam", "tra"], &["./testfiles/simple_log_markovian_abstraction.xes", "1"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn sam_tra_cli_2() {
		assert_cli_reads_inputs(&["sam", "tra"], &["./testfiles/all_operators.sptree", "1"]);
	}

	// ==== command tst btst ====
	#[test]
	#[timeout(30000)]
	pub fn tst_btst_cli_0() {
		assert_cli_reads_inputs(&["tst", "btst"], &["./testfiles/a-b-double.xes", "./testfiles/a-b-double.xes", "10", "1/20"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn tst_btst_cli_1() {
		assert_cli_reads_inputs(&["tst", "btst"], &["./testfiles/ab-acd-abbb-2.slang", "./testfiles/ab-acd-abbb-2.slang", "10", "1/20"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn tst_btst_cli_2() {
		assert_cli_reads_inputs(&["tst", "btst"], &["./testfiles/carrasco.slang", "./testfiles/carrasco.slang", "10", "1/20"]);
	}

	// ==== command tst perm-l-m ====
	#[test]
	#[timeout(30000)]
	pub fn tst_perm_l_m_cli_0() {
		assert_cli_reads_inputs(&["tst", "perm-l-m"], &["./testfiles/a-b-double.xes", "./testfiles/a-aa-bb.slpn", "10", "1/20"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn tst_perm_l_m_cli_1() {
		assert_cli_reads_inputs(&["tst", "perm-l-m"], &["./testfiles/a-b_multiple_separators.csv", "./testfiles/a-aa-bb.slpn", "10", "1/20"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn tst_perm_l_m_cli_2() {
		assert_cli_reads_inputs(&["tst", "perm-l-m"], &["./testfiles/fig_a.xes", "./testfiles/a-aa-bb.slpn", "10", "1/20"]);
	}

	// ==== command tst lcat ====
	#[test]
	#[timeout(30000)]
	pub fn tst_lcat_cli_0() {
		assert_cli_reads_inputs(&["tst", "lcat"], &["./testfiles/a-b-double.xes", "some string", "10", "1/20"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn tst_lcat_cli_1() {
		assert_cli_reads_inputs(&["tst", "lcat"], &["./testfiles/alergia.xes", "some string", "10", "1/20"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn tst_lcat_cli_2() {
		assert_cli_reads_inputs(&["tst", "lcat"], &["./testfiles/fig_a.xes", "some string", "10", "1/20"]);
	}

	// ==== command vis graph ====
	#[test]
	#[timeout(30000)]
	pub fn vis_graph_cli_0() {
		assert_cli_reads_inputs(&["vis", "graph"], &["./testfiles/a-aa-bb.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn vis_graph_cli_1() {
		assert_cli_reads_inputs(&["vis", "graph"], &["./testfiles/aa-ab-ba_occ-f64.slpn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn vis_graph_cli_2() {
		assert_cli_reads_inputs(&["vis", "graph"], &["./testfiles/empty_2.ptree"]);
	}

	// ==== command vis txt ====
	#[test]
	#[timeout(30000)]
	pub fn vis_txt_cli_0() {
		assert_cli_reads_inputs(&["vis", "txt"], &["./testfiles/flower.bpmn"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn vis_txt_cli_1() {
		assert_cli_reads_inputs(&["vis", "txt"], &["./testfiles/a-b.slang"]);
	}

	#[test]
	#[timeout(30000)]
	pub fn vis_txt_cli_2() {
		assert_cli_reads_inputs(&["vis", "txt"], &["./testfiles/a-b-flower.ptree"]);
	}


