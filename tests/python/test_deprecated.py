"""Tests of the deprecated aliases for renamed Ebi functions."""
import unittest
import warnings
from fractions import Fraction
from pathlib import Path
from unittest import mock

import ebi
from ebi import _deprecated, _ebi

TESTFILES = Path(__file__).resolve().parents[2] / "testfiles"
PUBLISHED = (Path(__file__).parent / "published_api_0_3_14.txt").read_text()

# Each former name and the name that replaced it.
RENAMED = {
    "analyse_variety": "analyse_diversity",
    "discover_alignments_stochastic_business_process_model_and_notation":
        "discover_alignments_business_process_model_and_notation",
    "discover_alignments_stochastic_labelled_petri_nets":
        "discover_alignments_labelled_petri_net",
    "discover_occurrence_stochastic_business_process_model_and_notation":
        "discover_occurrence_business_process_model_and_notation",
    "discover_occurrence_stochastic_labelled_petri_net":
        "discover_occurrence_labelled_petri_net",
    "discover_occurrence_stochastic_process_tree":
        "discover_occurrence_process_tree",
    "discover_random_stochastic_business_process_model_and_notation":
        "discover_random_business_process_model_and_notation",
    "discover_random_stochastic_labelled_petri_net":
        "discover_random_labelled_petri_net",
    "discover_random_stochastic_process_tree":
        "discover_random_process_tree",
    "discover_uniform_stochastic_business_process_model_and_notation":
        "discover_uniform_business_process_model_and_notation",
    "discover_uniform_stochastic_labelled_petri_net":
        "discover_uniform_labelled_petri_net",
    "discover_uniform_stochastic_process_tree":
        "discover_uniform_process_tree",
    "filter_traces_empty": "filter_log_traces_empty",
    "filter_traces_event_activity": "filter_log_traces_event_activity",
    "filter_traces_length": "filter_log_traces_length",
    "probability_log": "probability_lang",
}


def call_recording_warnings(function, *args):
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        result = function(*args)
    return result, caught


class DeprecatedAliases(unittest.TestCase):
    def test_the_aliases_are_exactly_the_published_names_now_missing(self):
        missing = {n for n in PUBLISHED.split() if not hasattr(_ebi, n)}
        self.assertEqual(missing, set(RENAMED))

    def test_every_replacement_exists(self):
        for new in RENAMED.values():
            with self.subTest(new):
                self.assertTrue(hasattr(_ebi, new))

    def test_an_alias_passes_its_arguments_to_its_replacement(self):
        for old, new in RENAMED.items():
            with self.subTest(old), mock.patch.object(_ebi, new) as stub:
                result, _ = call_recording_warnings(
                    getattr(ebi, old), "a", 1
                )
                stub.assert_called_once_with("a", 1)
                self.assertIs(result, stub.return_value)

    def test_an_alias_warns_at_the_caller_and_names_its_replacement(self):
        for old, new in RENAMED.items():
            with self.subTest(old), mock.patch.object(_ebi, new):
                _, caught = call_recording_warnings(getattr(ebi, old))
                self.assertEqual(len(caught), 1)
                self.assertIs(caught[0].category, DeprecationWarning)
                self.assertIn(new, str(caught[0].message))
                self.assertEqual(caught[0].filename, __file__)

    def test_an_alias_is_marked_deprecated_with_its_replacement(self):
        for old, new in RENAMED.items():
            with self.subTest(old):
                alias = getattr(ebi, old)
                self.assertIn(new, alias.__deprecated__)
                self.assertIn(new, alias.__doc__)
                self.assertEqual(alias.__name__, old)

    def test_an_alias_gives_the_same_result_as_its_replacement(self):
        model = (TESTFILES / "aa-ab-ba_ali.slpn").read_text()
        language = (TESTFILES / "aa.lang").read_text()
        result, _ = call_recording_warnings(
            ebi.probability_log, model, language
        )
        self.assertEqual(result, ebi.probability_lang(model, language))
        self.assertEqual(result, Fraction(0))


class DeprecatedBefore313(unittest.TestCase):
    """The stand-in used on Python before 3.13, tested on any version."""

    def setUp(self):
        @_deprecated._mark_deprecated_before_3_13("old is deprecated; use new")
        def old(*args):
            """Deprecated: use new."""
            return args

        self.old = old

    def test_it_warns_at_the_caller_and_still_calls_through(self):
        result, caught = call_recording_warnings(self.old, "a", 1)
        self.assertEqual(result, ("a", 1))
        self.assertEqual(len(caught), 1)
        self.assertIs(caught[0].category, DeprecationWarning)
        self.assertEqual(str(caught[0].message), "old is deprecated; use new")
        self.assertEqual(caught[0].filename, __file__)

    def test_it_keeps_the_name_and_docstring_and_marks_the_function(self):
        self.assertEqual(self.old.__name__, "old")
        self.assertEqual(self.old.__doc__, "Deprecated: use new.")
        self.assertEqual(self.old.__deprecated__, "old is deprecated; use new")


if __name__ == "__main__":
    unittest.main()
