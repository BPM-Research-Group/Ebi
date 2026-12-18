"""Former names of Ebi functions, kept as deprecated aliases.

The commands behind these names were renamed in Ebi; the functions take the
same arguments and give the same results under their new names. Each alias
warns with a DeprecationWarning that names its replacement. On Python 3.13
and later it is marked with warnings.deprecated (PEP 702), so that type
checkers and editors flag calls to it as well.
"""
import functools as _functools
import sys as _sys
import warnings as _warnings

from . import _ebi

_SINCE = "deprecated since ebi-pm 0.3.42"


def _mark_deprecated_before_3_13(message):
    """A stand-in for warnings.deprecated on Python before 3.13: it warns at
    each call, but type checkers do not see it."""

    def decorate(function):
        @_functools.wraps(function)
        def wrapper(*args, **kwargs):
            _warnings.warn(message, DeprecationWarning, stacklevel=2)
            return function(*args, **kwargs)

        wrapper.__deprecated__ = message
        return wrapper

    return decorate


if _sys.version_info >= (3, 13):
    _mark_deprecated = _warnings.deprecated
else:
    _mark_deprecated = _mark_deprecated_before_3_13


@_mark_deprecated(f"analyse_variety is {_SINCE}; use analyse_diversity")
def analyse_variety(*args):
    """Deprecated since ebi-pm 0.3.42: use analyse_diversity."""
    return _ebi.analyse_diversity(*args)


@_mark_deprecated(
    f"discover_alignments_stochastic_business_process_model_and_notation is "
    f"{_SINCE}; use discover_alignments_business_process_model_and_notation"
)
def discover_alignments_stochastic_business_process_model_and_notation(*args):
    """Deprecated since ebi-pm 0.3.42: use
    discover_alignments_business_process_model_and_notation."""
    return _ebi.discover_alignments_business_process_model_and_notation(*args)


@_mark_deprecated(
    f"discover_alignments_stochastic_labelled_petri_nets is {_SINCE}; "
    f"use discover_alignments_labelled_petri_net"
)
def discover_alignments_stochastic_labelled_petri_nets(*args):
    """Deprecated since ebi-pm 0.3.42: use
    discover_alignments_labelled_petri_net."""
    return _ebi.discover_alignments_labelled_petri_net(*args)


@_mark_deprecated(
    f"discover_occurrence_stochastic_business_process_model_and_notation is "
    f"{_SINCE}; use discover_occurrence_business_process_model_and_notation"
)
def discover_occurrence_stochastic_business_process_model_and_notation(*args):
    """Deprecated since ebi-pm 0.3.42: use
    discover_occurrence_business_process_model_and_notation."""
    return _ebi.discover_occurrence_business_process_model_and_notation(*args)


@_mark_deprecated(
    f"discover_occurrence_stochastic_labelled_petri_net is {_SINCE}; "
    f"use discover_occurrence_labelled_petri_net"
)
def discover_occurrence_stochastic_labelled_petri_net(*args):
    """Deprecated since ebi-pm 0.3.42: use
    discover_occurrence_labelled_petri_net."""
    return _ebi.discover_occurrence_labelled_petri_net(*args)


@_mark_deprecated(
    f"discover_occurrence_stochastic_process_tree is {_SINCE}; "
    f"use discover_occurrence_process_tree"
)
def discover_occurrence_stochastic_process_tree(*args):
    """Deprecated since ebi-pm 0.3.42: use
    discover_occurrence_process_tree."""
    return _ebi.discover_occurrence_process_tree(*args)


@_mark_deprecated(
    f"discover_random_stochastic_business_process_model_and_notation is "
    f"{_SINCE}; use discover_random_business_process_model_and_notation"
)
def discover_random_stochastic_business_process_model_and_notation(*args):
    """Deprecated since ebi-pm 0.3.42: use
    discover_random_business_process_model_and_notation."""
    return _ebi.discover_random_business_process_model_and_notation(*args)


@_mark_deprecated(
    f"discover_random_stochastic_labelled_petri_net is {_SINCE}; "
    f"use discover_random_labelled_petri_net"
)
def discover_random_stochastic_labelled_petri_net(*args):
    """Deprecated since ebi-pm 0.3.42: use
    discover_random_labelled_petri_net."""
    return _ebi.discover_random_labelled_petri_net(*args)


@_mark_deprecated(
    f"discover_random_stochastic_process_tree is {_SINCE}; "
    f"use discover_random_process_tree"
)
def discover_random_stochastic_process_tree(*args):
    """Deprecated since ebi-pm 0.3.42: use discover_random_process_tree."""
    return _ebi.discover_random_process_tree(*args)


@_mark_deprecated(
    f"discover_uniform_stochastic_business_process_model_and_notation is "
    f"{_SINCE}; use discover_uniform_business_process_model_and_notation"
)
def discover_uniform_stochastic_business_process_model_and_notation(*args):
    """Deprecated since ebi-pm 0.3.42: use
    discover_uniform_business_process_model_and_notation."""
    return _ebi.discover_uniform_business_process_model_and_notation(*args)


@_mark_deprecated(
    f"discover_uniform_stochastic_labelled_petri_net is {_SINCE}; "
    f"use discover_uniform_labelled_petri_net"
)
def discover_uniform_stochastic_labelled_petri_net(*args):
    """Deprecated since ebi-pm 0.3.42: use
    discover_uniform_labelled_petri_net."""
    return _ebi.discover_uniform_labelled_petri_net(*args)


@_mark_deprecated(
    f"discover_uniform_stochastic_process_tree is {_SINCE}; "
    f"use discover_uniform_process_tree"
)
def discover_uniform_stochastic_process_tree(*args):
    """Deprecated since ebi-pm 0.3.42: use discover_uniform_process_tree."""
    return _ebi.discover_uniform_process_tree(*args)


@_mark_deprecated(
    f"filter_traces_empty is {_SINCE}; use filter_log_traces_empty"
)
def filter_traces_empty(*args):
    """Deprecated since ebi-pm 0.3.42: use filter_log_traces_empty."""
    return _ebi.filter_log_traces_empty(*args)


@_mark_deprecated(
    f"filter_traces_event_activity is {_SINCE}; "
    f"use filter_log_traces_event_activity"
)
def filter_traces_event_activity(*args):
    """Deprecated since ebi-pm 0.3.42: use filter_log_traces_event_activity."""
    return _ebi.filter_log_traces_event_activity(*args)


@_mark_deprecated(
    f"filter_traces_length is {_SINCE}; use filter_log_traces_length"
)
def filter_traces_length(*args):
    """Deprecated since ebi-pm 0.3.42: use filter_log_traces_length."""
    return _ebi.filter_log_traces_length(*args)


@_mark_deprecated(f"probability_log is {_SINCE}; use probability_lang")
def probability_log(*args):
    """Deprecated since ebi-pm 0.3.42: use probability_lang."""
    return _ebi.probability_lang(*args)
