from musclex.tests.csv_comparison import numeric_values_match


def test_column_tolerance_accepts_either_relative_or_absolute_difference():
    assert numeric_values_match(
        [0.0973664519651857],
        [0.0972203349280584],
        rtol=1e-3,
        atol=1e-6,
        column_atol_override=2e-4,
    )


def test_column_tolerance_rejects_values_outside_both_thresholds():
    assert not numeric_values_match(
        [0.0976],
        [0.0972],
        rtol=1e-3,
        atol=1e-6,
        column_atol_override=2e-4,
    )


def test_default_column_tolerance_is_unchanged():
    assert not numeric_values_match(
        [0.0973664519651857],
        [0.0972203349280584],
        rtol=1e-3,
        atol=1e-6,
    )
