import numpy as np


def numeric_values_match(
    values1, values2, rtol, atol, column_atol_override=None
):
    if column_atol_override is None:
        return bool(np.allclose(values1, values2, rtol=rtol, atol=atol))

    return bool(
        np.all(
            np.isclose(values1, values2, rtol=rtol, atol=0)
            | np.isclose(values1, values2, rtol=0, atol=column_atol_override)
        )
    )
