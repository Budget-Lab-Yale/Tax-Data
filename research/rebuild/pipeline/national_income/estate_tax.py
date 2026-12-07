"""The federal estate tax borne by heirs, by a ranking rule (John's decision of 20 November 2026, corrected the same
day): the actual estate tax of the year is spread over the people who receive the largest inheritances.

1. Rank the units by the inheritances they received this year, largest first. The file carries each unit's
   inheritances received this year as one total (the SCF's up to three, summed); the ranking is on that total.
2. Take the largest until their weighted count equals the number of taxable estate tax returns of the year times
   HEIRS_PER_ESTATE heirs per estate. Units tied at the cut-off amount are all included with the same fraction of
   their weight, so the count is met exactly and tied units are treated alike.
3. Divide the actual net estate tax of the year among the units taken, in proportion to their inheritance.

The two inputs of a year (the net estate tax and the number of taxable returns, from SOI's year-of-death tables) are
in resources/national_income/estate_tax.csv. A year without a row there gets no estate tax column.
"""
import os

import numpy as np
import pandas as pd

# Heirs per taxable estate: the Budget Lab's estate tax distribution (repository Estate-Tax-Distribution,
# src/tcja_ext.R), where 2.8 heirs per estate brings the counts close to CBO's and the IRS's.
HEIRS_PER_ESTATE = 2.8


def year_inputs(table, year):
    """The year's net estate tax in dollars and its number of taxable estate tax returns, or None if the table has no
    row for the year."""
    t = pd.read_csv(table)
    row = t[t['year'] == year]
    if not len(row):
        return None
    assert len(row) == 1, f'{os.path.basename(table)}: more than one row for {year}'
    return float(row['net_estate_tax_thousands'].iloc[0]) * 1e3, float(row['taxable_returns'].iloc[0])


def heirs_included(inheritance, weight, target):
    """Each record's fraction included among the heirs who bear the tax (1 above the cut-off amount, a common
    fraction at it, 0 below), and the cut-off amount. target is the weighted number of heirs to include."""
    h, w = inheritance, weight
    assert np.isfinite(h).all() and (h >= 0).all(), 'inheritance missing or negative on a record'
    values = np.unique(h[h > 0])[::-1]
    count_above = 0.0
    for v in values:
        at = w[h == v].sum()
        if count_above + at >= target:
            frac_at = (target - count_above) / at
            return np.where(h > v, 1.0, np.where(h == v, frac_at, 0.0)), v
        count_above += at
    raise AssertionError('fewer units with an inheritance than the heirs to be taxed')


def heirs_estate_tax(df, actual_total, taxable_estates):
    """Each record's estate tax borne as an heir this year, per tax unit: the actual total divided among the
    included heirs in proportion to their inheritance. df holds inheritance and the final weights."""
    h = df['inheritance'].to_numpy(float)
    w = df['weight'].to_numpy(float)
    inc, _ = heirs_included(h, w, taxable_estates * HEIRS_PER_ESTATE)
    return actual_total * inc * h / float((w * inc * h).sum())
