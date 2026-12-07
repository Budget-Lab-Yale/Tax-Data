"""The federal estate tax allocated to the living by the mortality method (John's decision of 20 November 2026).

Each tax unit's estate tax in a year is its chance of leaving a taxable estate this year times the tax on that
estate. The rule is the same for every record, the Forbes records included:

1. A unit that is not married (single, head of household, married filing separately): its own probability of
   death this year x the top rate x (net worth - the exemption), floored at zero.
2. A married couple filing jointly: bequests to a surviving spouse are deducted in full, so the first death is
   untaxed and the couple's estate is taxed at the second death. With portability the survivor's exemption is twice
   the single exemption. The couple's tax this year is the probability that both spouses die this year (the
   product of their two probabilities, taken as independent) x the top rate x (net worth - 2 x the exemption),
   floored at zero.
3. The amounts are then multiplied by one factor so that their total equals the actual federal estate tax of the
   year. The raw formula leaves out bequests to charity and other deductions, so it should overstate the tax.

Above the exemption the whole estate is taxed at the top rate: the unified credit equals the tentative tax on the
exemption, and the 40% bracket starts at $1 million, far below it. So top rate x (estate - exemption) is the tax
before any deduction.

Net worth is the file's net_worth. Death probabilities are the file's q_death1 and q_death2 (the non-microdata
imputation: SSA period life table x Chetty et al.'s income ratio x Johnson et al.'s marital factor for men). A
married unit with no spouse probability (q_death2 = -1, no spouse age or sex) gets the primary filer's probability
for the spouse.
"""
import numpy as np

# 2019 law. The basic exclusion amount for decedents dying in 2019 (Rev. Proc. 2018-57; IRS "What's new - Estate and
# Gift Tax") and the top rate of IRC section 2001(c).
LAW = {2019: {'exemption': 11_400_000.0, 'top_rate': 0.40}}


def death_probabilities(df):
    """The primary filer's and the spouse's probability of death this year, and whether the unit is a married couple
    filing jointly. A married unit without a spouse probability gets the primary filer's for the spouse."""
    q1 = df['q_death1'].to_numpy(float)
    q2 = df['q_death2'].to_numpy(float)
    married = df['married'].to_numpy() == 1
    assert ((q1 > 0) & (q1 < 1)).all(), 'a primary death probability outside (0, 1)'
    no_spouse_q = married & (q2 < 0)
    q2 = np.where(no_spouse_q, q1, q2)
    assert ((q2[married] > 0) & (q2[married] < 1)).all(), 'a spouse death probability outside (0, 1)'
    return q1, q2, married, no_spouse_q


def raw_estate_tax(df, year, q1=None, q2=None):
    """Each record's expected estate tax this year before the calibration factor, per tax unit. q1 and q2 may be
    given to replace the file's probabilities (for a comparison with other mortality rates)."""
    law = LAW[year]
    fq1, fq2, married, _ = death_probabilities(df)
    q1 = fq1 if q1 is None else q1
    q2 = fq2 if q2 is None else q2
    nw = df['net_worth'].to_numpy(float)
    assert np.isfinite(nw).all(), 'net worth missing on a record'
    x = law['exemption']
    single = q1 * law['top_rate'] * np.maximum(nw - x, 0.0)
    couple = q1 * q2 * law['top_rate'] * np.maximum(nw - 2 * x, 0.0)
    return np.where(married, couple, single)


def calibration_factor(raw, weight, actual_total):
    """The one factor that makes the weighted total of the raw amounts equal the actual total."""
    total = float((weight * raw).sum())
    assert total > 0
    return actual_total / total


# ---- The heirs option (John's decision of 20 November 2026, corrected the same day) ----
# The estate tax borne by the people who receive estates, by a ranking rule. No exemption formula and no scaling:
# 1. Rank the units by the inheritances they received this year, largest first.
# 2. Take the largest until their weighted count equals the number of taxable estate tax returns of the year x
#    HEIRS_PER_ESTATE heirs per estate. Units tied at the cut-off amount are all included with the same fraction of
#    their weight, so the count is met exactly and tied units are treated alike.
# 3. Divide the actual estate tax of the year among the units taken, in proportion to their inheritance.
# The file carries each unit's inheritances received this year as one total (the SCF's up to three, summed); the
# ranking is on that total.
HEIRS_PER_ESTATE = 2.8
# Taxable estate tax returns for decedents who died in the year: 2,129 for 2019 (IRS SOI, estate tax year-of-death
# table 1, 2019, returns filed 2019-2021), the same table as the $14.6 billion of net estate tax.
TAXABLE_ESTATES = {2019: 2129}


def heirs_included(df, year):
    """Each record's fraction included among the heirs who bear the tax (1 above the cut-off amount, a common
    fraction at it, 0 below), and the cut-off amount."""
    h = df['inheritance'].to_numpy(float)
    w = df['weight'].to_numpy(float)
    assert np.isfinite(h).all() and (h >= 0).all(), 'inheritance missing or negative on a record'
    target = TAXABLE_ESTATES[year] * HEIRS_PER_ESTATE
    values = np.unique(h[h > 0])[::-1]
    count_above = 0.0
    for v in values:
        at = w[h == v].sum()
        if count_above + at >= target:
            frac_at = (target - count_above) / at
            return np.where(h > v, 1.0, np.where(h == v, frac_at, 0.0)), v
        count_above += at
    raise AssertionError('fewer units with an inheritance than the heirs to be taxed')


def heirs_estate_tax(df, year, actual_total):
    """Each record's estate tax borne as an heir this year, per tax unit: the actual total divided among the
    included heirs in proportion to their inheritance."""
    h = df['inheritance'].to_numpy(float)
    w = df['weight'].to_numpy(float)
    inc, _ = heirs_included(df, year)
    return actual_total * inc * h / float((w * inc * h).sum())
