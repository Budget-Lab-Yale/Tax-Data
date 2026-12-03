"""The non-microdata imputations: items that no survey provides as microdata. Each is set from what the networks drew
for the record and a published table. The items are:

1. dependent filers' exact age and sex;
2. each dependent's eligibility for the child tax credit;
3. death probabilities;
4. yearly unrealized gains and cost basis;
5. the holding period and basis of long-term gains;
6. parents' income rank;
7. blindness, the qualified business income (QBI) items, and the cap on the AMT net operating loss adjustment.

Every random number is a fixed function of the record id. A record's draws do not change when other records do.
tilt.py calls impute() on the start with its prescaled weights, and checks() on the final weights. The tables are in
resources/non_micro/. FEATURES.md, "4. Scaling to the target year", "The non-microdata imputations", describes each
item.
"""
import os
from functools import lru_cache

import numpy as np
import pandas as pd

from shared import common
from shared import growth as GR
from shared.ages import uniform_by_id
from reweight import target_list as TLS

S = common.SETTINGS['non_micro_imputations']
ITEMS = S['items']
RES = os.path.join(common.RESOURCES, 'non_micro')
CPS = common.SETTINGS['cps']
PERSONS = os.path.join(common.DATA, CPS['step1_dir'], CPS['step1_out'], 'persons_{year}.parquet')
DEP_AGES = ['dep_age1', 'dep_age2', 'dep_age3']
RANGE_AGES = {6: (0, 18), 7: (18, 26), 8: (26, 200)}   # the PUF's age ranges of dependent filers (common.AGE_LABELS)
assert sorted(RANGE_AGES) == common.DEPENDENT_RANGES


# ---- Functions every item uses ----

@lru_cache(maxsize=None)
def table(name):
    """A table of resources/non_micro/, read once and cached; callers must not modify the returned table."""
    return pd.read_csv(os.path.join(RES, name))


def year_used(years, year):
    """The year of a table that an item reads for a target year: the year itself if the table has it, else the last
    year before it, else the table's first year."""
    years = sorted(set(int(y) for y in years))
    if year in years:
        return year
    before = [y for y in years if y < year]
    return before[-1] if before else years[0]


def table_for_year(name, year):
    """The rows of a table for year_used(table.year, year), and that year."""
    t = table(name)
    y = year_used(t['year'], year)
    return t[t['year'] == y], y


def uniform(df, item, person):
    """Each record's uniform random number for an item and a person (0 for the unit, 1 and 2 for the adults, 3 to 5
    for the dependents). Each item has its own stream of numbers. The number is a fixed function of the record id. A draw
    does not change when other records change."""
    salt = int(S['salt_base']) + 8 * int(ITEMS[item]['stream']) + person
    return uniform_by_id(df['record_id'].to_numpy(), salt)


def fill_missing_sex(df):
    """Gives a sex to each primary filer who has an age and no sex: man or woman with equal chances, by the death
    item's random number. Generation always draws a sex for the primary filer, and this normally changes no record.
    Returns the frame and a mask of the records changed."""
    nosex = (df['age1'].to_numpy() >= 0) & (df['sex_primary'].to_numpy() <= 0)
    df = df.copy(deep=False)   # sex_primary is replaced whole below; the other columns are shared, not copied
    if nosex.any():
        draw = np.where(uniform(df, 'death_probabilities', 1) < 0.5, 1, 2).astype(df['sex_primary'].dtype)
        sex = df['sex_primary'].to_numpy(copy=True)
        sex[nosex] = draw[nosex]
        df['sex_primary'] = sex
    return df, nosex


def primary_age_sex(df):
    """The primary filer's exact age and sex: the drawn ones, or a dependent filer's from dependent_filer_age_sex.
    The sex is never 0 after fill_missing_sex."""
    dep = df['age1'].to_numpy() < 0
    age = np.where(dep, df['dep_filer_age'].to_numpy(), df['age1'].to_numpy())
    sex = np.where(dep, df['dep_filer_sex'].to_numpy(), df['sex_primary'].to_numpy())
    assert not (age < 0).any(), f'{int((age < 0).sum())} records with no primary age after the dependent filers\' draw'
    assert not (sex <= 0).any(), f'{int((sex <= 0).sum())} primary filers with no sex (fill_missing_sex runs first)'
    return age.astype(int), sex.astype(int)


def has_spouse(df):
    """Whether the record is married with a spouse who has an age and a sex."""
    return (df['married'].to_numpy() == 1) & (df['age2'].to_numpy() >= 0) & (df['sex_spouse'].to_numpy() > 0)


def summed(df, cols, what):
    """The sum of the columns cols for each record. A missing value stops the run."""
    x = df[cols].to_numpy(float).sum(1)
    assert np.isfinite(x).all(), f'{what}: a missing item'
    return x


def broad_income(df):
    """Broad income, as the production pipeline defines it (compute_broad_income in src/imputations/helpers.R), on
    the rebuild's items. IRA distributions are left out, as in production."""
    return summed(df, ['wages', 'business_income', 'txbl_int', 'exempt_int', 'dividends', 'kg_lt', 'kg_st', 'gross_ss',
                       'gross_pens_dist', 'ui'], 'broad income')


# ---- 1. Dependent filers' exact age and sex ----

def cps_dependents(year):
    """The people of a CPS year, as the filing stage built them, who are someone's dependent."""
    p = pd.read_parquet(PERSONS.format(year=year), columns=['age', 'sex', 'weight', 'dep_type', 'p_own_return'])
    p = p[p['dep_type'].fillna('').astype(str) != ''].copy()
    for c in ('age', 'sex', 'weight', 'p_own_return'):
        n = int(p[c].isna().sum())
        assert n == 0, f'CPS {year}: {n} dependents with no {c}'
    return p


# The pool from which a dependent filer's age and sex are drawn: the CPS dependents whom the filing stage counts as
# filing their own return (required to file, or with any wages).
POOL = "files by the filing stage's rule"


def dependent_filer_age_sex(df, year, w, ctx):
    """Draws each dependent filer's exact age and sex from the CPS dependents of the record's CPS year who file their
    own return, in the record's age range, by their weights."""
    it = ITEMS['dependent_filer_age_sex']
    rng, cy = df['age_range'].to_numpy(), df['cps_year'].to_numpy()
    dep = np.isin(rng, common.DEPENDENT_RANGES)
    age, sex = np.full(len(df), -1, int), np.zeros(len(df), int)
    u = uniform(df, 'dependent_filer_age_sex', 1)
    pools = []
    for y in sorted(np.unique(cy[dep])):
        p = cps_dependents(int(y))
        thr_row, ty = table_for_year('dependent_filing_threshold.csv', int(y))
        thr_val = float(thr_row['earned_income_threshold'].iloc[0])
        for r, (lo, hi) in RANGE_AGES.items():
            pool = (p['age'] >= lo) & (p['age'] < hi) & (p['p_own_return'] == 1)
            assert pool.sum() > 0, f'no CPS dependents to draw from: CPS year {y}, range {common.AGE_LABELS[r]}'
            q = p[pool].assign(age=lambda d: np.minimum(d['age'], it['top_age']))
            cells = q.groupby(['age', 'sex'], as_index=False)['weight'].sum().sort_values(['age', 'sex'])
            cdf = np.cumsum(cells['weight'].to_numpy()) / cells['weight'].sum()
            m = dep & (rng == r) & (cy == y)
            k = np.minimum(np.searchsorted(cdf, u[m], side='right'), len(cells) - 1)
            age[m], sex[m] = cells['age'].to_numpy()[k], cells['sex'].to_numpy()[k]
            pools.append({'CPS year': int(y), 'range': common.AGE_LABELS[r], 'threshold year': ty,
                          'earnings threshold': thr_val,
                          'sample people in the first pool': int(pool.sum()), 'pool used': POOL,
                          'sample people in the pool': int(pool.sum()),
                          'pool (millions, CPS weights)': p.loc[pool, 'weight'].sum() / 1e6,
                          'file records drawn': int(m.sum())})
            ctx.setdefault('pool_cells', []).append(cells.assign(cps_year=int(y), range=r))
    ctx['dependent filer pools'] = pd.DataFrame(pools)
    ctx['notes'].append('dependent filers\' ages and sex: ' + '; '.join(
        f"CPS {r['CPS year']} {r['range']}: {r['pool used']} ({r['sample people in the pool']} people)" for r in pools))
    return {'dep_filer_age': age, 'dep_filer_sex': sex}


# ---- 2. Child tax credit eligibility for each dependent ----

def child_credit(df, year, w, ctx):
    """Flags each dependent as eligible (1) or not (0) for the child tax credit; -1 where there is no such dependent.

    A dependent under 17 in slot j (1 to 3) is flagged when the PUF's count of child-credit children (n_dep_ctc) is
    at least j. A dependent aged 17, or older but under the law's age limit, is flagged by chance. That chance is one
    minus the share of units with children under 17 that have more of them than n_dep_ctc."""
    lim_row, ly = table_for_year('ctc_age_limit.csv', year)
    law = int(lim_row['under_age'].iloc[0])
    ages = df[DEP_AGES].to_numpy(float)
    n = df['n_dep_ctc'].to_numpy(float)
    exists = ages >= 0
    under17 = exists & (ages < 17)
    n16u = under17.sum(1)
    anyu = n16u > 0
    share = float(w[anyu & (n16u > n)].sum() / w[anyu].sum())   # units with more children under 17 than n_dep_ctc
    flag = under17 & (n[:, None] >= np.arange(1, 4)[None, :])
    by_chance = exists & (ages >= 17) & (ages <= max(17, law - 1))
    u = np.column_stack([uniform(df, 'child_credit', 3 + j) for j in range(3)])
    flag = np.where(by_chance, u > share, flag)
    ctx['ctc'] = {'law_under_age': law, 'table_year': ly, 'share_17_not_eligible': share}
    ctx['notes'].append(f'child credit: law age under {law} (table year {ly}); 17-year-olds flagged with chance '
                        f'{1 - share:.4f}')
    return {f'dep_ctc{j + 1}': np.where(exists[:, j], flag[:, j].astype(int), -1) for j in range(3)}


# ---- 3. Death probabilities ----

def life_table_q(year, top):
    """The SSA life table's probability of death q, as a (3, top + 1) array indexed by [sex, age], and the table year
    used. Age top means top and over: the average of q over ages top to 119, weighted by L (the table's person-years
    lived at each age)."""
    t, ly = table_for_year('ssa_period_life_table.csv', year)
    q = np.full((3, top + 1), np.nan)
    under = t[t.age < top]
    q[under.sex.to_numpy(int), under.age.to_numpy(int)] = under.q.to_numpy(float)
    for s in (1, 2):
        old = t[(t.sex == s) & (t.age >= top)]
        q[s, top] = float((old.q * old.L).sum() / old.L.sum())
    return q, ly


@lru_cache(maxsize=None)
def _chetty_ratios():
    """Chetty et al.'s mortality ratios as a cached (3, 4, 101) array indexed by [sex, age_bin, pctile]; callers must
    not modify the returned array."""
    t = table('chetty_mortality_ratio.csv')
    arr = np.full((3, 4, 101), np.nan)
    b = t['age_bin'].map({'<50': 0, '50-59': 1, '60-69': 2, '70+': 3}).to_numpy(int)
    arr[t['sex'].to_numpy(int), b, t['pctile'].to_numpy(int)] = t['ratio'].to_numpy(float)
    return arr


def within_cell_percentile(sex, age, income, ids, w):
    """Each person's weighted percentile (1-100) of income among people of the same sex and single year of age, as in
    production's build_chetty_pctile. Ties are broken by record id."""
    cell = sex * (int(age.max()) + 1) + age
    o = np.lexsort((ids, income, cell))
    cs, ws = cell[o], w[o]
    starts = np.flatnonzero(np.r_[True, cs[1:] != cs[:-1]])
    cum = np.empty(len(ws), float)
    for s, e in zip(starts, np.r_[starts[1:], len(cs)]):
        c = np.cumsum(ws[s:e])
        cum[s:e] = c / c[-1]
    out = np.empty(len(sex), int)
    out[o] = np.clip(np.ceil(100 * cum - 1e-9), 1, 100).astype(int)
    return out


def death_probabilities(df, year, w, ctx):
    """Each adult's probability of dying in the year: the SSA life table's rate for their sex and age, times Chetty et
    al.'s ratio for their income percentile, times Johnson's factor for their marital status. The marital factors are
    divided by their mean among the file's men in each age band. They then leave the men's average unchanged. q_death2 is -1 where
    there is no spouse."""
    top = int(ITEMS['death_probabilities']['top_age'])
    q, ly = life_table_q(year, top)
    a1, s1 = primary_age_sex(df)
    a1, sp = np.minimum(a1, top), has_spouse(df)
    a2, s2 = np.minimum(df['age2'].to_numpy(int), top), df['sex_spouse'].to_numpy(int)
    married, inc, ids = df['married'].to_numpy() == 1, broad_income(df), df['record_id'].to_numpy()
    # One entry per person: every primary filer, and every spouse.
    n_sp = int(sp.sum())
    rec = np.r_[np.arange(len(df)), np.flatnonzero(sp)]
    person = np.r_[np.ones(len(df), int), np.full(n_sp, 2)]
    age, sex, mar, pw = np.r_[a1, a2[sp]], np.r_[s1, s2[sp]], np.r_[married, np.ones(n_sp, bool)], w[rec]
    pctile = within_cell_percentile(sex, age, inc[rec], ids[rec], pw)
    # The Forbes list's people are placed at income percentile 100, primary filer and spouse alike, as in production.
    n_bil = 0
    if 'billionaire' in df:
        bil = df['billionaire'].to_numpy()[rec] == 1
        pctile[bil] = 100
        n_bil = int(bil.sum())
    base = q[sex, age]
    rc = _chetty_ratios()[sex, np.searchsorted([50, 60, 70], age, side='right'), pctile]
    assert np.isfinite(rc).all(), 'Chetty ratio: a person with no cell'
    jh = table('johnson_marital_factor.csv').set_index('age_band')
    jh_arr = jh.loc[['age_65_plus', 'under_65'], ['unmarried', 'married']].to_numpy(float)
    under65 = age < 65
    raw = jh_arr[under65.astype(int), mar.astype(int)]
    men, rm, rescale = sex == 1, np.ones(len(rec)), {}
    for b, bm in (('under_65', under65), ('age_65_plus', ~under65)):   # rescaled to average 1 among men in the band
        m = men & bm
        rescale[b] = float((pw[m] * raw[m]).sum() / pw[m].sum())
        rm[m] = raw[m] / rescale[b]
    qd = base * rc * rm
    assert (qd > 0).all() and (qd < 1).all(), 'a death probability outside (0, 1)'
    q1, q2 = np.full(len(df), -1.0), np.full(len(df), -1.0)
    one = person == 1
    q1[rec[one]], q2[rec[~one]] = qd[one], qd[~one]
    ctx['deaths'] = pd.DataFrame({'rec': rec, 'person': person, 'age': age, 'sex': sex, 'q': qd, 'q_ssa': base})
    ctx['notes'].append(f'death probabilities: SSA period life table {ly}; Johnson factors divided by the file\'s mean '
                        f'among men ({", ".join(f"{k} {v:.4f}" for k, v in rescale.items())}); '
                        f'{int((married & ~sp).sum())} married records with no spouse age or sex get no q_death2; '
                        f'primary filers without a sex were given one first (fill_missing_sex); '
                        f'{n_bil} billionaire people (Forbes list) placed at income percentile 100')
    return {'q_death1': q1, 'q_death2': q2}


# ---- 4. Yearly unrealized gains and cost basis ----

# Each asset whose value gains with prices: the file's column of its value and the asset class whose rate it gets.
ACCRUAL_ASSETS = {'equities': ('value.equities', 'equities'), 'pass_throughs': ('value.pass_throughs', 'pass_throughs'),
                  'primary_home': ('value.primary_home', 'real_estate'), 'other_home': ('value.other_home', 'real_estate'),
                  're_fund': ('value.re_fund', 'real_estate')}


def accrual_rates(year):
    """The year's revaluation rates (the holding gain as a share of the value) by asset class: stocks, businesses, real
    estate and bonds. They are Z.1's for a year it covers in full, and production's long-run rates otherwise. Returns
    the rates and their source."""
    z = table('z1_revaluation_rates.csv')
    need = ['equities', 'pass_throughs', 'real_estate', 'bonds']
    have = z[z.year == year].set_index('asset')['rate']
    if all(a in have for a in need):
        return {a: float(have[a]) for a in need}, f'Z.1 {year}'
    lr = table('accrual_long_run_rates.csv').set_index('asset')['rate']
    return {a: float(lr[a]) for a in need}, 'production\'s long-run rates (no full year of Z.1 data)'


def unrealized_gains(df, year, w, ctx):
    """Each asset's unrealized gain in the year: its value times its class's revaluation rate. Retirement accounts
    gain at a mix of the stock and bond rates set by the account's drawn stock share; trusts by a fixed stock share
    (settings trust_stock_share)."""
    it = ITEMS['unrealized_gains']
    rate, src = accrual_rates(year)
    # The retirement accounts' stock share is the SCF's, drawn in generation.
    assert 'w_dc_stock_share' in df, 'the file has no w_dc_stock_share'
    share = df['w_dc_stock_share'].to_numpy(float)
    assert np.isfinite(share).all() and (share >= 0).all() and (share <= 1 + 1e-9).all(), 'stock share outside 0-1'
    dc = df['value.dc'].to_numpy(float)
    ctx['notes'].append(f'retirement accounts\' stock share: the SCF\'s, drawn; {100 * (w * share * dc).sum() / (w * dc).sum():.1f}% '
                        'of the dollars in value.dc (start weights)')
    out = {f'accruals.{k}': rate[r] * df[col].to_numpy(float) for k, (col, r) in ACCRUAL_ASSETS.items()}
    ts = float(it['trust_stock_share'])
    out['accruals.dc'] = (share * rate['equities'] + (1 - share) * rate['bonds']) * df['value.dc'].to_numpy(float)
    out['accruals.trusts'] = (ts * rate['equities'] + (1 - ts) * rate['bonds']) * df['value.trusts'].to_numpy(float)
    ctx['accrual rates'] = {'source': src, **rate}
    ctx['notes'].append(f'unrealized gains: {src}: ' + ', '.join(f'{k} {100 * v:.2f}%' for k, v in rate.items()))
    return out


# For each holding, the column of its drawn unrealized gain and the column of its value. The SCF gives one gain for
# other real estate, which covers two holdings together (other homes and other real estate).
BASIS_ASSETS = {'equities': ('w_kg_other', 'value.equities'), 'pass_throughs': ('w_kg_pass_throughs', 'value.pass_throughs'),
                'primary_home': ('w_kg_primary_home', 'value.primary_home'), 'other_re': ('w_kg_other_re', None)}


def cost_basis(df, year, w, ctx):
    """Each holding's cost basis: its value less its drawn unrealized gain, with the gain first held to at most the
    value so that the basis is never below zero. The one gain on other real estate is split between other homes and
    other real estate by their values."""
    w = np.asarray(w, float)
    oh, rf = df['value.other_home'].to_numpy(float), df['value.re_fund'].to_numpy(float)
    tot = oh + rf
    s = np.divide(oh, tot, out=np.full(len(df), 0.5), where=tot > 0)
    def held(g, v):    # a holding's share of the gain, held to its value (rounding in the split can leave it above)
        return np.where(v > 0, np.minimum(g, v), g)

    # Other real estate has one gain on the two holdings together, held to their combined value. Each holding's share
    # of it is then at most that holding's value, because the split is by value.
    gain = {k: df[g].to_numpy(float) for k, (g, _) in BASIS_ASSETS.items()}
    value = {k: tot if v is None else df[v].to_numpy(float) for k, (_, v) in BASIS_ASSETS.items()}
    cut = []
    for k in gain:     # hold each gain to its value: basis = value - min(gain, value), never below 0
        g = np.minimum(gain[k], value[k])
        cut.append({'asset': 'other_homes and other real estate (one gain)' if k == 'other_re' else k,
                    'units capped': int((g < gain[k]).sum()), 'weighted units (millions)': w[g < gain[k]].sum() / 1e6,
                    'gain removed ($ billion, weights as given)': (w * (gain[k] - g)).sum() / 1e9})
        gain[k] = g
    ctx['basis capped'] = pd.DataFrame(cut)
    ctx['notes'].append('cost basis, drawn gains held to the value: ' + '; '.join(
        f'{r.asset} {r["units capped"]:,} records' for _, r in ctx['basis capped'].iterrows()))
    return {'basis.equities': value['equities'] - gain['equities'],
            'basis.pass_throughs': value['pass_throughs'] - gain['pass_throughs'],
            'basis.primary_home': value['primary_home'] - gain['primary_home'],
            'basis.other_home': oh - held(gain['other_re'] * s, oh),
            'basis.re_fund': rf - held(gain['other_re'] * (1 - s), rf)}


# ---- 5. Holding period and basis of long-term gains ----

# The holding-period groups of SOI's sales of capital assets panel (SOCA), in years: [BUCKET_LO, BUCKET_HI).
BUCKET_LO = np.array([1.0, 1.5, 2.0, 3.0, 4.0, 5.0, 10.0, 15.0, 20.0])
BUCKET_HI = np.array([1.5, 2.0, 3.0, 4.0, 5.0, 10.0, 15.0, 20.0, np.inf])


def sp_index(x):
    """The S&P 500 total return index at years x (which may be fractional): linear between years, the first value
    before the series starts, and after its last year the last value grown at the series' geometric mean return."""
    s = table('sp500_total_return_index.csv')
    yr, ix = s['year'].to_numpy(float), s['index'].to_numpy(float)
    g = (ix[-1] / ix[0]) ** (1 / (yr[-1] - yr[0])) - 1
    x = np.asarray(x, float)
    return np.where(x > yr[-1], ix[-1] * (1 + g) ** (x - yr[-1]), np.interp(x, yr, ix))


def holding_model(year):
    """Production's model of holding periods (src/imputations/capital_gains.R) for a year. Returns, as a dict: each
    holding-period group's share of gain and of loss dollars (from SOCA), the Weibull distribution of the holding
    period within groups, the rate of the exponential tail beyond 20 years, the typical length of the top group, and
    the functions that give the ratio of basis to sales price by holding period, for gains and for losses."""
    it = ITEMS['gains_holding_period']
    k, sc = it['weibull']['shape'], it['weibull']['scale']
    W = lambda x: 1 - np.exp(-(np.asarray(x, float) / sc) ** k)
    Winv = lambda p: sc * (-np.log1p(-np.asarray(p, float))) ** (1 / k)
    dens19 = k / sc * (19 / sc) ** (k - 1) * np.exp(-(19 / sc) ** k)
    g = table('soca_gain_holding_shares.csv')
    lo = table('soca_loss_holding_shares.csv')
    pi_g, pi_l = g['pi_g'].to_numpy(float), lo['pi_l'].to_numpy(float)
    lam = dens19 / (W(19) - W(14)) * pi_g[7] / pi_g[8]
    h_top = 20 + 1 / lam
    # The regression on SOCA's panel: log(ratio) = a[group] + b x h x log(1 + trailing return), with no common constant.
    sb = table('soca_basis_sales.csv')
    groups = list(g['h_bucket'])
    assert set(sb['bucket']) == set(groups), 'SOCA panel groups differ from the gain shares\' groups'
    X = np.column_stack([(sb['bucket'] == b).to_numpy(float) for b in groups] +
                        [np.log(sp_index(sb['year']) / sp_index(sb['year'] - sb['h']))])
    coef, *_ = np.linalg.lstsq(X, np.log(sb['basis_sales_ratio'].to_numpy(float)), rcond=None)
    knots = np.r_[g['h_midpoint'].to_numpy(float)[:8], h_top]
    pred = np.exp(coef[:9] + coef[9] * np.log(sp_index(year) / sp_index(year - knots)))
    g_ex = (1 / pred[8]) ** (1 / h_top) - 1
    gain_ratio = lambda h: np.where(h <= h_top, np.interp(h, knots, pred), 1 / (1 + g_ex) ** h)
    loss_ratio = lambda h: np.interp(h, np.r_[lo['h_midpoint'].to_numpy(float)[:8], h_top],
                                     lo['loss_bsr'].to_numpy(float))
    return {'groups': groups, 'pi_g': pi_g, 'pi_l': pi_l, 'W': W, 'Winv': Winv, 'lam': lam, 'h_top': h_top,
            'coef': coef, 'knots': knots, 'pred': pred, 'gain_ratio': gain_ratio, 'loss_ratio': loss_ratio}


def draw_holding(u1, u2, probs, M):
    """Draws a holding period in years for each record from two uniform numbers: u1 picks the group by its share
    (probs), and u2 the period within the group (by the Weibull distribution, or the exponential tail for the top
    group). Returns the periods and the groups."""
    cdf = np.cumsum(probs) / probs.sum()
    b = np.minimum(np.searchsorted(cdf, u1, side='right'), len(probs) - 1)
    lo, hi = BUCKET_LO[b], BUCKET_HI[b]
    top = lo >= 20
    flo, fhi = M['W'](lo - 1), M['W'](np.where(top, 30.0, hi) - 1)
    h_in = 1 + M['Winv'](flo + u2 * (fhi - flo))
    h_top = 20 - np.log1p(-u2) / M['lam']
    return np.where(top, h_top, h_in), b


def gains_holding_period(df, year, w, ctx):
    """Each long-term gain's or loss's holding period in years and its basis. The period is drawn with SOCA's shares
    by group. The basis follows from the ratio of basis to sales price at that period, from production's regression
    on SOCA's panel at the year's trailing S&P 500 returns. -1 years and basis 0 where there is no long-term gain or
    loss."""
    w = np.asarray(w, float)
    M = holding_model(year)
    kg = df['kg_lt'].to_numpy(float)
    u1, u2 = uniform(df, 'gains_holding_period', 1), uniform(df, 'gains_holding_period', 2)
    years_held, basis = np.full(len(df), -1.0), np.zeros(len(df))
    group = np.full(len(df), -1)
    # A holding period is at most the owner's age less 18, the owner being the older of the primary filer and the
    # spouse, and at least 1 year, the shortest long-term holding period.
    a1, _ = primary_age_sex(df)
    oldest = np.maximum(a1, df['age2'].to_numpy().astype(int))
    cap = np.maximum(oldest - 18, 1).astype(float)
    drawn = np.full(len(df), np.nan)
    for sign, probs in [(1, M['pi_g']), (-1, M['pi_l'])]:
        m = np.sign(kg) == sign
        h, b = draw_holding(u1[m], u2[m], probs, M)
        drawn[m] = h
        h = np.minimum(h, cap[m])
        years_held[m], group[m] = h, b
        if sign == 1:
            r = M['gain_ratio'](h)
            basis[m] = kg[m] * r / (1 - r)
        else:
            r = M['loss_ratio'](h)
            basis[m] = -kg[m] * r / (r - 1)
    assert np.isfinite(basis).all() and (basis[kg != 0] > 0).all(), 'a long-term gain with no positive basis'
    capped = ~np.isnan(drawn) & (drawn > cap)
    ctx['holding capped'] = {'records': int(capped.sum()), 'units': float(w[capped].sum()),
                             'long-term records': int((kg != 0).sum()), 'units with long-term': float(w[kg != 0].sum()),
                             'longest before': float(np.nanmax(drawn)), 'longest after': float(years_held.max()),
                             'under 19 (cap 1 year)': int(((oldest < 19) & (kg != 0)).sum())}
    ctx['holding'] = {'model': M, 'group': group}
    ctx['notes'].append(f'holding period: basis-to-sales regression at {year}\'s trailing S&P 500 returns; ratio by '
                        f'group ' + ', '.join(f'{r:.3f}' for r in M['pred']) + f'; top group length {M["h_top"]:.1f} years')
    return {'kg_lt_years_held': years_held, 'kg_lt_basis': basis}


# ---- 6. Parents' income rank ----

def mobility_income(df):
    """The income that ranks a unit, as production defines it (src/imputations/mobility.R), on the rebuild's items:
    wages, interest, dividends, state refunds, taxable IRA and pension distributions, long- and short-term gains, other
    gains, Schedules C, E and F, unemployment compensation, gross Social Security and other income."""
    return summed(df, ['wages', 'txbl_int', 'dividends', 'state_ref', 'txbl_ira_dist', 'txbl_pens_dist', 'kg_lt', 'kg_st',
                       'other_gains', 'business_income', 'ui', 'gross_ss', 'other_agi_remainder'], 'mobility income')


def own_rank(x, w):
    """Each unit's percentile of x among all units: the share of weight at or below x, times 100, rounded up. Ranks 1
    to 9 are merged into 10, as production intends with its cut() at the weighted percentiles."""
    o = np.argsort(x, kind='mergesort')
    xs, cw = x[o], np.cumsum(w[o]) / w.sum()
    last = np.r_[xs[1:] != xs[:-1], True]                 # tied values all get the cumulative share of the last one
    F_sorted = cw[last][np.cumsum(np.r_[0, last[:-1].astype(int)])]
    F = np.empty(len(x))
    F[o] = F_sorted
    return np.clip(np.ceil(100 * F - 1e-9), 10, 100).astype(int)


@lru_cache(maxsize=None)
def mobility_rows():
    """The mobility matrix, cached as an array with one row per child rank from 10 to 100 and one column per parent
    rank from 1 to 100. Each row holds the chances of the parent ranks. Child ranks under 10 are summed into 10.
    Callers must not modify the returned array."""
    m = pd.read_csv(os.path.join(RES, 'mobility_matrix.csv'), encoding='utf-8-sig')
    m = m[['child_rank'] + [str(i) for i in range(1, 101)]]
    m['child_rank'] = np.maximum(10, m['child_rank'])
    m = m.groupby('child_rank').sum()
    assert list(m.index) == list(range(10, 101)), 'mobility matrix: a child rank from 10 to 100 missing'
    return m.to_numpy(float)


def parents_rank(df, year, w, ctx):
    """Draws each unit's parents' income rank from the mobility matrix's row for the unit's own rank."""
    child = own_rank(mobility_income(df), w)
    rows = mobility_rows()
    cdf = np.cumsum(rows, 1) / rows.sum(1, keepdims=True)
    u, idx = uniform(df, 'parents_rank', 0), (child - 10).astype(np.int32)
    o = np.argsort(idx)
    ends = np.cumsum(np.bincount(idx, minlength=len(cdf)))
    us, ps = u[o], np.empty(len(df), int)
    for k, (s, e) in enumerate(zip(np.r_[0, ends[:-1]], ends)):
        if e > s:
            ps[s:e] = 1 + np.minimum(np.searchsorted(cdf[k], us[s:e], side='left'), 99)
    parent = np.empty(len(df), int)
    parent[o] = ps
    ctx['child_rank'] = child
    return {'parent_rank': parent}


# ---- 7. Blindness, the QBI items and the cap on the AMT net operating loss adjustment ----

def blind_factor(key, filer, w, target):
    """The factor for one type of person (primary filer or spouse). A person is blind when key = u / rate is below
    the factor, where u is the person's random number. The chance of blindness is then rate x factor. The factor is
    the one at which the filers' weighted count of blind people, as drawn (not only its expected value), comes
    nearest the target. Returns the factor and that count."""
    k, ww = key[filer], w[filer]
    o = np.argsort(k, kind='stable')
    cum = np.cumsum(ww[o])
    i = int(np.argmin(np.abs(cum - target)))
    lo = k[o][i]
    hi = k[o][i + 1] if i + 1 < len(o) else lo * (1 + 1e-9) + 1e-12
    return (lo + hi) / 2, float(cum[i])


def blindness(df, year, w, ctx):
    """Each primary filer, and each spouse on a joint return, is blind (1) or not (0). The chance is the 2015 PUF's
    blind rate for the person's age range, times one factor for each type of person. Each factor makes the weighted
    count of blind filers at the start's weights equal Publication 4801's count of blind boxes for the year.
    Non-filers are drawn by the same rule and are not counted."""
    rates = table('puf_blind_rates.csv').sort_values('age_from')
    cuts = rates['age_from'].to_numpy(float)
    rate = rates['blind_rate'].to_numpy(float)
    assert len(rate) == common.ADULT_RANGES and (rate > 0).all() and (rate < 1).all()
    a1, _ = primary_age_sex(df)
    joint = (df['filing_status'].to_numpy() == 2) & has_spouse(df)
    a2 = df['age2'].to_numpy()
    assert (a2[joint] >= 0).all()
    r1 = rate[np.searchsorted(cuts, a1, side='right') - 1]
    r2 = np.where(joint, rate[np.searchsorted(cuts, np.maximum(a2, 0), side='right') - 1], 0.0)
    filer = df['filer'].to_numpy() == 1
    p_rows, py = table_for_year('pub4801_blind_boxes.csv', year)
    box = p_rows.iloc[0]
    out, info = {}, {'pub4801 year': py}
    for person, r, who, target, m in [(1, r1, 'primary', float(box.primary_blind), np.ones(len(df), bool)),
                                      (2, r2, 'spouse', float(box.spouse_blind), joint)]:
        u = uniform(df, 'blindness', person)
        key = np.where(m, u / np.where(m, r, 1.0), np.inf)
        f, drawn = blind_factor(key, filer & m, w, target)
        b = (key < f).astype(int)
        assert (r * f <= 1).all(), f'blindness: a {who} chance above 1 (factor {f:.3f})'
        out[f'blind{person}'] = b
        info[who] = {'factor': f, 'target': target, 'drawn, filers': float(w[filer & (b == 1)].sum()),
                     'expected, filers': (w * r * f)[filer & m].sum(), 'drawn, non-filers': float(w[~filer & (b == 1)].sum())}
    ctx['blind'] = info
    ctx['notes'].append('blindness: PUF rate by age x factor (primary {:.3f}, spouse {:.3f}); blind filers at the start\'s '
                        'weights {:,.0f} primary and {:,.0f} spouses against Publication 4801 {} ({:,.0f}, {:,.0f})'.format(
                            info['primary']['factor'], info['spouse']['factor'], info['primary']['drawn, filers'],
                            info['spouse']['drawn, filers'], py, info['primary']['target'], info['spouse']['target']))
    return out


QBI_KINDS = {  # each kind of business: the PUF parts whose signed sum is its income
    'sole_prop': {'sole_prop': 1},
    'part': {'part_passive': 1, 'part_active': 1, 'part_passive_loss': -1, 'part_active_loss': -1, 'part_179': -1},
    'scorp': {'scorp_passive': 1, 'scorp_active': 1, 'scorp_passive_loss': -1, 'scorp_active_loss': -1, 'scorp_179': -1}}
IRS_WAGES = 'irs_wages_by_business_type.csv'
QBI_SCALARS = 'qbi_scalars.csv'
QBI_GROUP_TYPES = {'cf': ['sole_prop'], 'ps': ['part', 'scorp']}   # each group: the IRS table's business types it adds


@lru_cache(maxsize=None)
def irs_wage_table():
    """The rows used from the IRS table of wages paid by type of business, cached; callers must not modify the returned
    table."""
    t = table(IRS_WAGES)
    assert not t[['year', 'business_type', 'used', 'thousands']].isna().any().any(), f'{IRS_WAGES}: missing values'
    return t[t['used'] == 1]


def irs_wage_totals(year):
    """Each group's IRS total of wages paid in a year of the table, in dollars, as a dict."""
    t = irs_wage_table()
    assert year in set(t['year']), f'{IRS_WAGES}: no {year}'
    t = t[t['year'] == year]
    totals = {g: 1000.0 * float(t.loc[t['business_type'].isin(kinds), 'thousands'].sum())
              for g, kinds in QBI_GROUP_TYPES.items()}
    assert all(v > 0 for v in totals.values()), f'{IRS_WAGES} {year}: a group with no wages'
    return totals


def carried_qbi_scalars(year, last):
    """For a year after the IRS table's last year: the scalars of the table's last year, read from qbi_scalars.csv
    beside the file that this year's start comes from, and the growth of wages per return since that year. Stops the
    run if they are missing, because there is no other source for them."""
    spec = TLS.start_spec(year)
    assert spec['mode'] == 'from_year', f'QBI {year}: past the IRS table\'s last year {last}, but the start is not an earlier year\'s file'
    path = f"{common.OUT}/tilt/{spec['run']}/{QBI_SCALARS}"
    assert os.path.exists(path), f'QBI {year}: no scalars at {path}; the {last} scalars come through the chain of start files'
    t = pd.read_csv(path).set_index('group')
    assert sorted(t.index) == sorted(QBI_GROUP_TYPES), f'{path}: groups {list(t.index)}'
    assert (t['base_year'] == last).all(), f'{path}: scalars of {t["base_year"].unique()}, not of {last}, the IRS table\'s last year'
    assert np.isfinite(t['base_scalar']).all() and (t['base_scalar'] > 0).all(), f'{path}: a scalar missing or not positive'
    factor = GR.factors('wages', year)[0] / GR.factors('wages', last)[0]
    assert np.isfinite(factor) and factor > 0, f'wages per return: growth {last} to {year} is {factor}'
    return {k: float(t.loc[k, 'base_scalar']) for k in QBI_GROUP_TYPES}, factor


def write_qbi_scalars(ctx, folder):
    """Writes qbi_scalars.csv beside the year's file: the year's scalars, and those that later years in the chain start
    from."""
    q = ctx['qbi']
    pd.DataFrame([{'group': k, 'year': ctx['year'], 'scalar': q['scalars'][k], 'base_year': q['base_year'],
                   'base_scalar': q['base_scalars'][k], 'average_wages_growth_from_base': q['factor'],
                   'file_total_start_weights': q['file_totals'][k]} for k in QBI_GROUP_TYPES]).to_csv(f'{folder}/{QBI_SCALARS}', index=False)


def qbi(df, year, w, ctx):
    """The items of the qualified business income (QBI) deduction: whether each business is a specified service
    business (the service flag), and the wages it pays (the wage bill). For each record and business group (cf:
    Schedules C and F; ps: partnerships and S corporations), the networks draw an industry group and a number of
    workers.

    Wages:
    - A group's wages on a filing record are its number of workers times the group's scalar for the year. They are 0
      where the record has no positive income of the group's types, and non-filers have none.
    - Through the IRS table's last year, the scalar makes the file's wages at the start's prescaled weights equal the
      IRS total. After it, the scalar is that year's times the growth of average wages.
    - cf wages go to Schedule C. ps wages are split between partnerships and S corporations by positive income.
    - Farms are never a specified service. Their wage bill is their positive farm income, and the wage limit never
      binds for them.

    The service flag is 1 when the record's random number is below the share of self-employed people in its SCF
    industry group whose industry is on the law's list (settings c_by_scf_group). One random number covers a record's
    partnership and S corporation together. Records with no industry code take the average of those shares over groups
    1-7, weighted by income."""
    # 1. Read the drawn industry groups and numbers of workers, and each kind of business's positive income.
    it = ITEMS['qbi']
    missing = [c for k in QBI_GROUP_TYPES for c in (f'biz_industry_{k}', f'biz_workers_{k}') if c not in df]
    assert not missing, f'QBI: the file has no drawn {missing}'
    c = {int(g): float(v) for g, v in it['c_by_scf_group'].items()}
    assert sorted(c) == list(range(1, 8)), 'c_by_scf_group: groups 1-7'
    inc = {k: np.maximum(sum(sg * df[p].to_numpy(float) for p, sg in parts.items()), 0.0) for k, parts in QBI_KINDS.items()}
    assert all(np.isfinite(v).all() for v in inc.values()), 'QBI: missing income'
    filer = df['filer'].to_numpy() == 1
    has = {'cf': filer & (inc['sole_prop'] > 0), 'ps': filer & ((inc['part'] > 0) | (inc['scorp'] > 0))}
    group_inc = {'cf': inc['sole_prop'], 'ps': inc['part'] + inc['scorp']}
    grp = {k: df[f'biz_industry_{k}'].to_numpy().astype(int) for k in QBI_GROUP_TYPES}
    num = {k: df[f'biz_workers_{k}'].to_numpy(float) for k in QBI_GROUP_TYPES}
    for k in QBI_GROUP_TYPES:
        assert np.isin(grp[k], range(9)).all(), f'{k}: industry group outside 0-8'
        assert (num[k] >= 0).all() and np.isfinite(num[k]).all(), f'biz_workers_{k}: below 0 or missing'
    # 2. The chance of a specified service for each industry group. For no industry code (and for none), it is the
    #    average over groups 1-7, weighted by the groups' positive income.
    chance_of = np.array([np.nan] + [c[g] for g in range(1, 8)] + [np.nan])
    known = {k: (grp[k] >= 1) & (grp[k] <= 7) for k in grp}
    num_c = sum((w * group_inc[k] * chance_of[grp[k]])[known[k]].sum() for k in grp)
    den_c = sum((w * group_inc[k])[known[k]].sum() for k in grp)
    assert den_c > 0, 'QBI: no positive income with an industry group'
    c_other = float(num_c / den_c)
    # 3. Each group's scalar: set on the IRS total through the table's last year, carried forward after it.
    table_last = int(irs_wage_table()['year'].max())
    assert year >= int(irs_wage_table()['year'].min()), f'{IRS_WAGES}: no year as early as {year}'
    past = year <= table_last
    totals = irs_wage_totals(year) if past else None
    base_scalars, factor = (None, 1.0) if past else carried_qbi_scalars(year, table_last)
    # 4. Each group's wages and service flags.
    out, rows, scalars, file_totals = {}, [], {}, {}
    for k, person in (('cf', 1), ('ps', 2)):
        base = float((w * num[k])[has[k]].sum())
        assert base > 0, f'{k}: no filer with positive income and a number'
        scalars[k] = totals[k] / base if past else base_scalars[k] * factor
        wages = np.where(has[k], scalars[k] * num[k], 0.0)
        flagged = uniform(df, 'qbi', person) < np.where(known[k], chance_of[np.clip(grp[k], 0, 8)], c_other)
        if k == 'cf':
            out['wagebill_sole_prop'] = wages
            out['sstb_sole_prop'] = (flagged & (inc['sole_prop'] > 0)).astype(int)
        else:
            # The split by income. The larger part is computed first and the smaller is wages less the larger. The
            # two then add up to wages exactly.
            share = np.divide(inc['part'], group_inc['ps'], out=np.zeros(len(df)), where=group_inc['ps'] > 0)
            larger = np.maximum(share, 1.0 - share) * wages
            smaller = wages - larger
            first = share >= 0.5
            out['wagebill_part'] = np.where(first, larger, smaller)
            out['wagebill_scorp'] = np.where(first, smaller, larger)
            assert np.array_equal(out['wagebill_part'] + out['wagebill_scorp'], wages), 'ps: the split does not add up'
            assert (out['wagebill_part'][inc['part'] <= 0] == 0).all() and (out['wagebill_scorp'][inc['scorp'] <= 0] == 0).all()
            out['sstb_part'] = (flagged & (inc['part'] > 0)).astype(int)
            out['sstb_scorp'] = (flagged & (inc['scorp'] > 0)).astype(int)
        got = float((w * wages).sum())
        file_totals[k] = got
        assert not past or abs(got / totals[k] - 1) < 1e-10, f'{k}: file total {got} against {totals[k]}'
        rows.append({'group': k, 'IRS total ($ billion; none past the table)': totals[k] / 1e9 if past else np.nan,
                     'file total, start weights ($ billion)': got / 1e9,
                     'scalar ($ per worker of the number)': scalars[k],
                     'filers with positive income (millions)': w[has[k]].sum() / 1e6,
                     'income ($ billion)': (w * group_inc[k]).sum() / 1e9,
                     'number, filers with income (millions of workers)': base / 1e6,
                     'number on filers with no such income, dropped (millions of workers)': float((w * num[k])[filer & ~has[k]].sum()) / 1e6,
                     'with a number above 0 (millions, of those with income)': w[has[k] & (num[k] > 0)].sum() / 1e6,
                     'no industry code (millions)': w[has[k] & (grp[k] == 8)].sum() / 1e6,
                     'industry none where income (millions, generation allows none only without it)': w[has[k] & (grp[k] == 0)].sum() / 1e6,
                     'specified service share of the income (%)': 100 * (w * group_inc[k] * flagged).sum() / max((w * group_inc[k]).sum(), 1)})
    # 5. Farms, and the summary.
    farm = df['farm'].to_numpy(float)
    out['sstb_farm'] = np.zeros(len(df), int)
    out['wagebill_farm'] = np.maximum(farm, 0.0)
    rows.append({'group': 'farm (own rule, not in the IRS totals)', 'filers with positive income (millions)': w[filer & (farm > 0)].sum() / 1e6,
                 'income ($ billion)': (w * np.maximum(farm, 0)).sum() / 1e9,
                 'file total, start weights ($ billion)': (w * out['wagebill_farm']).sum() / 1e9})
    ctx['qbi'] = {'table': pd.DataFrame(rows), 'c_other': c_other, 'factor': factor, 'totals': totals, 'scalars': scalars,
                  'file_totals': file_totals, 'base_year': year if past else table_last,
                  'base_scalars': scalars if past else base_scalars}
    how = 'the IRS totals' if past else f'{table_last} scalars x average wages growth {factor:.4f}, no IRS total'
    ctx['notes'].append(
        f'QBI wages at the start\'s weights: ${file_totals["cf"] / 1e9:,.1f} billion (Schedule C) and '
        f'${file_totals["ps"] / 1e9:,.1f} billion (partnerships and S corporations), from {how}; '
        f'scalars ${scalars["cf"]:,.0f} and ${scalars["ps"]:,.0f} per worker; chance for no industry code {c_other:.4f}')
    return {col: out[col] for col in it['writes']}


def nol(df):
    """Each record's net operating loss: the negative part of other_agi_remainder, and 0 where the remainder is 0 or
    more. That remainder holds the PUF's other income (Form 1040 line 21), which carries a net operating loss
    deduction as a negative amount. The PUF has no field of its own for the loss."""
    rem = df['other_agi_remainder'].to_numpy(float)
    assert np.isfinite(rem).all(), f'other_agi_remainder missing on {int((~np.isfinite(rem)).sum())} records'
    return np.maximum(0.0, -rem)


def amt_nol_cap(df, year, w, ctx):
    """Holds the AMT net operating loss adjustment (amt_nols, the PUF's P60100) to at most the record's net operating
    loss. It is then 0 on a record with no loss. A negative amt_nols is left as drawn. The drawn value is kept as
    amt_nols_drawn."""
    drawn = df['amt_nols'].to_numpy(float)
    assert np.isfinite(drawn).all(), f'amt_nols missing on {int((~np.isfinite(drawn)).sum())} records'
    loss = nol(df)
    held = np.minimum(drawn, loss)
    cut, w, filer = held < drawn, np.asarray(w, float), df['filer'].to_numpy() == 1
    ctx['amt cap'] = {'records': int(cut.sum()), 'records with no loss': int((cut & (loss == 0)).sum()),
                      'units': float(w[cut].sum()), 'filer units': float(w[cut & filer].sum()),
                      'removed': float((w * (drawn - held)).sum()), 'removed, filers': float((w * (drawn - held))[filer].sum()),
                      'drawn total': float((w * drawn).sum()), 'drawn positive records': int((drawn > 0).sum())}
    c = ctx['amt cap']
    ctx['notes'].append(f'AMT net operating loss adjustment held to the loss: {c["records"]:,} records changed '
                        f'({c["records with no loss"]:,} with no loss), {c["units"] / 1e6:.3f} million units, '
                        f'${c["removed"] / 1e9:,.1f} billion removed at the start\'s weights')
    return {'amt_nols_drawn': drawn, 'amt_nols': held}


# ---- Running every item ----

# The function of each item, in the order of settings non_micro_imputations.items.
FUNCTIONS = {'dependent_filer_age_sex': dependent_filer_age_sex, 'child_credit': child_credit,
             'death_probabilities': death_probabilities,
             'unrealized_gains': unrealized_gains, 'cost_basis': cost_basis,
             'gains_holding_period': gains_holding_period, 'parents_rank': parents_rank, 'blindness': blindness,
             'qbi': qbi, 'amt_nol_cap': amt_nol_cap}


def written_columns():
    """The new columns that the items write (settings writes)."""
    return [c for it in ITEMS.values() for c in it['writes']]


def written_back():
    """The drawn columns that an item changes, each with the new column that keeps its drawn value (settings
    writes_back)."""
    return {c: keep for it in ITEMS.values() for c, keep in it.get('writes_back', {}).items()}


def as_drawn(df):
    """A finished file with every changed column put back to its drawn value and the written columns dropped. impute
    can then run on it again."""
    df = df.copy(deep=False)   # a column put back is replaced whole; the others are shared, not copied
    for c, keep in written_back().items():
        if keep in df:
            df[c] = df[keep]
    return df.drop(columns=[c for c in written_columns() if c in df])


def _guard_buffers(df, cols, freeze=True):
    """Records where each guarded column's values live in memory and, with freeze, marks those arrays read-only so any
    in-place change raises an error."""
    tokens, frozen, seen = {}, [], set()
    for c in cols:
        v = df[c].values
        tokens[c] = (v.__array_interface__['data'][0], v.shape, v.dtype) if isinstance(v, np.ndarray) else id(v)
        if freeze and isinstance(v, np.ndarray):
            b = v
            while isinstance(b.base, np.ndarray):
                b = b.base
            if id(b) not in seen and b.flags.writeable:
                seen.add(id(b))
                b.flags.writeable = False
                frozen.append(b)
    return tokens, frozen


def impute(df, year, w):
    """Runs every item on the frame, in the order of the settings, with the weights w for the ranks and counts.
    Returns the frame with the new columns, and a dict of notes for the summary and results for the checks. Apart from
    the written-back columns and the filled-in sex, no drawn column may change."""
    assert list(ITEMS) == list(FUNCTIONS), 'settings non_micro_imputations.items and FUNCTIONS differ'
    clash = [c for c in written_columns() if c in df]
    assert not clash, f'columns the non-microdata imputations write are already in the file: {clash}'
    w = np.asarray(w, float)
    assert len(w) == len(df) and np.isfinite(w).all() and (w >= 0).all()
    out, nosex = fill_missing_sex(df)      # changes the drawn sex_primary only where it was missing
    ctx = {'notes': [], 'year': year, 'sex filled': {'records': int(nosex.sum()), 'units': float(w[nosex].sum()),
                                                      'record_ids': df['record_id'].to_numpy()[nosex].tolist()}}
    ctx['notes'].append(f'primary filers with an age and no sex given one: {int(nosex.sum())} records '
                        f'({w[nosex].sum():,.0f} units at the start\'s weights)')
    back = written_back()
    assert all(c in df for c in back), f'written-back columns not in the file: {[c for c in back if c not in df]}'
    guard = [c for c in df.columns if c not in back]
    for name, f in FUNCTIONS.items():
        cols_before = list(out.columns)
        tokens, frozen = _guard_buffers(out, guard, freeze=True)
        try:
            cols = f(out, year, w, ctx)
            assert list(out.columns) == cols_before, f'{name}: mutated frame columns'
            after, _ = _guard_buffers(out, guard, freeze=False)
            assert after == tokens, f'{name}: changed {[c for c in guard if after[c] != tokens[c]]}'
        finally:
            for b in frozen:
                b.flags.writeable = True
        want = ITEMS[name]['writes'] + list(ITEMS[name].get('writes_back', {}))
        assert list(cols) == want, f'{name}: wrote {list(cols)}, settings say {want}'
        for c, v in cols.items():
            v = np.asarray(v)
            assert len(v) == len(out) and not pd.isna(v).any(), f'{name}: {c} has missing values'
            out[c] = v
    common.say('non-microdata imputations: ' + ' | '.join(ctx['notes']))
    return out, ctx


# ---- Checks (reported only) ----
# Each check takes the finished file, the weights after the reweighting and impute's context, and returns its tables
# and the lines written under them.

def check_dependent_filers(df, w, ctx):
    """Dependent filers by exact age: their number, and the share of men, against the CPS pool they were drawn from."""
    dep = np.isin(df['age_range'].to_numpy(), common.DEPENDENT_RANGES)
    a, s = df['dep_filer_age'].to_numpy(), df['dep_filer_sex'].to_numpy()
    bands = [(0, 15, 'under 15'), (15, 16, '15'), (16, 17, '16'), (17, 18, '17'), (18, 20, '18-19'),
             (20, 22, '20-21'), (22, 26, '22-25'), (26, 35, '26-34'), (35, 55, '35-54'), (55, 200, '55 and over')]
    cells = pd.concat(ctx['pool_cells'])
    mix = pd.Series(w[dep], index=df['cps_year'].to_numpy()[dep]).groupby(level=0).sum()
    mix = mix / mix.sum()
    rows = []
    for lo, hi, lab in bands:
        m = dep & (a >= lo) & (a < hi)
        c = cells[(cells.age >= lo) & (cells.age < hi)]
        r = [k for k, (rl, rh) in RANGE_AGES.items() if rl <= lo < rh][0]
        tot = cells[cells.range == r].groupby('cps_year')['weight'].sum()
        pool_share = sum(mix.get(y, 0) * c[(c.cps_year == y)]['weight'].sum() / tot[y] for y in tot.index)
        pool_men = sum(mix.get(y, 0) * c[(c.cps_year == y) & (c.sex == 1)]['weight'].sum() / tot[y] for y in tot.index)
        rows.append({'age': lab, 'range': common.AGE_LABELS[r], 'file (millions)': w[m].sum() / 1e6,
                     'file share of its range (%)': 100 * w[m].sum() / w[dep & (df['age_range'].to_numpy() == r)].sum(),
                     'CPS pool share of its range (%)': 100 * pool_share,
                     'file men, share of the age (%)': 100 * w[m & (s == 1)].sum() / w[m].sum() if w[m].sum() else np.nan,
                     'CPS pool men, share of the age (%)': 100 * pool_men / pool_share if pool_share else np.nan})
    lines = [f'Dependent filers in the file: {w[dep].sum() / 1e6:.2f} million, {100 * w[dep & (s == 1)].sum() / w[dep].sum():.1f}% '
             f'men. The CPS pool is the year mix of the records\' CPS years.']
    soi = os.path.join(common.RAW['soi_mirror'], 'bysize_dependent_returns.csv')
    if os.path.exists(soi):
        d = pd.read_csv(soi)
        d = d[(d.tax_year == ctx['year']) & (d.row_label == 'All returns') & (d.item == 'number of returns')]
        if len(d):
            lines.append(f'SOI Table 1.7, {ctx["year"]}: {float(d.value.iloc[0]) / 1e6:.2f} million dependent returns '
                         '(the count is a target; SOI publishes no ages for them).')
    return [ctx['dependent filer pools'], pd.DataFrame(rows)], lines


def check_child_credit(df, w, ctx):
    """Dependents flagged for the child credit, against the Census population under the age limit and SOI's count of
    children on returns claiming the additional child tax credit."""
    y, law = ctx['year'], ctx['ctc']['law_under_age']
    ages = df[DEP_AGES].to_numpy(float)
    flag = df[['dep_ctc1', 'dep_ctc2', 'dep_ctc3']].to_numpy() == 1
    exists = ages >= 0
    filer = df['filer'].to_numpy() == 1
    elig = flag & (ages < law)
    rows = []
    for lab, m in [('dependents (at most 3 per unit)', exists), ('dependents under 17', exists & (ages < 17)),
                   ('dependents under 17 flagged', flag & (ages < 17)), ('dependents aged 17', exists & (ages == 17)),
                   ('dependents aged 17 flagged', flag & (ages == 17)),
                   (f'children eligible under {y} law (flagged, under {law})', elig)]:
        rows.append({'count (millions)': lab, 'all units': (w[:, None] * m).sum() / 1e6,
                     'filers': (w[filer, None] * m[filer]).sum() / 1e6})
    anyc = elig.any(1)
    rows.append({'count (millions)': 'units with an eligible child', 'all units': w[anyc].sum() / 1e6,
                 'filers': w[anyc & filer].sum() / 1e6})
    rows.append({'count (millions)': 'n_dep_ctc, the PUF\'s child credit children (2015 law, at most 3)',
                 'all units': (w * df['n_dep_ctc'].to_numpy()).sum() / 1e6,
                 'filers': (w[filer] * df['n_dep_ctc'].to_numpy()[filer]).sum() / 1e6})
    pop, py = table_for_year('census_population.csv', y)
    kids = pop[pop.age < law]['population'].sum() / 1e6
    lines = [f'Census population under {law}, July {py}: {kids:.2f} million (an upper bound: some children are '
             'nobody\'s dependent, or have no number, or fail another test).']
    a = table('soi_actc_children.csv')
    if y in set(a.year):
        r = a[a.year == y].iloc[0]
        lines.append(f'SOI Pub 4801 {y}, Schedule 8812 line 4: {r.actc_children / 1e6:.2f} million children on '
                     f'{r.actc_returns / 1e6:.2f} million returns claiming the additional child tax credit (a lower '
                     'bound: returns with only the nonrefundable credit are not counted). SOI publishes no count of all '
                     'the credit\'s children for the year; the comparison that matters comes with the calculator.')
    lines.append(f'Share of units with dependents under 17 whose count of them exceeds n_dep_ctc (start weights): '
                 f'{100 * ctx["ctc"]["share_17_not_eligible"]:.2f}%; 17-year-olds are flagged with one minus it.')
    return [pd.DataFrame(rows)], lines


def check_deaths(df, w, ctx):
    """Expected deaths by sex and age band, against SSA's death rates applied to the Census population."""
    P = ctx['deaths'].copy()
    P['w'] = w[P.rec]
    y = ctx['year']
    bands = [(0, 25, 'under 25'), (25, 35, '25-34'), (35, 45, '35-44'), (45, 55, '45-54'), (55, 65, '55-64'),
             (65, 75, '65-74'), (75, 80, '75-79'), (80, 200, '80 and over')]
    pop, py = table_for_year('census_population.csv', y)
    q_arr, ly = life_table_q(y, 85)
    rows = []
    for s, sl in [(1, 'men'), (2, 'women')]:
        ps = pop[pop.sex == s].set_index('age')['population']
        ssa_deaths = ps * q_arr[s, np.minimum(ps.index.to_numpy(int), 85)]
        for lo, hi, lab in bands:
            m = (P.sex == s) & (P.age >= lo) & (P.age < hi)
            people, deaths = P.w[m].sum(), (P.w * P.q)[m].sum()
            at_ssa = (P.w * P.q_ssa)[m].sum()
            cp = ps[(ps.index >= max(lo, 18)) & (ps.index < hi)].sum() if hi > 18 else 0.0
            cd = ssa_deaths[(ssa_deaths.index >= max(lo, 18)) & (ssa_deaths.index < hi)].sum() if hi > 18 else 0.0
            rows.append({'sex': sl, 'age': lab, 'file people (millions)': people / 1e6,
                         'file expected deaths (thousands)': deaths / 1e3,
                         'file deaths at SSA rates (thousands)': at_ssa / 1e3,
                         'income and marital layers / SSA rates': deaths / at_ssa,
                         'file deaths per 1,000': 1e3 * deaths / people,
                         'population 18+ (millions)': cp / 1e6, 'SSA deaths, population 18+ (thousands)': cd / 1e3,
                         'SSA deaths per 1,000': 1e3 * cd / cp if cp else np.nan})
    t = pd.DataFrame(rows)
    tot = t[[c for c in t if 'millions' in c or 'thousands' in c]].sum()
    lines = [f'SSA period life table {ly} (2024 Trustees Report); Census population of July {py}, ages 18 and over in '
             'each band (the under-25 row compares the file\'s heads and spouses, dependent filers included, with '
             'everyone aged 18-24). The file counts heads and spouses only: dependents of 18 and over and people in '
             'group quarters are not its people, so the file\'s people and deaths are below the population\'s; the '
             'rates per 1,000 compare like with like.',
             f'All ages: file {tot["file people (millions)"]:.1f} million people, {tot["file expected deaths (thousands)"]:,.0f} '
             f'thousand expected deaths ({tot["file deaths at SSA rates (thousands)"]:,.0f} thousand at SSA\'s rates without '
             f'the income and marital layers); population 18+ {tot["population 18+ (millions)"]:.1f} million, SSA deaths '
             f'{tot["SSA deaths, population 18+ (thousands)"]:,.0f} thousand.']
    return [t], lines


def check_accruals(df, w, ctx):
    """Each asset's yearly unrealized gain, against Z.1's holding gains."""
    rate = ctx['accrual rates']
    rows = []
    for k, col in [('equities', 'value.equities'), ('pass_throughs', 'value.pass_throughs'), ('primary_home', 'value.primary_home'),
                   ('other_home', 'value.other_home'), ('re_fund', 'value.re_fund'), ('dc', 'value.dc'), ('trusts', 'value.trusts')]:
        v, a = (w * df[col].to_numpy(float)).sum(), (w * df[f'accruals.{k}'].to_numpy(float)).sum()
        rows.append({'asset': k, 'file value ($ billion)': v / 1e9, 'rate (%)': 100 * a / v if v else np.nan,
                     'file yearly gain ($ billion)': a / 1e9})
    t = pd.DataFrame(rows)
    z = table('z1_revaluation_rates.csv')
    z = z[z.year == ctx['year']].set_index('asset')
    comp = []
    if len(z):
        for lab, keys, zk in [('stocks (corporate equities)', ['equities'], ['equities']),
                              ('stocks (corporate equities and mutual funds)', ['equities'], ['equities', 'mutual_funds']),
                              ('businesses (noncorporate equity)', ['pass_throughs'], ['pass_throughs']),
                              ('real estate (home, other homes, other real estate)',
                               ['primary_home', 'other_home', 're_fund'], ['real_estate'])]:
            fv = t[t.asset.isin(keys)][['file value ($ billion)', 'file yearly gain ($ billion)']].sum()
            zz = z.loc[zk]
            comp.append({'asset': lab, 'file value ($ billion)': fv.iloc[0],
                         'Z.1 held, end of year before ($ billion)': zz.held_end_of_year_before_millions.sum() / 1e3,
                         'Z.1 held, end of year ($ billion)': zz.held_end_of_year_millions.sum() / 1e3,
                         'file yearly gain ($ billion)': fv.iloc[1],
                         'Z.1 holding gain in the year ($ billion)': zz.revaluation_millions.sum() / 1e3,
                         'file / Z.1 gain': fv.iloc[1] / (zz.revaluation_millions.sum() / 1e3)})
    lines = [f'Rates: {rate["source"]}. The file\'s yearly gain is its value times the rate, so its gap from Z.1\'s is '
             'the gap in the amount held. Z.1 counts households and nonprofit organizations; the SCF counts '
             'households, and values its own stocks and funds (mutual funds included) at the stocks rate, as production. '
             'Retirement accounts and trusts have no Z.1 line to compare.']
    return [t, pd.DataFrame(comp)], lines


def check_basis(df, w, ctx):
    """Each asset's value, unrealized gain and basis, and the records whose drawn gain was held to the value."""
    rows = []
    for k in ['equities', 'pass_throughs', 'primary_home', 'other_home', 're_fund']:
        b = df[f'basis.{k}'].to_numpy(float)
        val = df[f'value.{k}'].to_numpy(float)
        rows.append({'asset': k, 'value ($ billion)': (w * val).sum() / 1e9,
                     'unrealized gain ($ billion)': (w * (val - b)).sum() / 1e9, 'basis ($ billion)': (w * b).sum() / 1e9,
                     'units with a negative basis (millions, should be 0)': w[b < 0].sum() / 1e6})
    return [pd.DataFrame(rows), ctx['basis capped']], [
        'basis = value - the SCF\'s unrealized gain (the gain on other real estate split by value), the gain first held '
        'to no more than the value so a basis is never below 0. The second table counts the records where the drawn gain '
        'exceeded the value and the gain removed (the gain and the value are drawn separately). A basis can still be '
        'below 0 where the drawn value itself is negative (other real estate in some records), which the rule does '
        'not touch.']


def check_holding(df, w, ctx):
    """Long-term gains and losses by holding-period group, against SOCA's shares and the regression's ratio of basis
    to sales price."""
    M = ctx['holding']['model']
    grp = ctx['holding']['group']
    kg, h = df['kg_lt'].to_numpy(float), df['kg_lt_years_held'].to_numpy(float)
    b = df['kg_lt_basis'].to_numpy(float)
    rows = []
    gain, loss = kg > 0, kg < 0
    G, L = (w * kg)[gain].sum(), -(w * kg)[loss].sum()
    for j, lab in enumerate(M['groups']):
        mg, ml = gain & (grp == j), loss & (grp == j)
        sales = (w * (b + kg))[mg].sum()
        rows.append({'holding period': lab, 'SOCA share of gain dollars (%)': 100 * M['pi_g'][j],
                     'file share of gain dollars (%)': 100 * (w * kg)[mg].sum() / G,
                     'file gains ($ billion)': (w * kg)[mg].sum() / 1e9,
                     'file mean years held': (w * h)[mg].sum() / w[mg].sum() if w[mg].sum() else np.nan,
                     'basis / sales at the group\'s length (regression)': M['pred'][j],
                     'file basis / sales': (w * b)[mg].sum() / sales if sales else np.nan,
                     'SOCA share of loss dollars (%)': 100 * M['pi_l'][j],
                     'file share of loss dollars (%)': 100 * -(w * kg)[ml].sum() / L})
    lines = [f'Long-term gains: {w[gain].sum() / 1e6:.2f} million units, ${G / 1e9:,.1f} billion, basis '
             f'${(w * b)[gain].sum() / 1e9:,.1f} billion; losses: {w[loss].sum() / 1e6:.2f} million units, '
             f'${L / 1e9:,.1f} billion, basis ${(w * b)[loss].sum() / 1e9:,.1f} billion. The group is drawn unconditionally '
             'with SOCA\'s shares, so the file\'s shares differ only by chance and by the tilt.']
    c = ctx['holding capped']
    lines.append(f'Each period is held to at most the older adult\'s age less 18 (at least 1 year): {c["records"]:,} of '
                 f'{c["long-term records"]:,} records with a long-term gain or loss changed ({c["units"] / 1e6:.2f} of '
                 f'{c["units with long-term"] / 1e6:.2f} million units at the start\'s weights); {c["under 19 (cap 1 year)"]:,} '
                 f'are under 19; the longest period fell from {c["longest before"]:.0f} to {c["longest after"]:.0f} years.')
    return [pd.DataFrame(rows)], lines


def check_blindness(df, w, ctx):
    """Blind people in the file by age, filers and all units, against Publication 4801's blind boxes on all returns,
    at the start's weights and at the weights w."""
    filer = df['filer'].to_numpy() == 1
    a1, _ = primary_age_sex(df)
    a2 = df['age2'].to_numpy()
    b1, b2 = df['blind1'].to_numpy() == 1, df['blind2'].to_numpy() == 1
    rows = []
    for lo, hi, lab in [(0, 26, 'under 26'), (26, 45, '26-44'), (45, 65, '45-64'), (65, 75, '65-74'), (75, 200, '75 and over'),
                        (0, 200, 'all ages')]:
        m1, m2 = (a1 >= lo) & (a1 < hi), (a2 >= lo) & (a2 < hi) & has_spouse(df)
        rows.append({'age': lab, 'primary filers, filers (millions)': w[m1 & filer].sum() / 1e6,
                     'blind primary filers, filers (thousands)': w[m1 & filer & b1].sum() / 1e3,
                     'blind share, primary filers (%)': 100 * w[m1 & b1].sum() / max(w[m1].sum(), 1),
                     'spouses, filers (millions)': w[m2 & filer].sum() / 1e6,
                     'blind spouses, filers (thousands)': w[m2 & filer & b2].sum() / 1e3,
                     'blind share, spouses (%)': 100 * w[m2 & b2].sum() / max(w[m2].sum(), 1),
                     'blind, non-filers (thousands)': (w[m1 & ~filer & b1].sum() + w[m2 & ~filer & b2].sum()) / 1e3})
    p_rows, py = table_for_year('pub4801_blind_boxes.csv', ctx['year'])
    r = p_rows.iloc[0]
    info = ctx['blind']
    lines = [f'SOI Publication 4801, {py}, all returns: {r.primary_blind / 1e3:,.1f} thousand "you are blind" boxes and '
             f'{r.spouse_blind / 1e3:,.1f} thousand "spouse is blind" boxes. The file\'s blind filers before reweighting '
             f'(the start\'s weights, which the rule\'s factors are set on): {info["primary"]["drawn, filers"] / 1e3:,.1f} '
             f'thousand primary filers and {info["spouse"]["drawn, filers"] / 1e3:,.1f} thousand spouses; after: '
             f'{w[filer & b1].sum() / 1e3:,.1f} thousand and {w[filer & b2].sum() / 1e3:,.1f} thousand.',
             f'The rule: the 2015 PUF\'s blind rate by age range (puf_blind_rates.csv) times a factor of '
             f'{info["primary"]["factor"]:.3f} for primary filers and {info["spouse"]["factor"]:.3f} for spouses on '
             'married-joint returns; non-filers drawn by the same rule and not counted against the boxes.']
    return [pd.DataFrame(rows)], lines


def check_qbi(df, w, ctx):
    """The QBI wages and service flags by group, from impute's table."""
    q = ctx['qbi']
    final = {'cf': df['wagebill_sole_prop'].to_numpy(float), 'ps': df['wagebill_part'].to_numpy(float) + df['wagebill_scorp'].to_numpy(float)}
    return [q['table']], [
        (f'A group\'s wages are its drawn number times a scalar set on the start\'s weights so that the file\'s wages equal the IRS total. '
         if q['totals'] else f'A group\'s wages are its drawn number times the {q["base_year"]} scalar times average wages growth since, {q["factor"]:.4f}; no IRS total. ')
        + f'The chance of a specified service for '
        f'"no industry code" is {q["c_other"]:.4f}. Table: start weights. At the weights here (after the tilt) the file\'s wages are '
        + ' and '.join(f'${(w * final[k]).sum() / 1e9:,.1f} billion ({k})' for k in final)
        + '; no target holds them.']


def check_parents(df, w, ctx):
    """The mean parents' rank by own rank, against the mean the mobility matrix gives."""
    child = ctx['child_rank']
    par = df['parent_rank'].to_numpy()
    rows_m = mobility_rows()
    mean_given = (rows_m * np.arange(1, 101)).sum(1) / rows_m.sum(1)
    rows = []
    for lo, hi in [(10, 10), (11, 20), (21, 30), (31, 40), (41, 50), (51, 60), (61, 70), (71, 80), (81, 90), (91, 100)]:
        m = (child >= lo) & (child <= hi)
        rows.append({'own rank': f'{lo}' if lo == hi else f'{lo}-{hi}', 'units (millions)': w[m].sum() / 1e6,
                     'file mean parents\' rank': (w * par)[m].sum() / w[m].sum(),
                     'matrix mean parents\' rank': (w[m] * mean_given[child[m] - 10]).sum() / w[m].sum()})
    return [pd.DataFrame(rows)], ['Own rank on the start\'s weights (rank 10 is the bottom 10%); the matrix column is '
                                  'the mean the draw aims at, so this checks the draw, not the method.']


def check_amt_nol_cap(df, w, ctx):
    """The AMT net operating loss adjustment before and after it was held to the loss."""
    drawn, held = df['amt_nols_drawn'].to_numpy(float), df['amt_nols'].to_numpy(float)
    loss = nol(df)
    filer = df['filer'].to_numpy() == 1
    cut = held < drawn
    rows = []
    for lab, m in [('filers', filer), ('non-filers', ~filer), ('all units', np.ones(len(df), bool))]:
        rows.append({'units': lab, 'records changed': int((cut & m).sum()),
                     'records changed with no loss': int((cut & m & (loss == 0)).sum()),
                     'units changed (millions)': w[cut & m].sum() / 1e6,
                     'units with amt_nols above 0, drawn (millions)': w[m & (drawn > 0)].sum() / 1e6,
                     'units with amt_nols above 0, held (millions)': w[m & (held > 0)].sum() / 1e6,
                     'amt_nols drawn ($ billion)': (w * drawn)[m].sum() / 1e9,
                     'amt_nols held ($ billion)': (w * held)[m].sum() / 1e9,
                     'removed ($ billion)': (w * (drawn - held))[m].sum() / 1e9})
    c = ctx['amt cap']
    return [pd.DataFrame(rows)], [
        'amt_nols (PUF P60100) held to at most the record\'s net operating loss, the negative part of '
        'other_agi_remainder (other income); 0 where the record has no loss; a negative amt_nols is left as drawn. '
        'Both in target-year dollars (amt_nols grown by AGI per return, growth.yaml). Weights after the tilt; at the start\'s '
        f'weights the rule changed {c["records"]:,} records ({c["units"] / 1e6:.3f} million units) and removed '
        f'${c["removed"] / 1e9:,.1f} billion.']


def check_placeholders(df, w, ctx):
    """An empty section, kept so that the sections of non_micro_checks.md keep their numbers."""
    return [pd.DataFrame([])], ['Empty, so that the tables before it keep their numbers.']


CHECKS = [('Dependent filers\' exact age and sex', check_dependent_filers),
          ('Child tax credit eligibility', check_child_credit),
          ('Death probabilities: expected deaths against SSA', check_deaths),
          ('Yearly unrealized gains against Z.1 holding gains', check_accruals),
          ('Cost basis of each asset', check_basis),
          ('Holding period and basis of long-term gains against SOCA', check_holding),
          ('Blindness against Publication 4801\'s blind boxes', check_blindness),
          ('QBI service status and wage bill', check_qbi),
          ('Parents\' income rank', check_parents),
          ('AMT net operating loss adjustment held to the loss', check_amt_nol_cap),
          ('Placeholders', check_placeholders)]


def checks(df, year, w, ctx):
    """Every item's check against published figures, on the weights w (after the reweighting). ctx is impute's
    context. Returns a list of (title, [tables], [lines])."""
    w = np.asarray(w, float)
    ctx['year'] = year
    return [(title, *f(df, w, ctx)) for title, f in CHECKS]


def context_to_save(ctx):
    """impute's context in a form pickle can write, for checks run in another process (tilt.py finish). The
    holding-period model keeps its numbers and loses its functions; the checks read only the numbers."""
    out = dict(ctx)
    if 'holding' in out:
        out['holding'] = {**out['holding'], 'model': {k: v for k, v in out['holding']['model'].items() if not callable(v)}}
    return out


def write_checks(sections, folder, year):
    """Writes non_micro_checks.md (every table) and one CSV per table to folder. Returns the page's lines."""
    text = [f'# The non-microdata imputations: checks, {year}', '',
            f'Weights after the tilt. Counts in millions, dollars in nominal {year} dollars. Reported only.', '']
    for i, (title, tables, lines) in enumerate(sections, 1):
        text += [f'## {i}. {title}', '']
        for j, t in enumerate(tables):
            text += [t.to_markdown(index=False, floatfmt=',.3f'), '']
            t.to_csv(os.path.join(folder, f'non_micro_check_{i}{"abcdefg"[j]}.csv'), index=False)
        text += [f'- {x}' for x in lines] + ['']
    open(os.path.join(folder, 'non_micro_checks.md'), 'w').write('\n'.join(text))
    return text
