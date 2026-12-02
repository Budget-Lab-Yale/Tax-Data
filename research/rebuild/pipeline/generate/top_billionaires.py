"""The billionaires. Above $1 billion of net worth the file is the Forbes list; below it, the SCF.

build_billionaires turns the year's Forbes list into tax units of weight 1. It splits each unit's wealth into public
stock, private business and real estate. Each rank group gets the income per dollar of wealth found by the IRS study of
Balkir, Saez, Yagan and Zucman (2025), and that income is split into tax items in the proportions of the top returns
(the "item mix"). redraw_balance_sheets draws again the SCF items of every generated record with $1 billion or more of
net worth, and keeps the first try below $1 billion. FEATURES.md, "The top of the file", describes the method.
"""
import os

import numpy as np
import pandas as pd

from shared import common
from shared import dollars as D

S = common.SETTINGS['tilt']['top']
RES = os.path.join(common.RESOURCES, 'top')
ID_BASE = 95_000_000             # the billionaires' record ids; Part A's records start at 90,000,000 (id_block)
TOP_AGE = 80                      # the file's top age (age1, age2): 80 means 80 and over
# The rank groups, by number of tax units: the IRS study's top 0.00005% and next 0.00015% of tax units. The units
# below them form a third group, 'rest'.
GROUPS = [('top', 92), ('next', 276)]

# The kinds of income, and the holdings by which each is shared out among a rank group's units.
KINDS = {'gains': ('public'), 'dividends': ('public'), 'txbl_int': ('total'), 'exempt': ('total'),
         'business profits': ('private'), 'business losses': ('private'), 'rent profits': ('total'),
         'rent losses': ('total'), 'estate': ('total'), 'other income': ('total'), 'wages and pensions': ('total')}
# Items beyond the kinds of income, set at their ratio to AGI in the item mix.
RATIO_ITEMS = ['salt_inc_sales', 'salt_prop', 'ftc', 'amt_ftc', 'gbc', 'prior_yr_cred', 'other_item_exp',
               'other_misc_exp', 'tax_prep_exp', 'part_se', 'se_tax_ded', 'se_health', 'keogh_contr']
# Items set to zero, with the reason (for the report).
ZERO_ITEMS = {
    'gross_ss': 'not market income; capped per person, so not scaled with income',
    'nontxbl_pens_dist': 'the IRS study\'s pensions are the taxable amounts on the return',
    'ui': 'none', 'alimony': 'none', 'alimony_exp': 'none',
    'trad_contr_ira': 'capped, negligible', 'sl_int_ded': 'phased out', 'ed_exp': 'phased out',
    'tuition_ded': 'phased out', 'hsa_contr': 'capped, negligible', 'early_penalty': 'none', 'med_exp': 'none',
    'casualty_exp': 'none', 'job_exp': 'none', 'first_mort_int': 'no home, no debt',
    'aoc_exp': 'phased out', 'llc_exp': 'phased out', 'old_cred': 'none', 'savers_cred': 'phased out',
    'res_energy_cred': 'none', 'other_nonref': 'none', 'net_ptc': 'none', 'excess_ptc': 'none',
    'recapture_tax': 'none', 'ira_penalty': 'none', 'amt_nols': 'net operating losses left out',
    'dpad': 'repealed after 2017', 'farm_rent': 'none', 'sche_other': 'none', 'care_exp': 'none',
    'auto_int_exp': 'no debt', 'elective_deferrals': 'none', 'tips_primary': 'none', 'tips_spouse': 'none',
    'ot_primary': 'none', 'ot_spouse': 'none'}


# ---- The list as tax units ----

def wealth_parts(p):
    """Each person's net worth in three parts. Public holdings are the public share times net worth; where the share
    is unknown, the rank group's wealth-weighted average share is used. The rest is private: real estate when Forbes's
    industry is real estate, otherwise a private business. Returns p with the parts, and which people's share is
    known."""
    p = p.copy()
    known = p['public_share'].notna()
    avg = (p[known].assign(x=lambda d: d.public_share * d.net_worth).groupby('group')['x'].sum()
           / p[known].groupby('group')['net_worth'].sum())
    p['public_share_used'] = p['public_share'].fillna(p['group'].map(avg))
    assert p['public_share_used'].notna().all(), 'a rank group with no known public share'
    p['public'] = p['public_share_used'] * p['net_worth']
    p['private'] = p['net_worth'] - p['public']
    p['private_re'] = np.where(p['real_estate'], p['private'], 0.0)
    p['private_pt'] = p['private'] - p['private_re']
    return p, known


def list_for_year(year):
    """The list for a tax year and how it is used. Returns ('list', the year's own list, year) in a year with a list;
    ('grown', None, the last list's year) after the last list, in which case the caller grows the last list
    (grow_list); and (None, None, None) otherwise."""
    lst = read_list(year)
    if lst is not None:
        return 'list', lst, year
    last = max((int(y) for y in S['billionaire_lists']), default=None)
    if last is not None and year > last:
        return 'grown', None, last
    return None, None, None


def grow_list(lst, s, t, factor):
    """The list of year s carried to year t. Each person's net worth is split into its three parts as
    build_billionaires splits it, and each part is grown by factor, a pair (factor, description). The public share
    becomes the grown public part over grown net worth, and ages are raised by t - s. Income is not carried;
    build_billionaires computes it from the grown wealth."""
    units, people = tax_units(lst)
    p = people_attributes(people)
    p, _ = wealth_parts(p)
    f = {k: factor for k in ('public', 'private_pt', 'private_re')}
    grown = {k: p[k].to_numpy(float) * f[k][0] for k in f}
    nw = grown['public'] + grown['private_pt'] + grown['private_re']
    by_uri = pd.DataFrame({'uri': p['uri'].to_numpy(), 'nw': nw, 'share': grown['public'] / nw}).set_index('uri')
    out = lst.copy()
    assert out['uri'].isin(by_uri.index).all()
    out['net_worth_list'] = out['net_worth']
    out['net_worth'] = np.round(out['uri'].map(by_uri['nw']).to_numpy(float))
    out['public_share_later'] = out['uri'].map(by_uri['share']).to_numpy(float)
    age = pd.to_numeric(out['age'], errors='coerce')
    out['age'] = (age + (t - s)).astype('Int64')
    out.attrs['growth'] = {k: v for k, v in f.items()}
    return out


def read_list(year):
    """The year's Forbes list (settings tilt.top.billionaire_lists gives the file in resources/top for each year), or
    None."""
    name = S['billionaire_lists'].get(str(year))
    if not name:
        return None
    lst = pd.read_csv(os.path.join(RES, name), keep_default_na=False, na_values={'net_worth': [''], 'age': ['']})
    assert lst['uri'].is_unique and (lst['net_worth'] >= 1e9).all(), f'{name}: duplicate entries or one below $1 billion'
    return lst


def tax_units(lst):
    """The list's entries as tax units. Spouses listed separately are joined into one joint return, with their net
    worth added and the richer as the primary filer. Every other entry is one unit. Each person keeps a row in the
    people table, with the unit's id. Returns the units and the people. The units are ranked by net worth (ties by
    Forbes rank, then by uri), and each is given its rank group."""
    p = lst.copy()
    p['person'] = 1
    pair = p['joint_with'] != ''
    assert set(p.loc[pair, 'joint_with']) <= set(p['uri']), 'a spouse not on the list'
    # The primary filer of a pair is the richer; between equals, the one whose uri sorts first.
    other = p.set_index('uri')['net_worth']
    richer = np.where(pair, (p['net_worth'] > p['joint_with'].map(other).fillna(-1)) |
                      ((p['net_worth'] == p['joint_with'].map(other).fillna(-1)) & (p['uri'] < p['joint_with'])), True)
    p['unit_uri'] = np.where(richer, p['uri'], p['joint_with'])
    p.loc[~richer, 'person'] = 2
    u = p.groupby('unit_uri', sort=False).agg(net_worth=('net_worth', 'sum'), forbes_rank=('forbes_rank', 'min'),
                                             people=('uri', 'size')).reset_index()
    assert (u['people'] <= 2).all()
    u = u.sort_values(['net_worth', 'forbes_rank', 'unit_uri'], ascending=[False, True, True], kind='stable')
    u['unit_rank'] = np.arange(1, len(u) + 1)
    edges = np.cumsum([n for _, n in GROUPS])
    u['group'] = np.select([u['unit_rank'] <= edges[0], u['unit_rank'] <= edges[1]], [GROUPS[0][0], GROUPS[1][0]],
                           'rest')
    p = p.merge(u[['unit_uri', 'unit_rank', 'group']], on='unit_uri', how='left', validate='many_to_one')
    return u.reset_index(drop=True), p


# ---- The IRS study's amounts for each rank group ----

def bsyz_groups():
    """For each rank group, per tax unit in dollars: wealth, fiscal income and the kinds of income, from the IRS
    study's Table 1. The top group takes the top 0.00005% column. The next group takes (4 x top 0.0002% - top
    0.00005%) / 3, which follows from the widths of the two percentile groups. The rest take the next group's figures,
    an extrapolation. The kinds add up to fiscal income: business losses are net business income less positive
    business income, and rental profits are net rental income plus royalties less rental losses."""
    t = pd.read_csv(os.path.join(RES, 'irs_wealth_groups_2018_2020.csv')).set_index('item')
    cols = {'top': t['top_00005pct'] * 1e3, 'next': (4 * t['top_0002pct'] - t['top_00005pct']) / 3 * 1e3}
    out = {}
    for g, a in cols.items():
        k = {'gains': a['realized_capital_gains'], 'dividends': a['dividends'], 'txbl_int': a['txbl_int'],
             'exempt': a['exempt_int'], 'business profits': a['positive_business_income'],
             'business losses': a['business_income'] - a['positive_business_income'],
             'rent losses': a['negative_rental_income'],
             'rent profits': a['rental_income'] + a['royalties'] - a['negative_rental_income'],
             'estate': a['estate_and_trust_income'], 'other income': a['other_income_excl_nols'],
             'wages and pensions': a['wages_and_pensions']}
        fiscal = (a['wages_and_pensions'] + a['realized_capital_gains'] + a['dividends'] + a['txbl_int']
                  + a['exempt_int'] + a['rental_income'] + a['estate_and_trust_income'] + a['royalties']
                  + a['business_income'] + a['other_income_excl_nols'])
        assert abs(sum(k.values()) - fiscal) < 1e-6 * abs(fiscal)
        out[g] = {'wealth': a['wealth'], 'fiscal': fiscal, 'kinds': k, 'agi': a['agi'],
                  'partnership profits': a['positive_partnership_income'], 'scorp profits': a['positive_scorp_income'],
                  'partnership losses': -a['negative_partnership_income'], 'scorp losses': -a['negative_scorp_income'],
                  'gifts': a['current_charitable_contributions'], 'gifts deducted': a['charitable_contributions_deducted'],
                  'federal income and payroll tax': a['federal_individual_income_and_fica_taxes'],
                  'units': a['tax_units']}
    out['rest'] = out['next']
    return out


# ---- The item mix of the top returns ----

def _share(num, den, fallback):
    """num / den, or fallback when den is not above zero."""
    return float(num / den) if den > 0 else fallback


def item_mix(df, w, notes):
    """The item mix: the split of each kind of income into tax items, the other items' ratios to AGI, the cash share
    of gifts, the workers per dollar and industry of each kind of business, consumption, and work. It is taken from
    the mix group, weighted by w. The mix group is Part A's rebuilt returns with $100 million or more of AGI where
    there are any; otherwise the generated filers with AGI of at least stand_in_agi (target-year dollars); and if those
    are too few, the top 0.01% of filers by AGI. Returns the mix and a description of the group."""
    agi = D.agi(df)
    filer = df['filer'].to_numpy() == 1
    hidden = df['synthetic_top'].to_numpy() == 1
    bil = df['billionaire'].to_numpy() == 1
    line = float(S['stand_in_agi'])
    if hidden.any():
        g = hidden & (df['hidden_group'].to_numpy() == 3)
        what = (f"Part A's rebuilt returns of the over-$100-million aggregate record (hidden_group 3; {int(g.sum())} "
                f"records, in target-year dollars, weighted by their starting weights)")
    else:
        g = filer & ~bil & ~hidden & (agi >= line)
        what = (f"STAND-IN: the generated filers with AGI of ${line / 1e6:,.0f} million or more in target-year dollars "
                f"({int(g.sum())} records; weighted by the generation weights)")
        if g.sum() < int(S['stand_in_min_records']):
            o = np.argsort(-agi[filer & ~bil & ~hidden], kind='stable')
            idx = np.flatnonzero(filer & ~bil & ~hidden)[o]
            cum = np.cumsum(w[idx])
            g = np.zeros(len(df), bool)
            g[idx[cum <= 1e-4 * w[filer].sum()]] = True
            what = f'STAND-IN: the top 0.01% of generated filers by AGI ({int(g.sum())} records)'
    assert g.sum() >= 10, f'the item mix group has {int(g.sum())} records'
    x = df.loc[g]
    ww = w[g]
    tot = lambda c: float((ww * x[c].to_numpy(float)).sum())
    pos = lambda c: float((ww * np.maximum(x[c].to_numpy(float), 0)).sum())
    neg = lambda c: float((ww * np.maximum(-x[c].to_numpy(float), 0)).sum())
    m = {}
    line13 = sum(tot(c) for c in D.KG_PIECES)
    m['gains'] = {c: _share(tot(c), line13, 1.0 if c == 'kg_lt' else 0.0) for c in D.KG_PIECES}
    m['kg_1250 per kg_lt'] = _share(tot('kg_1250'), pos('kg_lt'), 0.0)
    m['kg_collect per kg_lt'] = _share(tot('kg_collect'), pos('kg_lt'), 0.0)
    m['div_pref share'] = _share(tot('div_pref'), tot('div_pref') + tot('div_ord'), 1.0)
    wp = {c: pos(c) for c in ['wages', 'txbl_pens_dist', 'txbl_ira_dist']}
    m['wages and pensions'] = {c: _share(v, sum(wp.values()), 1.0 if c == 'wages' else 0.0) for c, v in wp.items()}
    # Business profits and losses. The mix gives the Schedule C and farm share and the split within partnerships and
    # within S corporations. The split between partnerships and S corporations comes from the IRS study
    # (build_billionaires).
    prof = {'part_passive': tot('part_passive'), 'part_active': tot('part_active'),
            'scorp_passive': tot('scorp_passive'), 'scorp_active': tot('scorp_active'),
            'sole_prop': pos('sole_prop'), 'farm': pos('farm')}
    loss = {'part_passive_loss': tot('part_passive_loss'), 'part_active_loss': tot('part_active_loss'),
            'part_179': tot('part_179'), 'scorp_passive_loss': tot('scorp_passive_loss'),
            'scorp_active_loss': tot('scorp_active_loss'), 'scorp_179': tot('scorp_179'),
            'sole_prop': neg('sole_prop'), 'farm': neg('farm')}
    m['schedule C and farm share of profits'] = _share(prof['sole_prop'] + prof['farm'], sum(prof.values()), 0.0)
    m['schedule C and farm share of losses'] = _share(loss['sole_prop'] + loss['farm'], sum(loss.values()), 0.0)
    # The weighted share of the group's returns with a Schedule C or farm profit, and with a loss. Only that share of
    # the billionaires holds one (build_billionaires).
    cf = x['sole_prop'].to_numpy(float) + x['farm'].to_numpy(float)
    m['holders of schedule C and farm profits'] = float(ww[cf > 0].sum() / ww.sum())
    m['holders of schedule C and farm losses'] = float(ww[cf < 0].sum() / ww.sum())
    part = lambda d, keys, first: {k: _share(d[k], sum(d[q] for q in keys), 1.0 if k == first else 0.0) for k in keys}
    m['partnership profits'] = part(prof, ['part_passive', 'part_active'], 'part_active')
    m['scorp profits'] = part(prof, ['scorp_passive', 'scorp_active'], 'scorp_active')
    m['schedule C and farm profits'] = part(prof, ['sole_prop', 'farm'], 'sole_prop')
    m['partnership losses'] = part(loss, ['part_passive_loss', 'part_active_loss', 'part_179'], 'part_active_loss')
    m['scorp losses'] = part(loss, ['scorp_passive_loss', 'scorp_active_loss', 'scorp_179'], 'scorp_active_loss')
    m['schedule C and farm losses'] = part(loss, ['sole_prop', 'farm'], 'sole_prop')
    oth = {c: pos(c) for c in ['other_gains', 'state_ref', 'other_agi_remainder']}
    m['other income'] = {c: _share(v, sum(oth.values()), 1.0 if c == 'other_agi_remainder' else 0.0)
                         for c, v in oth.items()}
    m['char_cash share'] = _share(tot('char_cash'), tot('char_cash') + tot('char_noncash'), 0.5)
    agi_pos = float((ww * np.maximum(agi[g], 0)).sum())
    m['ratio to AGI'] = {c: tot(c) / agi_pos for c in RATIO_ITEMS}
    # QBI: for each kind of business, the outside workers per dollar of positive income, and the industry with the most
    # income.
    kinds = {'cf': {'sole_prop': 1, 'farm': 1},
             'ps': {'part_passive': 1, 'part_active': 1, 'scorp_passive': 1, 'scorp_active': 1}}
    m['workers per dollar'], m['industry'] = {}, {}
    for k, parts in kinds.items():
        inc = np.maximum(sum(s * x[p].to_numpy(float) for p, s in parts.items()), 0)
        m['workers per dollar'][k] = _share((ww * x[f'biz_workers_{k}'].to_numpy(float)).sum(), (ww * inc).sum(), 0.0)
        ind = x[f'biz_industry_{k}'].to_numpy()
        by = pd.Series(ww * inc).groupby(ind).sum().drop(index=0, errors='ignore')
        m['industry'][k] = int(by.idxmax()) if len(by) and by.max() > 0 else 8
    m['consumption'] = {c: tot(c) / ww.sum() for c in D.META['cex_amounts']}
    earn = x['wages'].to_numpy(float) > 0
    med = lambda c: float(np.round(common.wquantile(x[c].to_numpy(float)[earn], ww[earn], [0.5])[0])) if earn.any() else 0.0
    m['weeks_primary'], m['hours_primary'] = med('weeks_primary'), med('hours_primary')
    notes.append(f'item mix: {what}')
    return m, what


# ---- The records ----

def people_attributes(people):
    """For each person: age (held to 18 to 80; 65 where missing), sex (1 man, 2 woman; a man where missing), married
    (from the later profiles; married where missing), children, public share (missing where unknown), whether the
    fortune is in real estate, and whether it is self-made."""
    p = people.copy()
    age = pd.to_numeric(p['age'], errors='coerce')
    p['age_used'] = np.clip(np.where(age.isna() | (age < 18) | (age > 100), 65, age), 18, TOP_AGE).astype(int)
    p['sex'] = np.where(p['gender'].astype(str).str.upper() == 'F', 2, 1)
    ms = p['marital_status_later'].astype(str).str.lower()
    p['married_later'] = (ms == '') | ms.str.contains('married')   # "married", "widowed, remarried", or missing
    p['married_later'] &= ~ms.str.contains('^divorced|^widowed$|^single|^separated|^engaged|^in relationship', regex=True)
    p['children'] = pd.to_numeric(p['children_later'], errors='coerce').fillna(0).astype(int)
    p['public_share'] = pd.to_numeric(p['public_share_later'], errors='coerce')
    p['real_estate'] = p['industries'].astype(str).str.contains('Real Estate', case=False)
    p['founder'] = p['self_made'].astype(str).str.lower() == 'true'
    return p


def unit_frame(units, p):
    """One row per tax unit: its wealth parts and accumulated gains summed over its people, and the primary filer's
    and spouse's attributes. Married is set for a pair listed jointly, a couple entry, or a married person in the
    later profiles. A married primary filer listed alone gets a spouse of the same age and the other sex. Dependents
    (at most 3) only where the primary filer is under 45."""
    agg = p.groupby('unit_uri').agg(public=('public', 'sum'), private=('private', 'sum'), private_re=('private_re', 'sum'),
                                    private_pt=('private_pt', 'sum'), gain_public=('gain_public', 'sum'),
                                    gain_private_re=('gain_private_re', 'sum'), gain_private_pt=('gain_private_pt', 'sum'))
    u = units.merge(agg, left_on='unit_uri', right_index=True, how='left', validate='one_to_one')
    assert np.allclose(u['public'] + u['private'], u['net_worth'], rtol=1e-12)
    prim = p[p.person == 1].set_index('unit_uri')
    spou = p[p.person == 2].set_index('unit_uri')
    u = u.join(prim[['uri', 'name', 'age_used', 'sex', 'married_later', 'children', 'couple_entry', 'family_entry']],
               on='unit_uri')
    u = u.join(spou[['uri', 'age_used', 'sex']].add_prefix('sp_'), on='unit_uri')
    u['joint_pair'] = u['sp_uri'].notna()
    u['married'] = (u['joint_pair'] | (u['couple_entry'].astype(str) == 'True') | u['married_later']).astype(int)
    u['age2'] = np.where(u['married'] == 1, np.where(u['joint_pair'], u['sp_age_used'], u['age_used']), -1).astype(int)
    u['sex_spouse'] = np.where(u['married'] == 1, np.where(u['joint_pair'], u['sp_sex'], 3 - u['sex']), 0).astype(int)
    u['n_dep'] = np.where(u['age_used'] < 45, np.minimum(u['children'], 3), 0).astype(int)
    return u


def income_by_kind(u, groups):
    """Each unit's dollars of each kind of income. A rank group's dollars of a kind are its wealth times the IRS
    study's amount of that kind per dollar of wealth. They are shared among the group's units in proportion to the
    holdings named in KINDS. Returns the dollars by kind and a table with one row per rank group."""
    key = {'public': u['public'].to_numpy(float), 'private': u['private'].to_numpy(float),
           'total': u['net_worth'].to_numpy(float)}
    kinds = {k: np.zeros(len(u)) for k in KINDS}
    group_rows = []
    for g, prm in groups.items():
        m = (u['group'] == g).to_numpy()
        if not m.any():
            continue
        Wg = float(u.loc[m, 'net_worth'].sum())
        for k, by in KINDS.items():
            dollars = Wg * prm['kinds'][k] / prm['wealth']
            kk = key[by][m]
            assert kk.sum() > 0, f'group {g}: no {by} holdings to share {k} by'
            kinds[k][m] = dollars * kk / kk.sum()
        group_rows.append({'group': g, 'units': int(m.sum()), 'wealth ($ billion)': Wg / 1e9,
                           'fiscal income ($ billion)': Wg * prm['fiscal'] / prm['wealth'] / 1e9,
                           'ratio of fiscal income to wealth (%)': 100 * prm['fiscal'] / prm['wealth']})
    return kinds, group_rows


def blank_records(df, u, year):
    """The units as records with every column of the file (df's columns) at a default (band -1, stored pick missing,
    numbers 0), then their identity, weight 1, survey years, and people: filing status, dependents, ages, sex and
    Social Security number status."""
    out = pd.DataFrame(index=range(len(u)))
    for c in df.columns:
        if c.endswith('_band'):
            out[c] = -1
        elif c.startswith('u_'):
            out[c] = np.nan
        elif pd.api.types.is_bool_dtype(df[c]):
            out[c] = True
        elif pd.api.types.is_numeric_dtype(df[c]):
            out[c] = 0
        else:
            out[c] = ''
    out['source'], out['year'], out['filer'], out['stratifier'], out['model'] = 'puf', common.PUF_YEAR, 1, 'forbes', 0
    out['weight'], out['agi_group'], out['q_group'], out['label_ok'] = 1.0, -1, -1, True
    out['record_id'] = ID_BASE + u['unit_rank'].to_numpy()
    out['scf_wave'], out['scf_year'] = year, year - 1
    out['hidden_group'] = -1           # the group label of Part A's records: none (-1) on every other record
    for src in ['cex', 'cps', 'sipp']:
        out[f'{src}_year'] = year
    out['married'] = u['married'].to_numpy()
    out['n_dep'] = u['n_dep'].to_numpy()
    out['filing_status'] = np.where(u['married'] == 1, 2, np.where(u['n_dep'] > 0, 4, 1))
    out['n_dep_ctc'], out['n_dep_eitc'] = u['n_dep'].to_numpy(), 0
    age = u['age_used'].to_numpy()
    out['age1'] = age
    out['age_range'] = np.searchsorted([26, 35, 45, 55, 65], age, side='right')
    out['age2'] = u['age2'].to_numpy()
    out['sex_primary'], out['sex_spouse'] = u['sex'].to_numpy(), u['sex_spouse'].to_numpy()
    # The dependents are aged 12, 9 and 6.
    for k, a in enumerate([12, 9, 6], start=1):
        has = u['n_dep'].to_numpy() >= k
        out[f'dep_age{k}'] = np.where(has, a, -1)
        out[f'ssn_status_dep{k}'] = np.where(has, 1, 0)
        out[f'dep_ssn{k}'] = np.where(has, 1.0, np.nan)
    out['ssn_status_primary'], out['ssn_status_spouse'] = 1, np.where(u['married'] == 1, 1, 0)
    out['ssn1'] = 1.0
    out['ssn2'] = np.where(u['married'] == 1, 1.0, np.nan)
    return out


def business_items(out, u, kinds, mix, groups):
    """Business profits and losses as tax items, on out. The Schedule C and farm share comes from the mix. The rest
    is split between partnerships and S corporations in the IRS study's proportions for the rank group, and within
    each by the mix."""
    grp = u['group'].to_numpy()
    irs = lambda k: np.array([groups[x][k] for x in grp])
    pr, ls = kinds['business profits'], -kinds['business losses']        # both 0 or more
    assert (pr >= 0).all() and (ls >= 0).all()
    cf_p, cf_l = mix['schedule C and farm share of profits'], mix['schedule C and farm share of losses']
    part_p = irs('partnership profits') / (irs('partnership profits') + irs('scorp profits'))
    part_l = irs('partnership losses') / (irs('partnership losses') + irs('scorp losses'))
    for c, s in mix['partnership profits'].items():
        out[c] = pr * (1 - cf_p) * part_p * s
    for c, s in mix['scorp profits'].items():
        out[c] = pr * (1 - cf_p) * (1 - part_p) * s
    for c, s in mix['partnership losses'].items():
        out[c] = ls * (1 - cf_l) * part_l * s
    for c, s in mix['scorp losses'].items():
        out[c] = ls * (1 - cf_l) * (1 - part_l) * s
    # Schedule C and farm. If these were shared by private holdings alone, every unit would hold a small profit and a
    # small loss, and there would be more holders than Table 4.3's count of top-0.001% returns with a Schedule C or F
    # profit. So in each rank group the profits go only to the mix group's share of units, chosen by a draw keyed by
    # record id, and are shared among those by private holdings. Losses are handled the same way, with their own share
    # and draw. Each group's dollars are unchanged.
    from shared import ages
    rid = ID_BASE + u['unit_rank'].to_numpy()
    privk = u['private'].to_numpy(float)
    cf_amount = {}
    for side, total, share_key, salt in [('profits', pr * cf_p, 'holders of schedule C and farm profits', 811),
                                         ('losses', ls * cf_l, 'holders of schedule C and farm losses', 812)]:
        hold = ages.uniform_by_id(rid, salt) < mix[share_key]
        amt = np.zeros(len(u))
        for gname in np.unique(grp):
            m_ = grp == gname
            h_ = m_ & hold & (privk > 0)
            if not h_.any():   # if no unit was drawn, the unit with the largest private holdings
                h_ = m_ & (privk == privk[m_].max())
            amt[h_] = total[m_].sum() * privk[h_] / privk[h_].sum()
        cf_amount[side] = amt
    for c in ['sole_prop', 'farm']:
        out[c] = (cf_amount['profits'] * mix['schedule C and farm profits'][c]
                  - cf_amount['losses'] * mix['schedule C and farm losses'][c])


def build_billionaires(lst, df, w, year, notes):
    """The list as records in the file's schema (df's columns), each with weight 1, and tables for the report. w holds
    the start's weights of df, used for the item mix."""
    # 1. The people and the tax units, with each person's wealth in three parts and, for a self-made fortune, all of
    #    it as accumulated gains (basis zero). An inherited fortune has a basis equal to its value.
    units, people = tax_units(lst)
    p = people_attributes(people)
    groups = bsyz_groups()
    p, known = wealth_parts(p)
    for c in ['public', 'private_re', 'private_pt']:
        p[f'gain_{c}'] = np.where(p['founder'], p[c], 0.0)
    u = unit_frame(units, p)

    # 2. Income by kind for each unit, and the item mix that splits each kind into tax items.
    kinds, group_rows = income_by_kind(u, groups)
    mix, what = item_mix(df, w, notes)

    # 3. The records: defaults and people, then the income items.
    out = blank_records(df, u, year)
    g = mix['gains']
    for c in D.KG_PIECES:
        out[c] = kinds['gains'] * g[c]
    out['kg_1250'] = np.maximum(out['kg_lt'], 0) * mix['kg_1250 per kg_lt']
    out['kg_collect'] = np.maximum(out['kg_lt'], 0) * mix['kg_collect per kg_lt']
    out['div_pref'] = kinds['dividends'] * mix['div_pref share']
    out['div_ord'] = kinds['dividends'] * (1 - mix['div_pref share'])
    out['txbl_int'], out['exempt_int'] = kinds['txbl_int'], kinds['exempt']
    # The non-taxable rest of pensions is zero, and gross pensions equal taxable pensions. IRA distributions are not
    # pensions.
    for c, s in mix['wages and pensions'].items():
        out[c] = kinds['wages and pensions'] * s
    business_items(out, u, kinds, mix, groups)
    out['rent'], out['rent_loss'] = kinds['rent profits'], -kinds['rent losses']
    out['estate'], out['estate_loss'] = np.maximum(kinds['estate'], 0), np.maximum(-kinds['estate'], 0)
    for c, s in mix['other income'].items():
        out[c] = kinds['other income'] * s
    assert (out['rent_loss'] >= 0).all()
    # The computed business total, as generation would have drawn it.
    parts = D.META['computed_totals']['business_income']
    out['business_income_drawn'] = D.signed_sum(out, parts)

    # 4. Gifts to charity, at a share of wealth that depends on the rank group.
    grp = u['group'].to_numpy()
    rate = np.where(grp == 'top', float(S['gift_rate_top']), float(S['gift_rate_rest']))
    gifts = rate * u['net_worth'].to_numpy(float)
    out['char_cash'], out['char_noncash'] = gifts * mix['char_cash share'], gifts * (1 - mix['char_cash share'])

    # 5. The balance sheet, with the accumulated gains.
    out['value.equities'], out['value.pass_throughs'] = u['public'].to_numpy(float), u['private_pt'].to_numpy(float)
    out['value.re_fund'] = u['private_re'].to_numpy(float)
    out['w_kg_other'], out['w_kg_pass_throughs'] = u['gain_public'].to_numpy(float), u['gain_private_pt'].to_numpy(float)
    out['w_kg_other_re'] = u['gain_private_re'].to_numpy(float)
    out['owns_business'] = (u['private_pt'] > 0).astype(int).to_numpy()

    # 6. The QBI items: for each kind of business with income or a loss, the mix's industry, and outside workers in
    #    proportion to its profits.
    kp = {'cf': np.maximum(out['sole_prop'] + out['farm'], 0),
          'ps': out['part_passive'] + out['part_active'] + out['scorp_passive'] + out['scorp_active']}
    anyk = {'cf': (out[['sole_prop', 'farm']] != 0).any(axis=1),
            'ps': (out[['part_passive', 'part_active', 'part_passive_loss', 'part_active_loss', 'part_179',
                        'scorp_passive', 'scorp_active', 'scorp_passive_loss', 'scorp_active_loss', 'scorp_179']] != 0).any(axis=1)}
    for k in kp:
        out[f'biz_industry_{k}'] = np.where(anyk[k], mix['industry'][k], 0)
        out[f'biz_workers_{k}'] = np.where(anyk[k], kp[k] * mix['workers per dollar'][k], 0.0)
    # The presence flags (the partnership flag, Schedules C and F), each 1 where any of its PUF parts is nonzero.
    for flag, parts in D.META['computed_flags'].items():
        out[flag] = (out[parts] != 0).any(axis=1).astype(int).to_numpy()

    # 7. Consumption at the mix group's average, and weeks and hours of work at its median where there are wages.
    for c, v in mix['consumption'].items():
        out[c] = v
    wages_pos = out['wages'].to_numpy(float) > 0
    out['weeks_primary'] = np.where(wages_pos, mix['weeks_primary'], 0.0)
    out['hours_primary'] = np.where(wages_pos, mix['hours_primary'], 0.0)

    # 8. The totals from the parts (start.recombine). Then the items set at a ratio to AGI, and the totals again.
    from scale import start as START
    out, _ = START.recombine(out, year)
    agi0 = np.maximum(D.agi(out), 0)
    for c, r in mix['ratio to AGI'].items():
        out[c] = agi0 * r
    out, _ = START.recombine(out, year)

    # 9. The flags; then check that nothing is missing that the file never has missing, and give each column the
    #    file's type.
    out['billionaire'] = 1
    out['billionaire_rank'] = u['unit_rank'].to_numpy()
    out['forbes_uri'] = u['unit_uri'].to_numpy()
    for c in df.columns:
        may_be_missing = c.startswith('u_') or bool(df[c].isna().any())
        assert may_be_missing or not out[c].isna().any(), f'billionaires: {c} missing on {int(out[c].isna().sum())} records'
        if pd.api.types.is_integer_dtype(df[c]):
            assert np.array_equal(out[c].to_numpy(float), np.round(out[c].to_numpy(float))), f'billionaires: {c} not whole'
            out[c] = out[c].astype(df[c].dtype)
    assert np.allclose(out['net_worth'], u['net_worth'].to_numpy(float), rtol=1e-12), 'net worth is not Forbes\'s'
    units_table = u.assign(fiscal_income=sum(kinds.values()), agi=D.agi(out), gifts=gifts,
                           **{f'kind: {k}': v for k, v in kinds.items()})
    notes.append(f'billionaires: {len(lst)} list entries, {len(u)} tax units, ${u.net_worth.sum() / 1e12:.3f} trillion; '
                 f'public share known for {int(known.sum())} people, the rank group\'s average for {int((~known).sum())}')
    return out, {'units': units_table, 'people': p, 'groups': pd.DataFrame(group_rows), 'mix': mix, 'mix group': what,
                 'bsyz': groups}


# ---- Drawing balance sheets of $1 billion or more again (Part A uses this too) ----

def offset_factors(models):
    """Each network's offset factors for the consistency rules, from generation's last run (gen/consistency.csv), by
    training seed, and a note saying where they came from."""
    path = os.path.join(common.GEN, 'consistency.csv')
    c = pd.read_csv(path)
    c = c[c['run'] == c['run'].max()]
    return {m['seed']: dict(zip(c.loc[c.model == m['seed'], 'holding'], c.loc[c.model == m['seed'], 'factor used']))
            for m in models}, f'offset factors from {path}, run {int(c.run.max())}'


def balance_sheet_dollars(rows, maps, salt):
    """The balance sheet in target-year dollars from the rows' SCF bands. Each amount is read from the dollar map of
    the row's wave, with a pick keyed by the record id and by salt (one number per row) plus the amount's position.
    Then the items made from a share, and net worth."""
    from shared import ages
    out = pd.DataFrame(index=rows.index)
    salt = np.asarray(salt, dtype=np.uint64)
    for i, v in enumerate(D.META['scf_amounts']):
        u = ages.uniform_by_id(rows['record_id'].to_numpy(), salt + np.uint64(i))
        out[v] = D.draw_by_wave(rows, v, maps, None, u)
    for slot, (item, base) in D.RATIOS.items():
        if slot in out and base in out:
            out[item] = out[slot] * out[base]
    out['net_worth'] = D.signed_sum(out, D.NET_WORTH_PARTS)
    return out


def kept_picks(rids, kept, salt):
    """The stored picks (u_<amount>) of each record's kept try: the same keyed numbers that balance_sheet_dollars
    used."""
    from shared import ages
    return {f'u_{v}': ages.uniform_by_id(rids, int(salt) + 100 * np.asarray(kept) + i)
            for i, v in enumerate(D.META['scf_amounts'])}


def redraw_chunk(network, factors, coded, label_idx, year_idx, scf_year_idx, rids, tries, seed, device,
                 model_seed=0, wave_idx=0):
    """A generation chunk (generate.Chunk) holding `tries` copies of each record, ready to draw the SCF-only slots
    again. Every slot but the survey-only and reported slots is filled in from coded. The exact ages, which
    generation draws before the SCF phase, are kept. Each record's tries get a slot order and a random generator
    seeded by (seed, model_seed, its id, wave_idx). A record's tries therefore come out the same whichever other
    records are redrawn."""
    import torch
    from generate import generate as G
    orders, records = [], []
    for r, rid in enumerate(rids):
        gen_seed = int(np.random.default_rng([int(seed), int(model_seed), int(rid), int(wave_idx)]).integers(2 ** 62))
        orders.append(G.scf_order(tries, torch.Generator().manual_seed(gen_seed)))
        records.append((torch.arange(r * tries, (r + 1) * tries, device=device),
                        torch.Generator(device=device).manual_seed(gen_seed + 1)))
    order = torch.cat(orders)
    rep = lambda x: np.repeat(np.asarray(x, dtype=np.int64), tries)
    d = G.chunk_from_table(network, factors, np.repeat(np.asarray(coded, dtype=np.int64), tries, axis=0),
                           rep(label_idx), rep(year_idx), rep(scf_year_idx), order, None, device, records=records)
    return d, order


def _wave_sizes(tries):
    """Split tries into small early-stopping waves (2, 4, then the rest) so records that pass early skip later tries."""
    if tries <= 2:
        return [tries]
    out, left = [], tries
    for w in (2, 4):
        if left > w:
            out.append(w)
            left -= w
    if left > 0:
        out.append(left)
    return out


def rows_by_slot(slot_at, step, device):
    """For each record, the rows (positions among its tries) of each distinct slot drawn at this step, as
    [(slot, rows)]. Chunk.slot_probs runs the output layers on these rows."""
    import torch
    flat, groups = [], []
    for r in range(slot_at.shape[0]):
        g = []
        for jj in np.unique(slot_at[r, :, step]):
            pos = np.flatnonzero(slot_at[r, :, step] == jj)
            g.append((int(jj), len(flat), len(flat) + len(pos)))
            flat.extend(pos.tolist())
        groups.append(g)
    flat = torch.as_tensor(flat, device=device)
    return [[(jj, flat[a:b]) for jj, a, b in g] for g in groups]


def redraw_records(network, factors, coded, label_idx, year_idx, scf_year_idx, waves, rids, maps, ceiling, tries, seed,
                   salt, device, model_seed=0):
    """Draws the SCF-only slots of many records again, under the SCF label at each record's wave and given everything
    else on the record, as generation draws them. Each record gets up to `tries` tries in waves (2, 4, then the rest),
    stopping as soon as a wave has a try below the ceiling. Every record's wave tries are seeded by its own id and
    wave index, so its redraw does not depend on which other records are redrawn. Returns, per record, the kept try's
    SCF slots and dollars, every drawn try's net worth [records, tries] (NaN where not drawn), the try kept, and
    whether any try was below the ceiling."""
    import torch
    from generate import generate as G
    from pretrain import model as M
    P, NC = M.PREDICTED, len(M.CONTEXT)
    R = len(rids)
    rids = np.asarray(rids, dtype=np.int64)
    waves_arr = np.asarray(waves)
    nw = np.full((R, tries), np.nan)
    ok = np.zeros(R, bool)
    kept = np.zeros(R, int)
    best_nw = np.full(R, np.inf)
    best_wave = np.full(R, -1, int)
    best_at = np.zeros(R, int)
    wave_res = []

    t_offset = 0
    for wi, w_tries in enumerate(_wave_sizes(tries)):
        rem = np.flatnonzero(~ok)
        if not len(rem):
            break
        m = len(rem)
        d, order = redraw_chunk(network, factors, coded[rem], label_idx[rem], year_idx[rem], scf_year_idx[rem],
                                rids[rem], w_tries, seed, device, model_seed=model_seed, wave_idx=wi)
        slot_at = order.numpy().reshape(m, w_tries, -1)
        with torch.no_grad():
            for step in range(order.shape[1]):
                d.survey_step(d.order[:, step], 'scf', d.scf_year, rows_by_slot(slot_at, step, device))
        vals = d.values.cpu().numpy()
        got = pd.DataFrame({M.column(x): vals[:, NC + P.index(x)] for x in G.SCF_SLOTS})
        got['record_id'], got['scf_wave'] = np.repeat(rids[rem], w_tries), np.repeat(waves_arr[rem], w_tries)
        t_idx = t_offset + np.tile(np.arange(w_tries), m)
        dd = balance_sheet_dollars(got, maps, int(salt) + 100 * t_idx)
        nw_w = dd['net_worth'].to_numpy(float).reshape(m, w_tries)
        nw[rem, t_offset:t_offset + w_tries] = nw_w
        wave_res.append((got.drop(columns=['record_id', 'scf_wave']), dd))
        below = nw_w < ceiling
        hit = below.any(1)
        local_t = np.where(hit, below.argmax(1), nw_w.argmin(1))
        chosen_nw = nw_w[np.arange(m), local_t]
        take = hit | (chosen_nw < best_nw[rem])
        upd = rem[take]
        ok[upd] = hit[take]
        kept[upd] = t_offset + local_t[take]
        best_nw[upd] = chosen_nw[take]
        best_wave[upd] = wi
        best_at[upd] = np.flatnonzero(take) * w_tries + local_t[take]
        t_offset += w_tries

    got_parts, dd_parts = [], []
    for wi, (got_clean, dd_w) in enumerate(wave_res):
        sel = np.flatnonzero(best_wave == wi)
        if len(sel):
            got_parts.append(got_clean.iloc[best_at[sel]].set_index(sel))
            dd_parts.append(dd_w.iloc[best_at[sel]].set_index(sel))
    return (pd.concat(got_parts).sort_index().reset_index(drop=True),
            pd.concat(dd_parts).sort_index().reset_index(drop=True), nw, kept, ok)


def redraw_many(models, factors, r, coded, label_idx, year_idx, maps, ceiling, tries, seed, salt, device):
    """redraw_records on the records r (columns record_id, scf_wave, scf_year, model), each by the network that drew
    it. factors holds each network's offset factors, by training seed. Returns the kept tries' SCF slots and dollars
    (in r's order), every drawn try's net worth [records, tries], the try kept, and whether any try was below the
    ceiling."""
    from pretrain import model as M
    rids, waves, model_of = r['record_id'].to_numpy().astype(np.int64), r['scf_wave'].to_numpy(), r['model'].to_numpy()
    scf_year_idx = r['scf_year'].map(M.YEARS.index).to_numpy()
    nw, kept, ok, bands, dol = np.full((len(r), tries), np.nan), np.zeros(len(r), int), np.zeros(len(r), bool), [], []
    for mod in models:
        m = np.flatnonzero(model_of == mod['seed'])
        if not len(m):
            continue
        got, dd, nw[m], kept[m], ok[m] = redraw_records(
            mod['network'], factors[mod['seed']], coded[m], label_idx[m], year_idx[m], scf_year_idx[m], waves[m], rids[m],
            maps, ceiling, tries, seed, salt, device, model_seed=mod['seed'])
        bands.append(got.set_index(m))
        dol.append(dd.set_index(m))
    return pd.concat(bands).sort_index(), pd.concat(dol).sort_index(), nw, kept, ok


SCF_MADE = ['net_worth', 'value.primary_mortgage', 'w_dc_stocks', 'elective1', 'elective2', 'trad_contr_er1',
            'trad_contr_er2', 'trad_deferrals', 'medicare_wages']   # items draw_dollars makes from the SCF amounts


def redraw_balance_sheets(df, raw, year, ceiling, notes):
    """Draws again the SCF items of the generated records at or above the ceiling, network by network. df is the
    start in target-year dollars; raw holds the same records with their bands and stored picks, in df's order. Only
    the SCF amounts and the items made from them change. Returns the new records and a table with one row per record
    drawn again."""
    import torch
    from generate import generate as G
    from pretrain import model as M
    # 1. Find the records at or above the ceiling.
    nw = df['net_worth'].to_numpy(float)
    todo = np.flatnonzero(nw >= ceiling)
    if 'billionaire' in df:
        assert not (df['billionaire'].to_numpy()[todo] == 1).any()
    if not len(todo):
        notes.append('redraw: no generated record at or above the ceiling')
        return df, pd.DataFrame()
    assert np.array_equal(raw['record_id'].to_numpy()[todo], df['record_id'].to_numpy()[todo]), 'raw and df out of order'
    # 2. Draw their SCF slots again, each record by the network that drew it, and keep one try per record.
    tries, seed, salt = int(S['redraw_tries']), int(S['redraw_seed']), int(S['redraw_salt'])
    device = 'cuda' if torch.cuda.is_available() else 'cpu'
    models = G.load_models(device)
    factors, fnote = offset_factors(models)
    maps = D.load_maps(year)
    scf_cols = [M.column(x) for x in G.SCF_SLOTS]
    r = raw.iloc[todo].reset_index(drop=True)
    rids = r['record_id'].to_numpy().astype(np.int64)
    coded = np.column_stack([r[M.column(x)].to_numpy().astype(np.int64) for x in M.PREDICTED])
    bands, _, nw_tries, kept, ok = redraw_many(models, factors, r, coded, r['source'].map(M.SOURCES.index).to_numpy(),
                                               r['year'].map(M.YEARS.index).to_numpy(), maps, ceiling, tries, seed, salt, device)
    # 3. Put the kept tries' bands and picks on the records and turn them into dollars.
    for c in scf_cols:
        r[c] = bands[c].to_numpy()
    picks = {c: u for c, u in kept_picks(rids, kept, salt).items() if c in r}
    for c, u in picks.items():
        r[c] = u
    dd = D.draw_dollars(r, maps, year)
    # Net worth is summed one record at a time, as in the tries. The matrix product over its parts rounds differently
    # when it runs over many rows at once.
    dd['net_worth'] = np.concatenate([D.signed_sum(dd.iloc[[i]], D.NET_WORTH_PARTS) for i in range(len(dd))])
    after = nw_tries[np.arange(len(r)), kept]
    assert np.allclose(dd['net_worth'].to_numpy(float), after, rtol=1e-9, atol=1e-3), 'a kept try differs'
    # Check that the redraw left the records' other dollars as they were.
    same = [c for c in D.ORDER if c in dd and c not in D.SCF_SET and c in df and c not in SCF_MADE]
    moved = [c for c in same if not np.isclose(dd[c].to_numpy(float), df[c].to_numpy(float)[todo], rtol=1e-9, atol=1e-6).all()]
    assert not moved, f'the redraw moved {moved}'
    # 4. Replace the SCF amounts, the items made from them, the SCF bands and the picks on the records, and flag the
    #    records drawn again and those that fell back to their lowest try.
    out = df.copy()
    keep = [c for c in dict.fromkeys(list(D.META['scf_amounts']) + SCF_MADE + scf_cols) if c in out and c in dd]
    for c in keep:
        out.iloc[todo, out.columns.get_loc(c)] = dd[c].to_numpy()
    for c, u in picks.items():
        if c in out:
            out[c] = out[c].astype(np.float64)      # the picks are kept in full precision
            out.iloc[todo, out.columns.get_loc(c)] = u
    tries_drawn = np.isfinite(nw_tries).sum(1)
    drawn_tries = int(tries_drawn.sum())
    tab = pd.DataFrame({'record_id': rids, 'net worth before': nw[todo], 'tries drawn': tries_drawn,
                        'drawn tries below the ceiling': (nw_tries < ceiling).sum(1),
                        'try kept': kept + 1, 'net worth after': after, 'fallback': ~ok})
    out['wealth_redraw_fallback'] = 0
    out.loc[out['record_id'].isin(tab.loc[tab.fallback, 'record_id']), 'wealth_redraw_fallback'] = 1
    out['wealth_redrawn'] = out['record_id'].isin(tab['record_id']).astype(int)
    notes.append(f'redraw: {len(tab)} generated records at or above ${ceiling / 1e9:g} billion, up to {tries} tries each '
                 f'({fnote}); {int((~tab.fallback).sum())} kept a try below it, {int(tab.fallback.sum())} fell back to their '
                 f'lowest try; {tab["drawn tries below the ceiling"].sum() / max(drawn_tries, 1):.1%} of {drawn_tries:,} drawn tries were below it')
    return out, tab
