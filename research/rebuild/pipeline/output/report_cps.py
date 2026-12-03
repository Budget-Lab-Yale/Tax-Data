"""The items that come only from the CPS, in the target year's file against that year's CPS tax units, both weighted:
ages, sex, the spouse's shares of wages and self-employment income, childcare, weeks and hours worked, and overtime
pay. The file's dependent filers hold no CPS item and are left out. Wage groups use the CPS's translated wages (the
tax data's wages at the same rank), so a group holds the same ranks on both sides. Nothing here is targeted. Writes
<tilt>/cps_report.md.
"""
import numpy as np
import pandas as pd
import pyarrow.parquet as pq

from shared import common
from shared import survey_mix

Y = common.TARGET_YEAR
ADULT = common.AGE_LABELS[:common.ADULT_RANGES]
WAGES = common.WAGE_GROUPS
groups_by = common.groups_by
DEP_AGE_GROUPS = [(0, 6, '0-5'), (6, 13, '6-12'), (13, 17, '13-16'), (17, 19, '17-18'), (19, 24, '19-23'),
                  (24, 200, '24 and over')]
WEEKS = [(-1, 1, 'none'), (1, 27, '1-26'), (27, 50, '27-49'), (50, 53, '50-52')]
HOURS = [(-1, 1, 'none'), (1, 35, '1-34'), (35, 45, '35-44'), (45, 200, '45 and over')]
SHARE = [(-1, 1e-9, 'none'), (1e-9, 0.25, 'under 25%'), (0.25, 0.5, '25-50%'), (0.5, 0.75, '50-75%'),
         (0.75, 1 - 1e-9, '75% to under 100%'), (1 - 1e-9, 2, 'all')]


# ---- Tables ----

def wavg(x, w):
    """The weighted mean, or NaN with no weight."""
    return float(np.average(x, weights=w)) if w.sum() > 0 else np.nan


def wq(x, w, p):
    """The weighted p quantile, or NaN with no records."""
    return float(common.wquantile(np.asarray(x, float), np.asarray(w, float), [p])[0]) if len(x) else np.nan


def side_by_side(sources, rows, stat, floatfmt=',.1f'):
    """A markdown table with one row per (label, selector) in rows. For each source, the selector picks the records,
    and stat(records) gives that source's columns."""
    out = []
    for lab, sel in rows:
        r = {'group': lab}
        for name, d in sources.items():
            m = d[sel(d)]
            for k, v in stat(m).items():
                r[f'{name}: {k}'] = v
        out.append(r)
    return pd.DataFrame(out).set_index('group').to_markdown(floatfmt=floatfmt)


def shares(d, col, bands):
    """The percent of the weight in each band of col."""
    g = groups_by(d[col].to_numpy(float), bands)
    return {lab: 100 * d.w[g == lab].sum() / d.w.sum() if d.w.sum() > 0 else np.nan for _, _, lab in bands}


# ---- Overtime ----

def overtime_cap_table(f):
    """What the overtime cap takes off in the file, for each person and both together: the people and dollars held
    down by wages alone, and those held down further by subtracting tips."""
    from shared import dollars as D
    rows, tot = [], {}
    for who, slot, wages, tips in [('primary filer', 'ot_primary', 'wages1', 'tips1'),
                                   ('spouse', 'ot_spouse', 'wages2', 'tips2')]:
        x = f[slot].to_numpy(float)
        held, by_cap, by_less = D.person_cap(x, f[wages].to_numpy(float), f[tips].to_numpy(float))
        w = f.w.to_numpy(float)
        r = {'person': who, 'with drawn overtime (m)': w[x > 0].sum() / 1e6, 'drawn ($bn)': (w * x).sum() / 1e9,
             'held by wages (m people)': w[by_cap > 0].sum() / 1e6, 'taken off by wages ($bn)': (w * by_cap).sum() / 1e9,
             'held by wages less tips, further (m people)': w[by_less > 0].sum() / 1e6,
             'taken off by the tips ($bn)': (w * by_less).sum() / 1e9, 'kept ($bn)': (w * held).sum() / 1e9}
        rows.append(r)
        for k, v in r.items():
            if k != 'person':
                tot[k] = tot.get(k, 0.0) + v
    rows.append({'person': 'both', **tot})
    return pd.DataFrame(rows).set_index('person').to_markdown(floatfmt=',.2f')


def overtime_stat(m):
    """Units, the share with overtime, mean overtime per unit and per unit with any, and total overtime."""
    x, w = m['ot'].to_numpy(float), m.w.to_numpy(float)
    return {'units (m)': w.sum() / 1e6, 'with overtime (%)': 100 * w[x > 0].sum() / w.sum() if w.sum() > 0 else np.nan,
            'mean, all units ($)': wavg(x, w),
            'mean, those with any ($)': wavg(x[x > 0], w[x > 0]), 'total ($bn)': (w * x).sum() / 1e9}


def overtime_section(src):
    """Overtime pay by the unit's wages, then what the cap takes off in the file. In the CPS only the units asked the
    earnings questions (months 4 and 8 of the main sample) have overtime; their weights are scaled up to each survey
    year's whole weight."""
    frames, cap = {}, []
    for name, d in src.items():
        if 'ot' in d and 'ot1' in d:                          # the file
            frames[name] = d
            if 'ot_primary' in d:
                cap = ['### What the cap takes off in the file', '',
                       'Each person\'s drawn overtime is held to the person\'s wages less the person\'s tips (tips are '
                       'made first). "Held by wages": the drawn overtime is above the person\'s '
                       'wages. "Further": what subtracting the tips takes off on top (a person can be in both). '
                       'People and dollars weighted by the file\'s weights, dependent filers left out.', '',
                       overtime_cap_table(d), '']
        elif 'ot_primary' in d:                               # the CPS: asked units, scaled up
            a = d[d['ot_primary'].notna()].copy()
            if 'survey_year' in d:
                scale = d.groupby('survey_year')['w'].sum() / a.groupby('survey_year')['w'].sum()
                a['w'] = a['w'] * a['survey_year'].map(scale)
            else:
                a['w'] = a['w'] * d.w.sum() / a.w.sum()
            a['ot'] = a['ot_primary'] + a['ot_spouse']
            frames[name] = a
    if len(frames) < 2:
        return []
    return ['## Overtime pay, by the unit\'s wages', '',
            'Each adult\'s overtime by Tedeschi\'s rules (FLSA coverage, exemptions, hours over 40 at time and a half, '
            'times weeks worked), at most the person\'s wages (in the file, wages less tips). CPS: the units asked the '
            'earnings questions, weighted up to every unit of their year. Nominal dollars of the file\'s year.', '',
            side_by_side(frames, [(lab, (lambda lab: lambda d: d['wg'] == lab)(lab)) for _, _, lab in WAGES]
                         + [('all', lambda d: d['married'] >= 0)], overtime_stat), ''] + cap


# ---- Other statistics ----

def dependent_ages(m):
    """The number of dependents (the first three of each unit) and the percent in each age group."""
    x = np.concatenate([m[f'dep_age{k}'].to_numpy(float) for k in (1, 2, 3)])
    w = np.concatenate([m.w.to_numpy(float)] * 3)
    x, w = x[x >= 0], w[x >= 0]
    g = groups_by(x, DEP_AGE_GROUPS)
    return {'dependents (m)': w.sum() / 1e6,
            **{f'{lab} (%)': 100 * w[g == lab].sum() / w.sum() for _, _, lab in DEP_AGE_GROUPS}}


def spouse_share(m, total, part):
    """The number of couples and the percent in each band of the spouse's share, part / total."""
    s = np.where(m[total] != 0, m[part] / np.where(m[total] != 0, m[total], 1), 0)
    g = groups_by(s, SHARE)
    return {'couples (m)': m.w.sum() / 1e6, **{f'{lab} (%)': 100 * m.w[g == lab].sum() / m.w.sum()
                                               for _, _, lab in SHARE}}


# ---- The report ----

def main():
    # 1. Read the file and the CPS tax units of the year mix. Put the CPS side on the file's terms: ages in years (-1 for
    #    none), the spouse's amounts, and wages both as reported and translated.
    path = f'{common.TILT}/file_{Y}.parquet'
    want = ['age_range', 'weight', 'married', 'n_dep', 'sex_primary', 'age1', 'age2', 'dep_age1', 'dep_age2',
            'dep_age3', 'wages', 'wages1', 'wages2', 'sch_cf_income', 'se2', 'care_exp', 'weeks_primary',
            'weeks_spouse', 'hours_primary', 'hours_spouse', 'ot', 'ot1', 'ot_primary', 'ot_spouse', 'tips1', 'tips2']
    avail = set(pq.read_schema(path).names)
    f = pd.read_parquet(path, columns=[c for c in want if c in avail])
    c = survey_mix.mixed_units('cps')
    f = f[f['age_range'] < common.ADULT_RANGES].copy()        # dependent filers hold no CPS item
    f['w'] = f['weight']
    c['w'] = c['weight']
    for a in ['age1', 'age2', 'dep_age1', 'dep_age2', 'dep_age3']:
        c[a] = c[a] - 1
    c['wages_reported'] = c['wages_primary_reported'] + c['wages_spouse_reported']
    c['wages'] = c['wages_translated']             # the tax data's wages at the same percentile among earners
    c['wages2'] = c['wages_spouse_reported']        # the spouse's share uses the CPS's own amounts
    c['sch_cf_income'] = c['se_primary_reported'] + c['se_spouse_reported']
    c['se2'] = c['se_spouse_reported']
    # 2. On both sides: the wage group, the number of dependents under 13, and whether the primary filer is a woman.
    src = {'file': f, 'CPS mix': c}
    for d in src.values():
        d['wg'] = groups_by(d['wages'].to_numpy(float), WAGES)
        d['n_young'] = sum(((d[f'dep_age{k}'] >= 0) & (d[f'dep_age{k}'] < 13)).astype(int) for k in (1, 2, 3))
        d['woman'] = (d['sex_primary'] == 2).astype(float)
    out = [f'# The CPS-only items in the {Y} file against the CPS year mix', '',
           f'CPS: tax year {Y}, every tax unit (filers and non-filers), weighted. File: after the tilt, dependent filers '
           'left out (they hold no CPS item). Nothing here is targeted. Units in millions; ages in years.', '',
           f'Units: file {f.w.sum() / 1e6:.1f} million; CPS {c.w.sum() / 1e6:.1f} million.', '']

    # 3. The tables, one section at a time: ages, dependents' ages, sex, the spouse's shares, childcare, weeks and
    #    hours worked, and overtime pay.
    age_stat = lambda col: (lambda m: {'units (m)': m.w.sum() / 1e6, 'mean': wavg(m[col], m.w),
                                       'p10': wq(m[col], m.w, 0.1), 'median': wq(m[col], m.w, 0.5),
                                       'p90': wq(m[col], m.w, 0.9)})
    by_range = [(lab, (lambda k: lambda d: d['age_range'] == k)(k)) for k, lab in enumerate(ADULT)]
    out += ['## The primary filer\'s age, within each age range', '',
            side_by_side(src, by_range, age_stat('age1')), '',
            '## The spouse\'s age (married couples), by the primary filer\'s age range', '',
            side_by_side(src, [(lab, (lambda k: lambda d: (d['age_range'] == k) & (d['married'] == 1))(k))
                               for k, lab in enumerate(ADULT)], age_stat('age2')), '',
            '## The spouse\'s age less the primary filer\'s (married couples)', '',
            side_by_side(src, [('all couples', lambda d: d['married'] == 1)],
                         lambda m: {'mean': wavg(m.age2 - m.age1, m.w),
                                    'p10': wq(m.age2 - m.age1, m.w, 0.1),
                                    'median': wq(m.age2 - m.age1, m.w, 0.5),
                                    'p90': wq(m.age2 - m.age1, m.w, 0.9)}), '']

    out += ['## Dependents\' ages (the first three of each unit), by the number of dependents', '',
            side_by_side(src, [(f'{k}{"+" if k == 3 else ""} dependents', (lambda k: lambda d: d['n_dep'] == k)(k))
                               for k in (1, 2, 3)] + [('all', lambda d: d['n_dep'] > 0)], dependent_ages), '']

    sex = lambda m: {'units (m)': m.w.sum() / 1e6, 'women (%)': 100 * wavg(m.woman, m.w)}
    out += ['## The primary filer\'s sex: share who are women', '',
            side_by_side(src, [('married', lambda d: d['married'] == 1), ('not married', lambda d: d['married'] == 0)]
                         + [(f'not married, {lab}', (lambda k: lambda d: (d['married'] == 0) & (d['age_range'] == k))(k))
                            for k, lab in enumerate(ADULT)], sex), '']

    couples = lambda extra: (lambda d: (d['married'] == 1) & extra(d))
    out += ['## Married couples: the spouse\'s share of the couple\'s wages, by the couple\'s wages', '',
            'Couples with wages. "none": the spouse has no wages; "all": the spouse earns all of them.', '',
            side_by_side(src, [(lab, couples((lambda lab: lambda d: d['wg'] == lab)(lab))) for _, _, lab in WAGES[1:]]
                         + [('all with wages', couples(lambda d: d['wages'] > 0))],
                         lambda m: spouse_share(m, 'wages', 'wages2')), '',
            '## Married couples: the spouse\'s share of the couple\'s self-employment income', '',
            side_by_side(src, [('a net profit', couples(lambda d: d['sch_cf_income'] > 0)),
                               ('a net loss', couples(lambda d: d['sch_cf_income'] < 0))],
                         lambda m: spouse_share(m, 'sch_cf_income', 'se2')), '']

    care = lambda m: {'units (m)': m.w.sum() / 1e6, 'with any (%)': 100 * m.w[m.care_exp > 0].sum() / m.w.sum(),
                      'mean, all ($)': wavg(m.care_exp, m.w),
                      'mean, those with any ($)': wavg(m.care_exp[m.care_exp > 0], m.w[m.care_exp > 0])}
    out += ['## Childcare, by the number of dependents under 13', '',
            side_by_side(src, [(str(k), (lambda k: lambda d: d['n_young'] == k)(k)) for k in (0, 1, 2, 3)], care), '',
            '## Childcare, units with a dependent under 13, by wages', '',
            side_by_side(src, [(lab, (lambda lab: lambda d: (d['n_young'] > 0) & (d['wg'] == lab))(lab))
                               for _, _, lab in WAGES], care), '']

    for who, cond in [('primary', lambda d: d['married'] >= 0), ('spouse', lambda d: d['married'] == 1)]:
        for item, bands in [('weeks', WEEKS), ('hours', HOURS)]:
            col = f'{item}_{who}'
            stat = lambda m, col=col, bands=bands: {'units (m)': m.w.sum() / 1e6,
                                                     **{f'{k} (%)': v for k, v in shares(m, col, bands).items()}}
            out += [f'## {"Weeks worked" if item == "weeks" else "Usual weekly hours"}, the {who}'
                    f'{" (married couples)" if who == "spouse" else ""}, by the unit\'s wages', '',
                    side_by_side(src, [(lab, (lambda lab, cond=cond: lambda d: cond(d) & (d['wg'] == lab))(lab))
                                       for _, _, lab in WAGES] + [('all', cond)], stat), '']
    out += overtime_section(src)

    # 4. Write the report.
    open(f'{common.TILT}/cps_report.md', 'w').write('\n'.join(out))
    common.say('\n'.join(out))


if __name__ == '__main__':
    main()
