"""
Charts: how each industry's workers are spread across household-income quintiles
(CPS ASEC, survey years 2015-2026 pooled).

Input:  cps_industry_mix_by_hh_income_quintile.csv (from cps_industry_mix_by_hh_income.py)
Derived: share of an industry's workers in quintile q
           = (share of quintile q's workers in the industry) * 20 / (industry's share of all workers)
         which is exact because every quintile holds 20% of weighted workers.
         Each industry's five values sum to 100; 20% in every quintile = no relationship.

Outputs (PNG, plus the derived table as CSV):
  fig1_line_industry_by_quintile.png         all industries on one line chart
  fig1b_line_small_multiples.png             same data, one panel per industry
  fig2_bar_industry_by_quintile.png          grouped bars, 5 quintiles per industry
  fig3_bar_top_minus_bottom.png              Q5 minus Q1, sorted descending
  industry_by_quintile_row_pct_pooled.csv

Run:  module purge; module load matplotlib/3.9.2-gfbf-2024a
      python3 -P -s plot_industry_by_quintile.py
"""
import os

import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt  # noqa: E402
import numpy as np  # noqa: E402
import pandas as pd  # noqa: E402
from matplotlib.colors import LinearSegmentedColormap, TwoSlopeNorm  # noqa: E402

HERE = os.path.dirname(os.path.abspath(__file__))
Q = ['Q1', 'Q2', 'Q3', 'Q4', 'Q5']
QLAB = ['Bottom 20%\n(Q1)', 'Q2', 'Q3', 'Q4', 'Top 20%\n(Q5)']
SOURCE = ('Source: CPS ASEC survey years 2015–2026 pooled (income years 2014–2025). Workers with an industry last year, '
          'weighted by ASECWT.\nHousehold-income quintiles (HHINCOME, not size-adjusted) set among workers within each year.')

# reference palette (dataviz skill): validated diverging pair + ordinal blue ramp
TEXT, TEXT2, GRID = '#191919', '#666666', '#e5e5e5'
BLUE, RED, MID = '#257de0', '#ec4647', '#9c9c9c'
RAMP = ['#84b9f3', '#519ced', '#257de0', '#1b64be', '#0f4a96']
CMAP = LinearSegmentedColormap.from_list('div', [RED, MID, BLUE])

plt.rcParams.update({
    'font.size': 10, 'text.color': TEXT, 'axes.labelcolor': TEXT, 'xtick.color': TEXT2, 'ytick.color': TEXT2,
    'axes.edgecolor': GRID, 'axes.spines.top': False, 'axes.spines.right': False, 'axes.grid': True,
    'grid.color': GRID, 'grid.linewidth': 0.8, 'axes.axisbelow': True, 'savefig.dpi': 200,
    'savefig.bbox': 'tight', 'figure.facecolor': 'white',
})


def load():
    t = pd.read_csv(os.path.join(HERE, 'cps_industry_mix_by_hh_income_quintile.csv'))
    t = t[(t.year_survey == '2015-2026 pooled') & (t.industry_sector != 'ALL INDUSTRIES')].set_index('industry_sector')
    r = pd.DataFrame({q: t[f'{q}_pct'] * 20 / t.all_workers_pct for q in Q})
    assert np.allclose(r.sum(axis=1), 100, atol=1e-6)
    r['Q5_minus_Q1_pp'] = r.Q5 - r.Q1
    r['all_workers_pct'] = t.all_workers_pct
    r['n_sample'] = t.n_sample
    return r.sort_values('Q5_minus_Q1_pp', ascending=False)


def spread_labels(y, gap):
    """Nudge label positions apart (keeps order) so none are closer than gap."""
    o = np.argsort(y)
    ys = np.array(y, dtype=float)[o]
    for _ in range(200):
        moved = False
        for i in range(1, len(ys)):
            if ys[i] - ys[i - 1] < gap:
                d = (gap - (ys[i] - ys[i - 1])) / 2
                ys[i - 1] -= d
                ys[i] += d
                moved = True
        if not moved:
            break
    out = np.empty_like(ys)
    out[o] = ys
    return out


def fig_line(r):
    norm = TwoSlopeNorm(vmin=-r.Q5_minus_Q1_pp.abs().max(), vcenter=0, vmax=r.Q5_minus_Q1_pp.abs().max())
    fig, ax = plt.subplots(figsize=(12, 9))
    x = np.arange(5)
    ax.axhline(20, color=TEXT2, lw=1.2, ls='--', zorder=1)
    ax.text(-0.08, 20.3, '20% = no relationship', color=TEXT2, fontsize=9, va='bottom')
    for s, row in r.iterrows():
        c = CMAP(norm(row.Q5_minus_Q1_pp))
        ax.plot(x, row[Q].values, color=c, lw=2, marker='o', ms=5, mec='white', mew=1.2, zorder=3)
    ly = spread_labels(r.Q5.values, gap=1.15)
    for (s, row), yl in zip(r.iterrows(), ly):
        ax.plot([4.06, 4.22], [row.Q5, yl], color='#bdbdbd', lw=0.8, clip_on=False, zorder=2)
        ax.text(4.24, yl, f'{s} ({row.Q5_minus_Q1_pp:+.1f})', fontsize=8.5, va='center', color=TEXT, clip_on=False)
    ax.set_xticks(x, QLAB)
    ax.set_xlim(-0.15, 4.15)
    ax.set_ylabel("Share of the industry's workers in each quintile (%)")
    ax.set_xlabel('Household-income quintile')
    ax.set_title("How each industry's workers are spread across household-income quintiles",
                 loc='left', fontsize=13, fontweight='bold', pad=34)
    ax.text(0, 1.01, 'Lines rising to the right = industry skews toward high-income households. '
            'Label number = top minus bottom quintile (percentage points).',
            transform=ax.transAxes, fontsize=9, color=TEXT2)
    sm = plt.cm.ScalarMappable(norm=norm, cmap=CMAP)
    cb = fig.colorbar(sm, ax=ax, orientation='horizontal', fraction=0.035, pad=0.12, aspect=40)
    cb.set_label('Top minus bottom quintile (pp):  red = skews low-income,  blue = skews high-income', color=TEXT2)
    cb.outline.set_visible(False)
    fig.text(0.01, -0.03, SOURCE, fontsize=7.5, color=TEXT2)
    fig.subplots_adjust(right=0.72)
    fig.savefig(os.path.join(HERE, 'fig1_line_industry_by_quintile.png'))
    plt.close(fig)


def fig_small_multiples(r):
    norm = TwoSlopeNorm(vmin=-r.Q5_minus_Q1_pp.abs().max(), vcenter=0, vmax=r.Q5_minus_Q1_pp.abs().max())
    fig, axes = plt.subplots(3, 7, figsize=(17, 8), sharex=True, sharey=True)
    ymax = r[Q].values.max() + 3
    for ax, (s, row) in zip(axes.flat, r.iterrows()):
        ax.axhline(20, color=TEXT2, lw=1, ls='--')
        ax.plot(range(5), row[Q].values, color=CMAP(norm(row.Q5_minus_Q1_pp)), lw=2, marker='o', ms=4,
                mec='white', mew=1)
        name = s if len(s) <= 28 else s[:26].rstrip(', ') + '…'
        ax.set_title(f'{name}\n{row.Q5_minus_Q1_pp:+.1f} pp', fontsize=8.5, loc='left')
        ax.set_ylim(0, ymax)
        ax.set_xticks(range(5), ['Q1', 'Q2', 'Q3', 'Q4', 'Q5'], fontsize=8)
    for ax in axes[:, 0]:
        ax.set_ylabel('% of industry', fontsize=9)
    fig.suptitle("Share of each industry's workers in each household-income quintile "
                 '(dashed = 20%, no relationship); sorted by top minus bottom', x=0.01, ha='left',
                 fontsize=12, fontweight='bold')
    fig.tight_layout()
    fig.text(0.01, -0.04, SOURCE, fontsize=7.5, color=TEXT2)
    fig.savefig(os.path.join(HERE, 'fig1b_line_small_multiples.png'))
    plt.close(fig)


def fig_grouped_bar(r):
    n = len(r)
    fig, ax = plt.subplots(figsize=(11, 16))
    h = 0.16
    yc = np.arange(n)[::-1]  # first row (most high-income skew) on top
    for i, q in enumerate(Q):
        ax.barh(yc + (2 - i) * h, r[q].values, height=h * 0.85, color=RAMP[i], label=QLAB[i].replace('\n', ' '),
                zorder=2)
    ax.axvline(20, color=TEXT2, lw=1.2, ls='--', zorder=3)
    ax.text(20.3, n - 0.35, '20% = no relationship', color=TEXT2, fontsize=9)
    ax.set_yticks(yc, [f'{s}  ({d:+.1f})' for s, d in zip(r.index, r.Q5_minus_Q1_pp)])
    ax.set_ylim(-0.6, n - 0.1)
    ax.grid(axis='y', visible=False)
    ax.set_xlabel("Share of the industry's workers in each quintile (%)")
    ax.set_title("How each industry's workers are spread across household-income quintiles",
                 loc='left', fontsize=13, fontweight='bold', pad=34)
    ax.text(0, 1.005, 'Sorted by top minus bottom quintile (pp, in parentheses); bars go bottom 20% (lightest) '
            'to top 20% (darkest) within each industry.', transform=ax.transAxes, fontsize=9, color=TEXT2)
    ax.legend(title='Household-income quintile', loc='upper center', bbox_to_anchor=(0.5, -0.035), ncol=5,
              frameon=False, fontsize=9)
    fig.text(0.01, -0.035, SOURCE, fontsize=7.5, color=TEXT2)
    fig.savefig(os.path.join(HERE, 'fig2_bar_industry_by_quintile.png'))
    plt.close(fig)


def fig_diff_bar(r):
    d = r.Q5_minus_Q1_pp  # already descending
    n = len(d)
    fig, ax = plt.subplots(figsize=(11, 9))
    yc = np.arange(n)[::-1]
    cols = [BLUE if v >= 0 else RED for v in d]
    ax.barh(yc, d.values, height=0.75, color=cols, zorder=2)
    ax.axvline(0, color=TEXT, lw=1, zorder=3)
    pad = 0.4
    for y, v in zip(yc, d.values):
        ax.text(v + (pad if v >= 0 else -pad), y, f'{v:+.1f}', va='center', ha='left' if v >= 0 else 'right',
                fontsize=8.5, color=TEXT)
    ax.set_yticks(yc, d.index)
    ax.grid(axis='y', visible=False)
    lo, hi = d.min(), d.max()
    ax.set_xlim(lo - 5, hi + 4)
    ax.set_xlabel("Top-20% share minus bottom-20% share of the industry's workers (percentage points)")
    ax.set_title('Which industries skew toward high- vs. low-income households?', loc='left', fontsize=13,
                 fontweight='bold', pad=40)
    ax.text(0, 1.01, 'Sorted descending. Blue (positive) = more of the industry\'s workers are in the top '
            'household-income quintile than the bottom.\nRed (NEGATIVE) = more are in the bottom quintile than '
            'the top; these are true negative values, not absolute values.',
            transform=ax.transAxes, fontsize=9, color=TEXT2)
    fig.text(0.01, -0.04, SOURCE, fontsize=7.5, color=TEXT2)
    fig.savefig(os.path.join(HERE, 'fig3_bar_top_minus_bottom.png'))
    plt.close(fig)


def main():
    r = load()
    r.round(4).to_csv(os.path.join(HERE, 'industry_by_quintile_row_pct_pooled.csv'), index_label='industry_sector')
    fig_line(r)
    fig_small_multiples(r)
    fig_grouped_bar(r)
    fig_diff_bar(r)
    print(r[Q + ['Q5_minus_Q1_pp']].round(1).to_string())


if __name__ == '__main__':
    main()
