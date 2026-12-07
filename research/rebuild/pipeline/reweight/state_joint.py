"""The integrated solve for a past year: the national weights and the state weights, solved together.

Each record gets one weight in each area: the 50 states, DC, the IRS's Other Areas, and Puerto Rico from 2018. A
record's national weight is the sum of its area weights. The solve moves the area weights from their start (the
record's starting weight times its starting share in each area) so that the year's national targets and the state
targets of state_targets.py are met together. It uses solver.py's cost: the misses from the targets in standard
errors, plus tau times the distance the weights move from the start, plus a penalty on weights above a soft cap.

A state target is a share. For an area, an AGI group and an item, the condition is: the area's amount of the item among
the group's records, less the IRS's share of the area times the file's national amount of the item in the group (the
sum over every area), is zero. The national amount is the file's own, at the weights the solve finds. The non-filer
targets by state and age band have the same form, with one group for the non-filers.

As in solver.py, the solve searches over one multiplier per target rather than over the weights themselves. Given the
multipliers, record i's weight in area s is

    w_is = w0_i x p0_is x exp(x_i' lambda_national + z_i' (lambda_s - mu_g)),

where w0_i is the record's starting weight, p0_is its starting share in area s, x_i and z_i its amounts of the items
of the national and the state targets, lambda_national the national targets' multipliers, lambda_s area s's
multipliers (zero for a cell with no target), and mu_g the group's K numbers, one per item: the sum over the areas of
the area's share times its multiplier. mu_g enters every area's exponent with a minus sign because every area's amount
is part of the national amount that each share condition subtracts. Newton's method finds the multipliers. Each Newton
step solves a linear system with one row per multiplier: about 1,300 national multipliers and about 21,000 state ones.

Without the mu_g terms, a state multiplier for one area and AGI group would move only the weights of that group's
records in that area, and the state part of the system would break into about 580 small blocks: one for each area and
AGI group, and one for each state's non-filers. The mu_g terms tie the areas of a group together. The tie is carried
by 2K extra unknowns for each group, added to the dense part of the system: the change in mu_g, and the change in the
group's national amounts of the K items. With these unknowns written out, each area's block depends only on its own
multipliers and on the group's extra unknowns, and the blocks are again small and independent. The blocks are solved
one at a time, which leaves a dense system the size of the national targets plus the extra unknowns (about 2,300
rows). That system is symmetric but not positive definite (the rows of the extra unknowns have zeros on the diagonal),
and it is factored by LU decomposition, not Cholesky. Records above their soft cap tie their areas together in a second
way. Up to the 256 capped records whose soft cap couples their areas most strongly are handled directly by a small
low-rank update (the Woodbury identity). Every remaining capped record enters the main system through an approximation
that keeps its exact national curvature, exact national-to-area border, and exact within-area diagonal curvature (using
that diagonal curvature in the group's mu_g rows as well, so shifting a group's area multipliers and mu_g together
stays exact). Conjugate gradients then solves the full Hessian, including all remaining cross-area cap terms, using
that factorization as an approximate inverse. See FEATURES.md, "State weights".

When every area of a group has a target for an item and the shares sum to one, the item's conditions are not
independent: their sum is zero whatever the weights. The system stays solvable because each condition's standard
error adds a positive amount to its diagonal; the common part of the item's multipliers is then set by the standard
errors alone.
"""
import argparse
from concurrent.futures import ThreadPoolExecutor
import json
import os
import pickle
import sys
import time

import numpy as np
import pandas as pd
import pyarrow as pa
import pyarrow.parquet as pq
import scipy.linalg as sl
import scipy.sparse as sp

from shared import common
from national_income import final as NIF
from reweight import solver as SV
from reweight import sparse_table
from reweight import state_targets as ST
from reweight import state_weights as SW


# The gradient is the vector of the cost's slopes with respect to the multipliers; the solve stops when its largest
# entry is below the stopping size. A year that runs out of Newton steps with its largest gradient within NEAR times the
# stopping size is used and named in the log. Beyond that, the year's files are written and the job fails.
NEAR = 10.0
# For groups whose national-to-state border is built with dense matrices, build this many areas at a time.
BORDER_AREAS = 27
# Groups where the product of the national and state tables' densities is below this use the sparse border path.
SPARSE_BORDER_DENSITY = 0.12
# In the sparse border path, items held by at least this share of a group's records skip slicing the sparse table.
SPARSE_ITEM_DENSE_FRAC = 0.8
# Row chunk size for the national Hessian block (keeps the temporary scaled-X buffer to about 86 MB).
HNN_CHUNK = 8192
# Minimum row count and per-thread chunk size for parallelizing row-wise work in evaluate().
PARALLEL_MIN_ROWS = 4096
PARALLEL_MIN_CHUNK = 2048
# At most this many capped records whose soft cap couples areas most strongly enter the small low-rank update; all
# remaining capped records enter the main system through the diagonal-in-area approximation.
WOODBURY_TOP = 256
# Linear-system tolerance ceiling right after a fresh factorization, so factored Newton steps stay sharp.
FRESH_FACTOR_TOL = 1e-3
say = SW.say


def _n_threads():
    for k in ('REBUILD_THREADS', 'OMP_NUM_THREADS', 'OPENBLAS_NUM_THREADS', 'SLURM_CPUS_PER_TASK'):
        v = os.environ.get(k)
        if v and v.isdigit() and int(v) > 0:
            return int(v)
    if hasattr(os, 'sched_getaffinity'):
        return min(8, len(os.sched_getaffinity(0)))
    return min(8, os.cpu_count() or 1)


# ---- Setting up the problem ----

def national_setup(w0, F, T, se, identity, averages, fixed, rho):
    """The national targets in the form the solve uses. Records that are held fixed (the Forbes list) are taken out:
    their amounts are subtracted from the targets, as solver.solve does. Each target's record amounts are divided by
    the target's size, on the same scale as solver._solve. Returns the scaled record amounts X (free records by
    targets), the scaled targets t, the standard errors, and what the targets that are averages need. F and X are
    sparse matrices, which store only the entries that are not zero (sparse_table.py); X is in the layout by row."""
    F = sp.csc_matrix(F)
    fixed = np.asarray(fixed, bool)
    free = ~fixed
    m = len(T)
    averages = list(averages) if averages is not None else [None] * m
    if fixed.any():
        wf = w0[fixed]
        T_free = T - sparse_table.records(F, fixed).toarray(order='C').T @ wf   # the few fixed records, written out in full
        offset, extra = np.zeros(m), np.full(m, np.nan)
        av_free = [None] * m
        for j, a in enumerate(averages):
            if a is None:
                continue
            mem, v, mm = a
            mem, v = np.asarray(mem, bool), np.asarray(v, float)
            offset[j] = -float((wf * mem[fixed] * (v[fixed] - mm)).sum())
            extra[j] = float(wf[mem[fixed]].sum())
            av_free[j] = (mem[free], v[free], mm)
        size_of = np.abs(T).astype(float)
    else:
        T_free, offset, extra, av_free, size_of = T, None, None, averages, None
    G, Tl, size, member = SV._conditions(w0[free], sparse_table.records(F, free), T_free, av_free, offset, extra, size_of)
    W = float(w0[free].sum())
    X = sparse_table.scale_columns(G, W / size).tocsr()
    del G
    is_avg = np.array([mm is not None for mm in member])
    return dict(free=free, W=W, X=X, t=Tl / size, size=size, member=member, is_avg=is_avg, extra=extra, se=np.asarray(se, float),
                rho=np.asarray(rho, float), free_target=~np.asarray(identity, bool))


# ---- The dual problem and Newton's method ----

class Joint:
    """The integrated solve's dual problem: its value, its gradient, and Newton's method on it.

    The dual problem is a function of the multipliers alone. Given the multipliers, every area weight follows from the
    formula in the module docstring, and the dual's gradient for a target is where the target lands less its value
    (plus an allowance for the target's standard error). For a share condition, where the target lands is the area's
    amount less the share times the national amount, and its value is zero apart from the fixed records' amounts.
    Newton's method looks for the multipliers at which every gradient is zero. All amounts are on the solver's scale:
    weights are shares of the free records' total starting weight W, and each target is divided by its size.

    Inputs. w0_free: the free records' starting weights. P0 [records, areas]: their starting shares. nat: the national
    targets from national_setup; each group keeps its records' rows of X, with the targets its records reach, written
    out in full (a group reaches about half the targets, and the groups' tables together take about 2 GB). groups: one dict for each AGI group of filers and one for the non-filers, holding rows
    (the group's records among the free records), Z [records in the group, items] (the state items), T, se, share and
    fixed [areas, items] (the state targets at the starting weights, NaN where there is none; their standard errors;
    the IRS's shares; the amounts that fixed records already put there), and size [items] (the scale of each item's
    targets). tau: the weight on the move from the start. tol: the stopping size of the gradient. soft: (U, beta), each
    free record's soft cap and the cap's strength."""

    def __init__(self, w0_free, P0, nat, groups, tau, tol, soft):
        self.W, self.tau, self.tol, self.nat = nat['W'], float(tau), float(tol), nat
        self.mN = nat['X'].shape[1]
        self.A = P0.shape[1]
        self.p_rec = w0_free / self.W
        self.t_N = nat['t']
        self.groups = []
        n_state, n_aux = 0, 0
        self.dropped_no_holder = 0
        U, beta = soft
        U_s = U / self.W
        c_all = beta / (self.tau * U_s ** 2)      # the cap's strength c and the cap U per free record, on the solver's scale
        for g in groups:
            r = g['rows']
            Xg = nat['X'][r]
            cols = np.flatnonzero(sparse_table.reached(Xg))
            scale = self.W / g['size']
            Z = g['Z'] * scale[None, :]
            have = (Z != 0).any(0)
            mask = np.isfinite(g['T']) & have[None, :]
            self.dropped_no_holder += int((np.isfinite(g['T']) & ~have[None, :]).sum())
            # An item with no target in the group has no multiplier there. Each target with a multiplier gets a place
            # pos in the vector of state multipliers. A target with standard error se adds 0.5 x nu x lambda^2 to the
            # dual, with nu = tau x (se / size)^2: the larger the standard error, the further the target may be missed.
            keep = mask.any(0)
            Z, mask = Z[:, keep], mask[:, keep]
            g = {**g, 'T': g['T'][:, keep], 'se': g['se'][:, keep], 'fixed': g['fixed'][:, keep], 'size': g['size'][keep],
                 'share': g['share'][:, keep]}
            K = Z.shape[1]
            p0 = n_state
            n_state_g = int(mask.sum())
            p1 = p0 + n_state_g
            pos = np.full((self.A, K), -1, dtype=np.int64)
            pos[mask] = p0 + np.arange(n_state_g)
            pos_loc = np.full((self.A, K), -1, dtype=np.int64)
            pos_loc[mask] = np.arange(n_state_g)
            n_state = p1
            areas_meta = []
            q = 0
            for s in range(self.A):
                ks = np.flatnonzero(mask[s])
                if len(ks):
                    q1 = q + len(ks)
                    assert np.array_equal(pos[s, ks], np.arange(p0 + q, p0 + q1))
                    areas_meta.append((s, ks, q, q1, p0 + q, p0 + q1))
                    q = q1
            assert q == n_state_g
            share = np.where(mask, np.nan_to_num(g['share']), 0.0)
            # The value of a share condition. The fixed records' amounts do not move: the condition on the free
            # records is the share times the fixed records' national amount of the item, less their amount in the
            # area, divided by the item's size.
            t = np.where(mask, (share * g['fixed'].sum(0)[None, :] - g['fixed']) / g['size'][None, :], 0.0)
            nu = np.where(mask, self.tau * (np.nan_to_num(g['se']) / g['size'][None, :]) ** 2, 0.0)
            assert (nu[mask] > 0).all(), 'a state target with no positive standard error'
            iu, ju = np.triu_indices(K)
            # The group's 2K extra unknowns in the dense part of the Newton system: yrows for the change in mu_g,
            # zrows for the change in the group's national amounts of the items. dense lists the dense rows the
            # group's blocks touch: its national targets, then its extra unknowns.
            yrows, zrows = n_aux + np.arange(K), n_aux + K + np.arange(K)
            n_aux += 2 * K
            dense = np.concatenate([cols, self.mN + yrows, self.mN + zrows])
            Xg_c = Xg[:, cols].tocsr()
            X = Xg_c.toarray(order='C')
            x_dens = Xg_c.nnz / max(X.size, 1)
            z_dens = int(np.count_nonzero(Z)) / max(Z.size, 1)
            use_sparse_border = (x_dens * z_dens) < SPARSE_BORDER_DENSITY
            grp = dict(rows=r, X=X, cols=cols, Z=Z, Z2=Z[:, iu] * Z[:, ju], z_norm2=(Z ** 2).sum(1), iu=iu, ju=ju,
                       P=(w0_free[r, None] / self.W) * P0[r], p=self.p_rec[r], mask=mask, pos=pos,
                       pos_loc=pos_loc, p0=p0, p1=p1, n_state=n_state_g, areas=areas_meta,
                       t=t, nu=nu, share=share, c=c_all[r], U=U_s[r],
                       yrows=yrows, zrows=zrows, dense=dense, use_sparse_border=use_sparse_border)
            if use_sparse_border:
                z_acts = [np.flatnonzero(Z[:, k]) for k in range(K)]
                grp['X_csr'] = Xg_c
                grp['X_csc_T'] = Xg_c.T
                grp['z_acts'] = z_acts
                grp['z_vals'] = [Z[act, k].copy() for k, act in enumerate(z_acts)]
                grp['order_k'] = sorted(range(K), key=lambda k: len(z_acts[k]), reverse=True)
                grp['mask_k'] = [(bool(mask[:, k].any()), bool(mask[:, k].all()), mask[:, k], pos_loc[mask[:, k], k])
                                 for k in range(K)]
            else:
                grp['Z_F'] = np.asfortranarray(Z)
            self.groups.append(grp)
        self.mS, self.mA = n_state, n_aux
        self.t = np.zeros(self.mN + self.mS)                # the targets: national first, then the state targets in order of pos
        self.t[:self.mN] = self.t_N
        for g in self.groups:
            self.t[self.mN + g['p0']:self.mN + g['p1']] = g['t'][g['mask']]
        self.nu = np.zeros_like(self.t)                      # each target's nu, in the same order
        for g in self.groups:
            self.nu[self.mN + g['p0']:self.mN + g['p1']] = g['nu'][g['mask']]
        self.steps, self.calls, self.refactors = 0, 0, 0
        self.F = None
        self._need_refactor = True
        self._factor_capped = 0
        self.last_step = {}
        self.timing = {}
        self._nt = _n_threads()
        self._pool = ThreadPoolExecutor(max_workers=self._nt) if self._nt > 1 else None
        max_ng = max((len(g['rows']) for g in self.groups), default=0)
        max_nc = max((len(g['cols']) for g in self.groups), default=0)
        self._hv_buf = np.empty((max_ng, self.A))
        self._y_buf = np.empty(HNN_CHUNK * max_nc)

    def close(self):
        if self._pool is not None:
            self._pool.shutdown(wait=False)
            self._pool = None

    # --- The national targets' standard errors. A target that is an average has its standard error on the average, so
    #     on the solver's scale it depends on the weight of the group the average is over. ---
    def scaled_se(self, w_free):
        n = self.nat
        gw = SV._group_weight(w_free, n['member'], n['extra'])
        return np.where(n['is_avg'], n['se'] * np.nan_to_num(gw), n['se']) / n['size'] * n['free_target']

    def set_national_penalty(self, s):
        n = self.nat
        self.nu_N = self.tau * s ** 2 / n['rho'] * n['free_target']
        self.nu[:self.mN] = self.nu_N
        self._need_refactor = True

    # --- The vector of multipliers holds the national multipliers first, then the state multipliers in order of pos. ---
    def split(self, lam):
        """The national multipliers, and for each group a matrix [areas, items] of its state multipliers (0 where a
        cell has no target)."""
        out = []
        for g in self.groups:
            L = np.zeros_like(g['t'])
            L[g['mask']] = lam[self.mN + g['p0']:self.mN + g['p1']]
            out.append(L)
        return lam[:self.mN], out

    @staticmethod
    def exponents(g, L):
        """What each area's records get in their exponent from the state multipliers L [areas, items] of the group:
        the area's multipliers less mu_g, the sum over the areas of the share times the multiplier. Every area gets the
        mu_g term, including an area with no target for the item."""
        return L - (g['share'] * L).sum(0)[None, :]

    @staticmethod
    def by_condition(g, R):
        """Amounts by area and item, R [areas, items], as the group's share conditions see them: each cell's amount
        less its share of the sum over every area, at the cells with a target."""
        return (R - g['share'] * R.sum(0)[None, :])[g['mask']]

    def _map_rows(self, n_rows, fn):
        if self._pool is None or n_rows < PARALLEL_MIN_ROWS:
            fn(0, n_rows)
            return
        step = max(PARALLEL_MIN_CHUNK, (n_rows + self._nt - 1) // self._nt)
        starts = range(0, n_rows, step)
        list(self._pool.map(lambda r0: fn(r0, min(r0 + step, n_rows)), starts))

    def _build_ls_cache(self, lam, step):
        lN, ls = self.split(lam)
        dN, dls = self.split(step)
        cache = []
        for g, L, dL in zip(self.groups, ls, dls):
            n_g = len(g['p'])
            z0 = np.empty((n_g, self.A))
            np.matmul(g['Z'], self.exponents(g, L).T, out=z0)
            zN0 = g['X'] @ lN[g['cols']]
            dz = np.empty((n_g, self.A))
            np.matmul(g['Z'], self.exponents(g, dL).T, out=dz)
            dzN = g['X'] @ dN[g['cols']]
            def _add(r0, r1, z0=z0, zN0=zN0, dz=dz, dzN=dzN):
                z0[r0:r1] += zN0[r0:r1, None]
                dz[r0:r1] += dzN[r0:r1, None]
            self._map_rows(n_g, _add)
            cache.append((z0, dz))
        return cache

    def evaluate(self, lam, ls_cache=None, a=1.0):
        """The dual's value at the multipliers lam, and for each group the area weights E [records, areas] and the
        national weights e [records], on the solver's scale. The soft cap acts on a record's national weight; the
        record's area weights are then scaled to sum to it. Returns infinity if a weight overflows."""
        if ls_cache is None:
            lN, ls = self.split(lam)
        val, fields = 0.0, []
        with np.errstate(over='ignore', invalid='ignore', divide='ignore', under='ignore'):
            for gi, g in enumerate(self.groups):
                n_g = len(g['p'])
                P = g['P']
                E = np.empty((n_g, self.A))
                e = np.empty(n_g)
                if ls_cache is None:
                    zN = g['X'] @ lN[g['cols']]
                    np.matmul(g['Z'], self.exponents(g, ls[gi]).T, out=E)
                    def _fused(r0, r1, E=E, zN=zN, P=P, e=e):
                        with np.errstate(over='ignore', invalid='ignore', divide='ignore', under='ignore'):
                            Ec = E[r0:r1]
                            Ec += zN[r0:r1, None]
                            np.exp(Ec, out=Ec)
                            Ec *= P[r0:r1]
                            e[r0:r1] = Ec.sum(1)
                    self._map_rows(n_g, _fused)
                else:
                    z0, dz = ls_cache[gi]
                    def _fused_ls(r0, r1, E=E, z0=z0, dz=dz, P=P, e=e, a=a):
                        with np.errstate(over='ignore', invalid='ignore', divide='ignore', under='ignore'):
                            Ec = E[r0:r1]
                            np.multiply(dz[r0:r1], a, out=Ec)
                            Ec += z0[r0:r1]
                            np.exp(Ec, out=Ec)
                            Ec *= P[r0:r1]
                            e[r0:r1] = Ec.sum(1)
                    self._map_rows(n_g, _fused_ls)
                if not np.isfinite(e).all():
                    return np.inf, None
                over = (g['p'] > 0) & (e > g['U'])
                if over.any():
                    Ao = e[over]
                    po, co, Uo = g['p'][over], g['c'][over], g['U'][over]
                    zt = np.log(Ao / po)
                    eo = SV._soft_weights(zt, po, co, Uo)
                    e[over] = eo
                    E[over] *= (eo / Ao)[:, None]
                    # Above the cap, keep the unsimplified form eo * log(Ao / eo) - (co / 2) * (eo - Uo)^2 so small
                    # rounding errors in eo do not get multiplied by co * Uo during the line search.
                    val += float((eo * np.log(Ao / eo) - 0.5 * co * (eo - Uo) ** 2).sum())
                val += float((e - g['p']).sum())
                if not np.isfinite(val):
                    return np.inf, None
                fields.append((E, e))
        val += -float(self.t @ lam) + 0.5 * float((self.nu * lam ** 2).sum())
        return val, fields

    def gradient(self, lam, fields):
        """For each target: where it lands under the weights in fields, less its value, plus nu x its multiplier. A
        share condition lands at the area's amount less the share times the national amount."""
        out = np.zeros(self.mN + self.mS)
        for g, (E, e) in zip(self.groups, fields):
            out[g['cols']] += g['X'].T @ e
            R = (g['Z'].T @ E).T                            # [areas, items]: the free records' amounts by area
            out[self.mN + g['p0']:self.mN + g['p1']] = self.by_condition(g, R) - g['t'][g['mask']]
        out[:self.mN] -= self.t_N
        return out + self.nu * lam

    # --- The Newton step. The Hessian is the matrix of the dual's second derivatives with respect to the multipliers.
    #     A Newton step solves Hessian x step = -gradient using conjugate gradients against the full Hessian
    #     (hess_vec). The approximate inverse (factor / arrow / inverse) is built in parts: up to WOODBURY_TOP capped
    #     records are handled directly by a small low-rank update, and every other capped record enters the main system
    #     with its exact national curvature, exact national-to-area border, and exact within-area diagonal curvature
    #     (with the mu_g rows built from that diagonal so shifting a group's area multipliers and mu_g together stays
    #     exact). ---
    def capped(self, g, e):
        """The records of the group whose national weight e is above their soft cap, and for each the amount kappa =
        e x ce / (1 + ce) that the cap takes off the Hessian's curvature in that record's direction."""
        idx = np.flatnonzero(e > g['U'])
        ce = g['c'][idx] * e[idx]
        return idx, e[idx] * ce / (1.0 + ce)

    def count_capped(self, fields):
        """Total number of records currently above their soft cap across all groups."""
        return sum(int((e > g['U']).sum()) for g, (_, e) in zip(self.groups, fields))

    def factor(self, fields):
        """Factor the approximate Hessian, in five steps, without storing a full border matrix across every group.

        1. Choose up to WOODBURY_TOP capped records whose soft cap couples areas most strongly for step 5, and assemble
           the dense head (national multipliers plus each group's 2K extra unknowns) and each area's small state block.
           The chosen records enter step 1 at their uncapped weights so step 5 can subtract their exact cap terms. For
           every other capped record i, with kappa_i = e_i x c_i e_i / (1 + c_i e_i) and area shares q_is = E_is / e_i:
           - the national block and the national-by-y rows use e_eff_i = e_i / (1 + c_i e_i);
           - the national-to-area border uses E_eff_is = e_eff_i x q_is;
           - each area's diagonal block M_a and the mu_g-by-area border use E_diag_is = E_eff_is + kappa_i q_is (1 - q_is);
           - the group's mu_g-by-mu_g block M_e uses e_y_i = sum over areas of E_diag_is, matching the kept area
             diagonals so shifting a group's area multipliers and mu_g together stays exact.
           The rows of the system are then:
           - a state multiplier of area a, item k: its block M_a plus nu on the diagonal (the state blocks); minus
             M_a's row k against the group's y unknowns; minus the cell's share against the group's z unknown of item k;
             and the border against the national multipliers;
           - the group's y unknowns (the change in mu_g): M_e against themselves; the identity against the z unknowns;
             minus the national-by-item curvature against the national multipliers;
           - the group's z unknowns (the change in the national amounts): zero against themselves.
        2. Scale every row and column so that the diagonal is 1 (a y unknown by the square root of M_e's diagonal, a z
           unknown by the inverse of that).
        3. For each group, build its own border using E_eff, scale it, factor each state block into L, precompute the
           small block inverses L^-1 for arrow(), solve L C = border', subtract C' C from the dense head, and drop the
           border.
        4. Factor what remains of the dense head by LU decomposition; it is symmetric but not positive definite.
        5. Add the exact soft-cap terms of the up to WOODBURY_TOP chosen records by a small low-rank update."""
        t0 = time.time()
        mN, mS, mA = self.mN, self.mS, self.mA
        nD = mN + mA
        # Scan capped records across groups and pick up to WOODBURY_TOP whose soft cap couples areas most strongly.
        cap_info = []
        wood_cands = []
        total_capped = 0
        for gi, (g, (E, e)) in enumerate(zip(self.groups, fields)):
            idx = np.flatnonzero(e > g['U'])
            if len(idx):
                total_capped += len(idx)
                ei = e[idx]
                ce = g['c'][idx] * ei
                inv = 1.0 / (1.0 + ce)
                e_eff_i = ei * inv
                kappa = ei * (ce * inv)
                q = E[idx] / ei[:, None]
                score = kappa * (1.0 - (q ** 2).sum(1)) * g['z_norm2'][idx]
                pos_s = np.flatnonzero(score > 0.0)
                if len(pos_s):
                    # Keep at most WOODBURY_TOP candidates per group before merging across groups.
                    if len(pos_s) > WOODBURY_TOP:
                        top_loc = pos_s[np.argpartition(score[pos_s], -WOODBURY_TOP)[-WOODBURY_TOP:]]
                    else:
                        top_loc = pos_s
                    for loc in top_loc:
                        wood_cands.append((float(score[loc]), gi, int(loc)))
                cap_info.append((idx, e_eff_i, kappa, q))
            else:
                cap_info.append(None)
        wood_locs_by_g = {}
        if wood_cands:
            if len(wood_cands) > WOODBURY_TOP:
                wood_cands.sort(reverse=True)
                wood_cands = wood_cands[:WOODBURY_TOP]
            for _, gi, loc in wood_cands:
                wood_locs_by_g.setdefault(gi, []).append(loc)

        H = np.zeros((nD, nD))
        dS, dA = np.zeros(mS), np.zeros(mA)
        group_blocks = []
        group_R = []
        group_eff_patch = []
        wood_spec = []
        # First pass over groups: dense head H, extra-unknown scales dA, and state area blocks D (filling dS).
        for gi, (g, (E, e), ci) in enumerate(zip(self.groups, fields, cap_info)):
            X, Z, cols, nu = g['X'], g['Z'], g['cols'], g['nu']
            yr, zr = mN + g['yrows'], mN + g['zrows']
            if ci is not None:
                idx, e_eff_i, kappa, q = ci
                wlocs = wood_locs_by_g.get(gi)
                if wlocs:
                    wloc_arr = np.array(sorted(wlocs), dtype=np.int64)
                    wood_spec.append((gi, idx[wloc_arr], np.sqrt(kappa[wloc_arr]), q[wloc_arr]))
                    keep = np.ones(len(idx), dtype=bool)
                    keep[wloc_arr] = False
                    idx_d, e_eff_d, kap_d, q_d = idx[keep], e_eff_i[keep], kappa[keep], q[keep]
                else:
                    idx_d, e_eff_d, kap_d, q_d = idx, e_eff_i, kappa, q
                if len(idx_d):
                    E_eff_d = e_eff_d[:, None] * q_d
                    E_diag_d = E_eff_d + (kap_d[:, None] * q_d) * (1.0 - q_d)
                    e_eff = e.copy()
                    e_eff[idx_d] = e_eff_d
                    e_y = e.copy()
                    e_y[idx_d] = E_diag_d.sum(1)
                    E_diag = E.copy()
                    E_diag[idx_d] = E_diag_d
                    group_eff_patch.append((idx_d, E_eff_d))
                else:
                    e_eff, e_y, E_diag = e, e, E
                    group_eff_patch.append(None)
            else:
                e_eff, e_y, E_diag = e, e, E
                group_eff_patch.append(None)
            # The national part of the Hessian, X' diag(e_eff) X, built in row chunks to bound memory.
            n_g, nc = X.shape
            sqe = np.sqrt(e_eff)
            H_g = np.zeros((nc, nc), order='F')
            for r0 in range(0, n_g, HNN_CHUNK):
                r1 = min(r0 + HNN_CHUNK, n_g)
                nr = r1 - r0
                yb = self._y_buf[:nr * nc].reshape(nr, nc)
                np.multiply(X[r0:r1], sqe[r0:r1, None], out=yb)
                H_g = sl.blas.dsyrk(1.0, yb.T, beta=1.0, c=H_g, trans=0, lower=1, overwrite_c=1)
            iu_nc = np.triu_indices(nc, 1)
            H_g[iu_nc] = H_g[(iu_nc[1], iu_nc[0])]
            H[np.ix_(cols, cols)] += H_g
            K = Z.shape[1]
            # The group's extra unknowns: national-by-item uses e_eff; M_e uses e_y = sum over areas of E_diag.
            XeZ = X.T @ (Z * e_eff[:, None])
            H[np.ix_(cols, yr)] -= XeZ
            H[np.ix_(yr, cols)] -= XeZ.T
            Me = Z.T @ (Z * e_y[:, None])
            H[np.ix_(yr, yr)] += Me
            H[yr, zr] = 1.0
            H[zr, yr] = 1.0
            dA[g['yrows']] = np.sqrt(np.diag(Me)) + 1e-300
            dA[g['zrows']] = 1.0 / dA[g['yrows']]
            R = g['Z2'].T @ E_diag
            group_R.append(R)
            full = np.zeros((K, K))
            g_blocks = []
            for s, ks, q0, q1, gp0, gp1 in g['areas']:
                full[g['iu'], g['ju']] = R[:, s]
                full[g['ju'], g['iu']] = R[:, s]
                D = full[np.ix_(ks, ks)].copy()
                D[np.diag_indices(len(ks))] += nu[s, ks]
                dS[gp0:gp1] = np.diag(D)
                g_blocks.append(dict(s=s, ks=ks, q0=q0, q1=q1, gp0=gp0, gp1=gp1, D=D))
            group_blocks.append(g_blocks)
        dN = np.sqrt(np.diag(H)[:mN] + self.nu_N) + 1e-300
        dD = np.concatenate([dN, dA])
        dS = np.sqrt(dS) + 1e-300
        H /= dD[:, None]
        H /= dD[None, :]
        H[np.diag_indices(mN)] += self.nu_N / dN ** 2 + 1e-12
        t_asm = time.time() - t0
        t_elim = 0.0
        # Second pass over groups: build each group's border using E_eff, eliminate its state blocks into H, and store
        # the small block inverses for arrow().
        group_C = []
        group_Linv = []
        for g, (E, e), R, g_blocks, eff_patch in zip(self.groups, fields, group_R, group_blocks, group_eff_patch):
            tb0 = time.time()
            cols, share = g['cols'], g['share']
            dense = g['dense']
            n_cols = len(cols)
            K = g['Z'].shape[1]
            n_state_g = g['n_state']
            p0, p1 = g['p0'], g['p1']
            if n_state_g == 0:
                group_C.append(np.zeros((0, len(dense))))
                group_Linv.append(None)
                continue
            if eff_patch is not None:
                E_eff = E.copy()
                E_eff[eff_patch[0]] = eff_patch[1]
            else:
                E_eff = E
            B_g = np.zeros((len(dense), n_state_g))
            X, Z = g['X'], g['Z']
            n_g = len(E)
            if g['use_sparse_border']:
                Xc, XcT = g['X_csr'], g['X_csc_T']
                z_acts, z_vals, mask_k = g['z_acts'], g['z_vals'], g['mask_k']
                dense_thresh = int(SPARSE_ITEM_DENSE_FRAC * n_g)
                def _do_k(k):
                    any_m, all_m, ms, pk = mask_k[k]
                    act = z_acts[k]
                    if not any_m or len(act) == 0:
                        return
                    if len(act) >= dense_thresh:
                        Ek = (E_eff if all_m else E_eff[:, ms]) * Z[:, k:k + 1]
                        Bk = XcT @ Ek
                    else:
                        Ea = E_eff[act]
                        Ek = (Ea if all_m else Ea[:, ms]) * z_vals[k][:, None]
                        Bk = Xc[act].T @ Ek
                    B_g[:n_cols, pk] = Bk
                if self._pool is not None:
                    list(self._pool.map(_do_k, g['order_k']))
                else:
                    for k in g['order_k']:
                        _do_k(k)
            else:
                ZF = g['Z_F']
                EF = np.asfortranarray(E_eff)
                areas_g = g['areas']
                for a0 in range(0, len(areas_g), BORDER_AREAS):
                    batch = areas_g[a0:a0 + BORDER_AREAS]
                    q0, q1 = batch[0][2], batch[-1][3]
                    R64 = np.empty((n_g, q1 - q0), order='F')
                    def _fill_area(item, q0=q0, R64=R64, EF=EF, ZF=ZF):
                        s, ks, bq0, bq1, _, _ = item
                        es = EF[:, s]
                        c0 = bq0 - q0
                        for j, k in enumerate(ks):
                            np.multiply(ZF[:, k], es, out=R64[:, c0 + j])
                    if self._pool is not None:
                        list(self._pool.map(_fill_area, batch))
                    else:
                        for item in batch:
                            _fill_area(item)
                    B_g[:n_cols, q0:q1] = X.T @ R64
            full = np.zeros((K, K))
            for b in g_blocks:
                s, ks, q0, q1 = b['s'], b['ks'], b['q0'], b['q1']
                full[g['iu'], g['ju']] = R[:, s]
                full[g['ju'], g['iu']] = R[:, s]
                B_g[n_cols:n_cols + K, q0:q1] = -full[:, ks]
                B_g[n_cols + K + ks, np.arange(q0, q1)] = -share[s, ks]
            B_g /= dD[dense, None]
            B_g /= dS[p0:p1][None, :]
            tb1 = time.time()
            t_asm += tb1 - tb0
            C_g = np.empty((n_state_g, len(dense)))
            nb = len(g_blocks)
            mmax = max(b['q1'] - b['q0'] for b in g_blocks)
            Linv = np.zeros((nb, mmax, mmax))
            pad_parts = []
            for bi, b in enumerate(g_blocks):
                q0, q1, gp0, gp1 = b['q0'], b['q1'], b['gp0'], b['gp1']
                sz = q1 - q0
                ds_b = dS[gp0:gp1]
                D = b['D']
                D /= ds_b[:, None]
                D /= ds_b[None, :]
                D[np.diag_indices(sz)] += 1e-12
                L = sl.cholesky(D, lower=True, check_finite=False)
                del b['D']
                C_g[q0:q1] = sl.solve_triangular(L, B_g[:, q0:q1].T, lower=True, check_finite=False)
                Linv[bi, :sz, :sz] = sl.solve_triangular(L, np.eye(sz), lower=True, check_finite=False)
                pad_parts.append(bi * mmax + np.arange(sz))
            del B_g
            S_g = sl.blas.dsyrk(1.0, C_g.T, trans=0, lower=1)
            iu_d = np.triu_indices(len(dense), 1)
            S_g[iu_d] = S_g[(iu_d[1], iu_d[0])]
            H[np.ix_(dense, dense)] -= S_g
            group_C.append(C_g)
            group_Linv.append((nb, mmax, Linv, np.concatenate(pad_parts)))
            t_elim += time.time() - tb1
        t_lu0 = time.time()
        lu = sl.lu_factor(H, check_finite=False)
        assert np.isfinite(lu[0]).all() and (np.abs(np.diag(lu[0])) > 0).all(), 'the dense part of the Newton system is singular'
        self.F = dict(group_Linv=group_Linv, group_C=group_C, lu=lu, dN=dN, dA=dA, dS=dS, d=np.concatenate([dN, dS]))
        self.F['wood'] = self._cap_woodbury(wood_spec)
        t_elim += time.time() - t_lu0
        self._factor_capped = total_capped
        self._need_refactor = False
        self.refactors += 1
        self.timing = {'assemble': t_asm, 'eliminate': t_elim}

    def _cap_woodbury(self, wood_spec):
        """Small low-rank update (at most WOODBURY_TOP records) adding the exact soft-cap terms of the capped records
        whose cap couples areas most strongly. Uses the Woodbury identity on top of the factored main system."""
        r = sum(len(idx) for _, idx, _, _ in wood_spec)
        if r == 0:
            return None
        F, nD = self.F, self.mN + self.mA
        CY = np.zeros((nD, r))
        W = np.zeros((r, r))
        at, parts = 0, []
        for gi, idx, sk, q in wood_spec:
            g = self.groups[gi]
            Zc, Xc = g['Z'][idx], g['X'][idx]
            r_g = len(idx)
            rows = slice(at, at + r_g)
            CY[g['cols'], rows] = (Xc / F['dN'][g['cols']][None, :] * sk[:, None]).T
            linv = F['group_Linv'][gi]
            if linv is not None:
                nb, mmax, Linv, pad_idx = linv
                Y_s = np.empty((g['n_state'], r_g))
                for s, ks, q0, q1, gp0, gp1 in g['areas']:
                    Y_s[q0:q1] = ((q[:, s, None] - g['share'][s, ks][None, :]) * Zc[:, ks]
                                  / F['dS'][gp0:gp1][None, :] * sk[:, None]).T
                buf = np.zeros((nb * mmax, r_g))
                buf[pad_idx] = Y_s
                U_g = np.matmul(Linv, buf.reshape(nb, mmax, r_g)).reshape(nb * mmax, r_g)[pad_idx]
                W[rows, rows] -= U_g.T @ U_g
                CY[g['dense'], rows] -= F['group_C'][gi].T @ U_g
            parts.append(dict(gi=gi, idx=idx, sk=sk, q=q, rows=rows))
            at += r_g
        W -= CY.T @ sl.lu_solve(F['lu'], CY, check_finite=False)
        W = 0.5 * (W + W.T)
        diag = W.diagonal() + 1.0
        didx = np.diag_indices(r)
        jitter = 0.0
        for _ in range(8):
            W[didx] = diag + jitter
            try:
                LW = sl.cholesky(W, lower=True, check_finite=False)
                return dict(r=r, parts=parts, LW=LW, jitter=jitter)
            except sl.LinAlgError:
                jitter = max(1e-10, jitter * 10.0)
        say(f'WARNING: low-rank cap update ({r} records) stayed non-positive-definite after jitter {jitter:.0e}; '
            f'falling back to the main approximate inverse')
        return None

    def arrow(self, r):
        """The inverse of the scaled main system (without the small low-rank cap update) times a vector r [national and
        state multipliers]. Applies each group's precomputed state-block inverses in one batched matrix product."""
        F, mN, nD = self.F, self.mN, self.mN + self.mA
        rN, rS = r[:mN], r[mN:]
        rD = np.zeros(nD)
        rD[:mN] = rN
        ws = []
        for g, linv, C_g in zip(self.groups, F['group_Linv'], F['group_C']):
            if linv is None:
                ws.append(None)
                continue
            nb, mmax, Linv, pad_idx = linv
            buf = np.zeros(nb * mmax)
            buf[pad_idx] = rS[g['p0']:g['p1']]
            w_g = np.matmul(Linv, buf.reshape(nb, mmax, 1)).ravel()[pad_idx]
            rD[g['dense']] -= C_g.T @ w_g
            ws.append(w_g)
        xD = sl.lu_solve(F['lu'], rD, check_finite=False)
        xS = np.empty(self.mS)
        for g, linv, C_g, w_g in zip(self.groups, F['group_Linv'], F['group_C'], ws):
            if w_g is None:
                continue
            nb, mmax, Linv, pad_idx = linv
            buf = np.zeros(nb * mmax)
            buf[pad_idx] = w_g - C_g @ xD[g['dense']]
            xS[g['p0']:g['p1']] = np.matmul(Linv.transpose(0, 2, 1), buf.reshape(nb, mmax, 1)).ravel()[pad_idx]
        return np.concatenate([xD[:mN], xS])

    def inverse(self, r):
        """The approximate inverse of the scaled Hessian times a scaled vector r: arrow() plus the small low-rank cap
        update when present. Kept across steps and used in conjugate gradients."""
        v = self.arrow(r)
        wood = self.F['wood']
        if wood is None:
            return v
        d = self.F['d']
        lN, ls = self.split(v / d)
        a = np.zeros(wood['r'])
        for part in wood['parts']:
            g, idx = self.groups[part['gi']], part['idx']
            dz = (g['X'][idx] @ lN[g['cols']])[:, None] + g['Z'][idx] @ self.exponents(g, ls[part['gi']]).T
            a[part['rows']] = part['sk'] * (part['q'] * dz).sum(1)
        u = sl.cho_solve((wood['LW'], True), a, check_finite=False)
        back = np.zeros(self.mN + self.mS)
        for part in wood['parts']:
            g, idx = self.groups[part['gi']], part['idx']
            c = part['sk'] * u[part['rows']]
            back[g['cols']] += g['X'][idx].T @ c
            R = (g['Z'][idx].T @ (c[:, None] * part['q'])).T
            back[self.mN + g['p0']:self.mN + g['p1']] = self.by_condition(g, R)
        return v + self.arrow(back / d)

    def hess_vec(self, v, fields, cap_cache):
        """The full Hessian, unscaled and with every term, times a vector v."""
        lN, ls = self.split(v)
        out = np.zeros(self.mN + self.mS)
        for gi, (g, L, (E, e)) in enumerate(zip(self.groups, ls, fields)):
            n_g = len(e)
            buf = self._hv_buf[:n_g]
            np.matmul(g['Z'], self.exponents(g, L).T, out=buf)
            zN = g['X'] @ lN[g['cols']]
            idx, kappa, q = cap_cache[gi]
            if len(idx):
                dz_idx = buf[idx] + zN[idx, None]
                corr = (kappa * (q * dz_idx).sum(1))[:, None] * q
            buf += zN[:, None]
            buf *= E
            if len(idx):
                buf[idx] -= corr
            out[g['cols']] += g['X'].T @ buf.sum(1)
            R = (g['Z'].T @ buf).T
            out[self.mN + g['p0']:self.mN + g['p1']] = self.by_condition(g, R)
        return out + self.nu * v

    @staticmethod
    def _forcing_tol(size_g):
        """How accurately to solve the step's linear system: capped at 5% while the gradient is large, then tightening
        in proportion to the gradient down to 1e-10 once the gradient falls to 1e-4."""
        if size_g <= 1e-4:
            return 1e-10
        return min(0.05, float(size_g))

    def _cg_solve(self, g_vec, fields, eta, max_iter):
        """Solve the current Hessian's linear system using conjugate gradients, with the stored factorization
        (self.inverse) as an approximate inverse on the scaling self.F['d']. Returns the step, its relative true
        residual, iteration count, slope along the gradient, and whether it met the tolerance eta."""
        d = self.F['d']
        b = -g_vec / d
        b_inf = float(np.abs(b).max())
        b_2 = float(np.linalg.norm(b))
        if b_inf == 0.0:
            return np.zeros_like(g_vec), 0.0, 0, 0.0, True
        cap_cache = []
        for g, (E, e) in zip(self.groups, fields):
            idx, kappa = self.capped(g, e)
            q = E[idx] / e[idx, None] if len(idx) else None
            cap_cache.append((idx, kappa, q))
        y = np.zeros_like(b)
        r = b.copy()
        z = self.inverse(r)
        zr = float(z @ r)
        if not np.isfinite(zr) or zr <= 0.0:
            return np.zeros_like(g_vec), np.inf, 0, 0.0, False
        p = z.copy()
        best_y, best_res = None, np.inf
        converged = False
        it = 0
        for it in range(1, max_iter + 1):
            pr = float(p @ r)
            if pr <= 0.0:
                p = z.copy()
                pr = zr
            Ap = self.hess_vec(p / d, fields, cap_cache=cap_cache) / d
            pAp = float(p @ Ap)
            if not np.isfinite(pAp) or pAp <= 0.0:
                break
            alpha = pr / pAp
            y = y + alpha * p
            r_old = r
            r = r - alpha * Ap
            res_inf = float(np.abs(r).max())
            res_2 = float(np.linalg.norm(r))
            if res_inf < best_res:
                best_y, best_res = y.copy(), res_inf
            if res_inf <= eta * b_inf and res_2 <= eta * b_2:
                converged = True
                break
            if it < max_iter:
                z_new = self.inverse(r)
                zr_new = float(z_new @ r)
                if not np.isfinite(zr_new) or zr_new <= 0.0:
                    break
                beta = max(0.0, float(z_new @ (r - r_old)) / zr)
                p = z_new + beta * p
                z, zr = z_new, zr_new
        if best_y is not None and best_res < float(np.abs(r).max()):
            y = best_y
            recompute_true = True
        else:
            recompute_true = it > 1 or not converged
        step = y / d
        if recompute_true:
            r_true = b - self.hess_vec(step, fields, cap_cache=cap_cache) / d
            true_res_inf = float(np.abs(r_true).max())
        else:
            true_res_inf = float(np.abs(r).max())
        gs = float(g_vec @ step)
        return step, true_res_inf / max(b_inf, 1e-300), it, gs, converged

    def newton_step(self, g_vec, fields, size_g=None, force_refactor=False):
        """The Newton step for the gradient g_vec, and the relative true residual. Reuses the previous factorization
        as an approximate inverse in conjugate gradients while it stays close enough to the current Hessian, and
        rebuilds it when the solve is slow, inaccurate, or the number of capped records changes significantly."""
        if size_g is None:
            size_g = float(np.abs(g_vec).max())
        eta = self._forcing_tol(size_g)
        n_capped = self.count_capped(fields)
        need = (force_refactor or self.F is None or self._need_refactor
                or abs(n_capped - self._factor_capped) > max(200, 0.25 * self._factor_capped))
        if need:
            self.factor(fields)
            refactored = True
        else:
            refactored = False
        ref_max = 30 if size_g <= 1e-4 else 20
        eta_fresh = min(eta, FRESH_FACTOR_TOL)
        step, residual, iters, gs, conv = self._cg_solve(
            g_vec, fields, eta_fresh if refactored else eta, max_iter=ref_max if refactored else 10
        )
        if not refactored:
            accept_tol = max(10.0 * eta, 1e-8) if size_g <= 1e-4 else max(0.2, 2.0 * eta)
            ok = np.isfinite(residual) and np.isfinite(gs) and gs < 0.0 and (conv or residual <= accept_tol)
            if not ok:
                self.factor(fields)
                refactored = True
                step, residual, iters, gs, conv = self._cg_solve(g_vec, fields, eta_fresh, max_iter=ref_max)
            elif iters > 6 or not conv:
                self._need_refactor = True
        if not np.isfinite(gs) or gs >= 0.0:
            raise RuntimeError(f'Newton step does not point downhill after factoring (slope {gs:.3e}, residual {residual:.3e})')
        self.last_step = dict(refactored=refactored, fcg_iters=iters, n_capped=n_capped, eta=eta)
        return step, residual

    # --- Newton's method, with solver._newton's stopping rule and line search. ---
    def newton(self, lam, budget):
        """Newton steps from the multipliers lam, at most budget of them. Stops when the largest gradient is below the
        stopping size, or when it is below 1e-7 and has not fallen below half its smallest value in five steps. Each
        step is halved, as often as needed, until the dual falls enough; this is the line search. Returns the
        multipliers, the weights and a status."""
        self.calls += 1
        D, fields = self.evaluate(lam)
        best, stuck = np.inf, 0
        for _ in range(budget):
            g = self.gradient(lam, fields)
            size_g = float(np.abs(g).max())
            if size_g < self.tol:
                return lam, fields, 'converged'
            stuck = stuck + 1 if size_g > 0.5 * best else 0
            best = min(best, size_g)
            if stuck >= 5 and size_g < 1e-7:
                return lam, fields, 'converged'
            t0 = time.time()
            self.steps += 1
            step, residual = self.newton_step(g, fields, size_g=size_g)
            t1 = time.time()
            a = 1.0
            gs = float(g @ step)
            assert np.isfinite(gs) and gs < 0.0, f'Newton step must point downhill (slope {gs:.3e})'
            ls_cache = None
            while True:
                if a <= 0.25 and ls_cache is None:
                    ls_cache = self._build_ls_cache(lam, step)
                D_new, f_new = self.evaluate(lam + a * step, ls_cache=ls_cache, a=a)
                if np.isfinite(D_new) and D_new <= D + 1e-4 * a * gs:
                    break
                if np.isfinite(D_new) and D_new <= D + 1e-13 * max(1.0, abs(D)) and \
                        np.abs(self.gradient(lam + a * step, f_new)).max() < size_g:
                    break
                a /= 2
                if a < 1e-12:
                    if not self.last_step.get('refactored', True):
                        # The reused factor's step stalled in the line search: rebuild the factor and retry once.
                        step, residual = self.newton_step(g, fields, size_g=size_g, force_refactor=True)
                        t1 = time.time()
                        a = 1.0
                        ls_cache = None
                        gs = float(g @ step)
                        assert np.isfinite(gs) and gs < 0.0, f'Newton step must point downhill (slope {gs:.3e})'
                        continue
                    return lam, fields, 'converged' if size_g < 100 * self.tol else 'stalled'
            ls_cache = None
            lam, D, fields = lam + a * step, D_new, f_new
            ls_info = self.last_step
            w = self.F['wood']
            cap_jitter = w['jitter'] if w is not None else 0.0
            gN = float(np.abs(g[:self.mN]).max())
            if ls_info['refactored']:
                fac_str = f'factored ({self.timing["assemble"]:.1f} assemble, {self.timing["eliminate"]:.1f} eliminate)'
            else:
                fac_str = 'reused factor'
            say(f'step {self.steps}: largest gradient {size_g:.3e} (national {gN:.3e}), step size {a:.3g}, residual {residual:.1e}, '
                f'fcg {ls_info["fcg_iters"]}, above the cap {ls_info["n_capped"]}, cap jitter {cap_jitter:.0e}, '
                f'{t1 - t0:.1f} s for the step ({fac_str}), {time.time() - t1:.1f} s for the line search')
        g = self.gradient(lam, fields)
        return lam, fields, 'converged' if np.abs(g).max() < self.tol else 'out of steps'

    def solve(self, budget, avg_change):
        """The whole solve, as solver._solve does it. The standard errors of averages are first set at the starting
        weights of their groups. After Newton's method converges, they are set again at the new weights and the solve
        continues, at most three rounds in all, until no group's weight moves by more than avg_change."""
        n = self.nat
        lam = np.zeros(self.mN + self.mS)
        wf = self.p_rec * self.W
        group0 = SV._group_weight(wf, n['member'], n['extra'])
        self.set_national_penalty(self.scaled_se(wf))
        rounds, notes = 0, []
        while True:
            rounds += 1
            lam, fields, status = self.newton(lam, max(budget - self.steps, 0))
            if status != 'converged' or not n['is_avg'][n['free_target']].any() or rounds >= 3:
                break
            w_now = self.national_weights(fields)
            group = SV._group_weight(w_now, n['member'], n['extra'])
            change = float(np.nanmax(np.abs(group / group0 - 1)))
            notes.append(f'average groups moved by up to {100 * change:.2f}% (round {rounds})')
            say(notes[-1])
            if change < avg_change or self.steps >= budget:
                break
            self.set_national_penalty(self.scaled_se(w_now))
            group0 = group
        g = self.gradient(lam, fields)
        return lam, fields, dict(status=status, newton_steps=self.steps, newton_calls=self.calls, rounds=rounds, notes=notes, largest_gradient=float(np.abs(g).max()),
                                 converged=status == 'converged')

    def national_weights(self, fields):
        """Each free record's national weight, in units of weight (not on the solver's scale)."""
        w = np.zeros(len(self.p_rec))
        for g, (E, e) in zip(self.groups, fields):
            w[g['rows']] = e * self.W
        return w


# ---- Reading the year and building the state targets ----

def load_year(run, year, start_dir):
    """The year's file from the inputs step (tilt.py prepare), with every weight at its start; the saved inputs of the
    national targets; the year's Historic Table 2; the year's areas; which records are filers; and each record's
    starting chances of the 51 states (state_start.py)."""
    path = f'{run}/{year}/tilt/y{year}/file_{year}.parquet'
    df = ST.read_file(path, extra=['weight_start'])
    inp = pickle.load(open(f'{run}/{year}/solve_inputs.pkl', 'rb'))
    assert np.array_equal(inp['record_id'], df['record_id'].to_numpy()), 'the solve\'s records are not the file\'s, in order'
    assert np.array_equal(inp['w0'], df['weight_start'].to_numpy(float)), 'the solve\'s starting weights are not the file\'s'
    assert np.array_equal(df['weight'].to_numpy(float), df['weight_start'].to_numpy(float)), \
        f'{path}: the weights are not at their start; the integrated solve reads the inputs step\'s file'
    ht2 = ST.read_ht2(year)
    areas = ST.areas(year)
    filer = df['filer'].to_numpy() == 1
    pi = SW.read_start(f'{start_dir}/start_{year}.npz', df)
    return df, inp, ht2, areas, filer, pi


def state_problem(df, inp, ht2, areas, filer, pi, year, items, tolerance, nonfiler_tolerance, data_dir):
    """Each record's starting shares across the areas [records, areas], and the state targets, one group for each AGI
    group of filers and one for the non-filers. A record that is held fixed enters as a fixed amount.

    A target's value in dollars or returns, here and in the tables written, is the share times the file's national
    amount at the starting weights. The solve meets the share of the final national amount; the value at the start
    sets the standard error and decides which cells have a target.

    Each state target's standard error is divided by sqrt(h), where h is the AGI group's share of the year's weight.
    The reason: tau applies to the move of the whole file, so a group holding share h of the weight effectively has
    tau x h on its own move. The division gives each group the same balance between missing its targets and moving its
    weights that it would have if it were reweighted alone. Example: the $50-75k group holds about 11% of 2019's
    units, so a 2% tolerance becomes 6.0%."""
    # 1. The starting shares. A filer starts at its chances of the 51 states, scaled to leave room for Other Areas and
    #    Puerto Rico (state_weights.cps_start). A Forbes record with a known state is put wholly in that area. A
    #    non-filer starts at its chances of the 51 states.
    f = df[filer].reset_index(drop=True)
    nf = df[~filer].reset_index(drop=True)
    group = ST.agi_group(f['calc_agi'])
    pin = SW.pins_of(f, year, areas)
    p_f = SW.cps_start(pi[filer], group, ht2, areas)
    free_pin = pin < 0
    p_f[~free_pin] = 0.0
    p_f[np.flatnonzero(~free_pin), pin[~free_pin]] = 1.0
    P0 = np.zeros((len(df), len(areas)))
    P0[filer] = p_f
    P0[~filer, :51] = pi[~filer]
    fixed = np.asarray(inp['fixed'], bool)
    w0 = np.asarray(inp['w0'], float)
    say(f'{year}: {int(fixed.sum())} records held fixed nationally; {int((~free_pin).sum())} filers pinned to an area; '
        f'fixed and not pinned {int((fixed[filer] & free_pin).sum())}, pinned and not fixed {int((~fixed[filer] & ~free_pin).sum())}')
    # 2. The filer targets and their standard errors. Items with no target this year are dropped from the list.
    tg, notes = ST.filer_targets(f, group, ht2, items, year)
    items = [v for v in items if v in set(tg['item'])]
    tg['se'] = SW.tolerances(tg, tolerance)
    w_total = float(w0.sum())
    h = pd.Series(w0[filer]).groupby(group).sum() / w_total
    tg['se'] = tg['se'] / np.sqrt(tg['group'].map(h).to_numpy(float))
    say(f'{year}: each AGI group\'s share of the weight: {h.round(4).to_dict()}')
    x = ST.item_vectors(f, items)
    X = np.column_stack([x[v] for v in items])
    apos, ipos = {a: k for k, a in enumerate(areas)}, {v: k for k, v in enumerate(items)}
    tg['a'], tg['k'] = tg['area'].map(apos), tg['item'].map(ipos)
    frow = np.flatnonzero(filer)
    wf = w0[filer]
    fixf = fixed[filer]
    specs, fits = [], []
    A, K = len(areas), len(items)
    # 3. For each AGI group: the targets, standard errors and shares as [areas, items] matrices, the amounts the fixed
    #    records put in each cell, and each item's size (its national amount in the group at the start).
    for g in range(1, 11):
        rows = np.flatnonzero(group == g)
        c = tg[tg['group'] == g]
        T = np.full((A, K), np.nan)
        se = np.full_like(T, np.nan)
        share = np.zeros((A, K))
        T[c['a'].to_numpy(), c['k'].to_numpy()] = c['target'].to_numpy()
        se[c['a'].to_numpy(), c['k'].to_numpy()] = c['se'].to_numpy()
        share[c['a'].to_numpy(), c['k'].to_numpy()] = c['share'].to_numpy()
        fx_rows = rows[fixf[rows]]
        fixed_amt = ((wf[fx_rows, None] * X[fx_rows]).T @ p_f[fx_rows]).T if len(fx_rows) else np.zeros((A, K))
        # A cell where the Forbes records already hold 90% or more of the target has no target.
        full = np.isfinite(T) & (np.abs(fixed_amt) >= SW.LIST_FULL * np.abs(np.nan_to_num(T))) & (fixed_amt != 0)
        if full.any():
            note = pd.DataFrame({'year': year, 'item': [items[k] for k in np.nonzero(full)[1]], 'group': g, 'note': 'the list records hold 90% or more of the target, no target'})
            notes = pd.concat([notes, note], ignore_index=True)
            T[full] = np.nan
            share[full] = 0.0
            drop = pd.Series(list(zip(c['a'], c['k'])), index=c.index).isin(list(zip(*np.nonzero(full))))
            c = c[~drop.to_numpy()]
        free_rows = rows[~fixf[rows] & (wf[rows] > 0)]
        total = (c['target'] / c['share']).abs()
        size = np.ones(K)
        size[c['k'].to_numpy()] = total.to_numpy()
        specs.append(dict(all_rows=frow[free_rows], Z=X[free_rows], T=T, se=se, share=share, fixed=fixed_amt, size=size))
        fits.append(c.assign(fixed_amount=fixed_amt[c['a'].to_numpy(), c['k'].to_numpy()]))
    fit = pd.concat(fits, ignore_index=True)
    # 4. The non-filers: adults by state and age band. Their standard error is the non-filer tolerance times the
    #    target at the start, divided by the square root of the non-filers' share of the weight.
    tgn, table, Xn = ST.nonfiler_targets(nf, ht2, year, data_dir)
    Tn51 = tgn.pivot(index='state', columns='band', values='target').loc[ST.STATES, ST.AGE_BAND_NAMES].to_numpy(float)
    Tn = np.full((A, len(ST.AGE_BAND_NAMES)), np.nan)
    Tn[:51] = Tn51
    share_n = np.zeros_like(Tn)
    share_n[:51] = tgn.pivot(index='state', columns='band', values='share').loc[ST.STATES, ST.AGE_BAND_NAMES].to_numpy(float)
    nrow = np.flatnonzero(~filer)
    wn = w0[~filer]
    fn = ~fixed[~filer] & (wn > 0)
    assert not fixed[~filer].any(), 'a non-filer held fixed'
    size = np.abs(Tn51).sum(0)
    nf_scale = 1.0 / np.sqrt(wn.sum() / w_total)
    specs.append(dict(all_rows=nrow[fn], Z=Xn[fn], T=Tn, se=nf_scale * nonfiler_tolerance * np.abs(Tn), share=share_n, fixed=np.zeros_like(Tn), size=size))
    return P0, specs, fit, tgn, table, notes, items


# ---- Solving ----

def joint_problem(w0, fixed, inp, P0, specs, tau, cfg, year, t_all):
    """The Joint problem: the national targets on the records that are not held fixed (the free records), and the
    state targets by group, with each group's rows renumbered among the free records. Returns the problem, the
    national targets and which records are free."""
    nat = national_setup(w0, inp['F'], np.asarray(inp['T'], float), inp['se'], inp['identity'], inp['averages'], fixed, inp['rho'])
    free = nat['free']
    where_free = -np.ones(len(w0), dtype=np.int64)
    where_free[free] = np.arange(int(free.sum()))
    groups = [{**sp, 'rows': where_free[sp['all_rows']]} for sp in specs]
    assert all((g['rows'] >= 0).all() for g in groups)
    n_in = sum(len(g['rows']) for g in groups)
    assert n_in == int((free & (w0 > 0)).sum()), f'{n_in} records in the groups, {int((free & (w0 > 0)).sum())} free with a weight'
    say(f'{year}: {int((free & (w0 == 0)).sum())} free records with no starting weight stay at zero')
    assert inp.get('soft_upper') is not None, 'the saved inputs have no soft cap'
    soft = (np.asarray(inp['soft_upper'], float)[free], float(inp['soft_beta']))
    J = Joint(w0[free], P0[free], nat, groups, tau, tol=float(cfg.get('gradient_tolerance', 1e-8)), soft=soft)
    say(f'{year}: {int(free.sum()):,} free records, {J.mN} national multipliers, {J.mS} state multipliers, {J.mA} extra unknowns, '
        f'{sum(int((g["mask"].sum(1) > 0).sum()) for g in J.groups)} state blocks, largest {max(int(g["mask"].sum(1).max()) for g in J.groups)} rows; '
        f'{J.dropped_no_holder} state targets no free record holds; {(time.time() - t_all) / 60:.1f} minutes to here')
    return J, nat, free


def run_solve(J, c, cfg, year):
    """Solve, and log how it ended. A solve that stops short within NEAR times the stopping size is used."""
    t_solve = time.time()
    lam, fields, info = J.solve(budget=c['newton_budget'], avg_change=float(cfg.get('average_weight_change', 1e-3)))
    info['solve_minutes'] = (time.time() - t_solve) / 60
    within_near = info['largest_gradient'] <= NEAR * J.tol
    say(f'{year}: {info["status"]} in {info["newton_steps"]} Newton steps ({info["rounds"]} rounds), {info["solve_minutes"]:.1f} minutes, largest gradient {info["largest_gradient"]:.2e}')
    if not info['converged']:
        say(f'{year}: WARNING: the solve stopped short of the stopping size {J.tol:.0e}, largest gradient {info["largest_gradient"]:.2e}: ' + ('within 10 times it, the result is used' if within_near else 'beyond 10 times it, this job will fail with the files written'))
    return lam, fields, info, within_near


# ---- The answer ----

def area_weights(J, fields, w0, P0, free, fixed, year):
    """Every record's area weights wis [records, areas], its national weight w1, and its shares across the areas Q.
    Free records take theirs from the solve; fixed records keep their starting weight and shares. Also each record's
    relative gap between the sum of its area weights and its national weight."""
    wis = w0[:, None] * P0
    w1 = w0.copy()
    for g, (E, e) in zip(J.groups, fields):
        r = np.flatnonzero(free)[g['rows']]
        wis[r] = E * J.W
        w1[r] = e * J.W
    assert np.array_equal(w1[fixed], w0[fixed]), 'a fixed weight moved'
    # The solve can take a record's weight so close to zero that every area's part underflows to zero. Such a record
    # gets a national weight of zero and keeps its starting shares.
    lost = wis.sum(1) == 0
    say(f'{year}: {int(lost.sum())} records whose areas all underflow to zero, largest national weight among them {w1[lost].max() if lost.any() else 0.0:.2e}; {int((w1 == 0).sum())} national weights of zero')
    w1[lost] = 0.0
    Q = np.where(lost[:, None], P0, wis / np.where(lost, 1.0, wis.sum(1))[:, None])
    assert np.isfinite(Q).all() and np.isfinite(w1).all(), 'a missing share or weight'
    Q = Q / Q.sum(1, keepdims=True)
    sum_err = np.abs(wis.sum(1) - w1) / np.where(w1 > 1e-300, w1, np.inf)
    return wis, w1, Q, sum_err


def move_by_area(J, wis, w0, P0, free):
    """How far the free records' area weights moved from their start: the Kullback-Leibler measure, in nats, on
    weights divided by the free records' total starting weight."""
    wf_is, pf_is = wis[free] / J.W, (w0[:, None] * P0)[free] / J.W
    on = wf_is > 0
    return float((wf_is[on] * np.log(wf_is[on] / pf_is[on])).sum() - wf_is.sum() + pf_is.sum())


def state_fit(df, filer, w1, wis, specs, fit, Q, ht2, areas, tgn, od):
    """Where each state target lands, and the held-out items' scores by cell. Writes state_fit.csv.gz and
    heldout_cells.csv.gz. In the fit table, target is the share times the national amount at the starting weights,
    target_final the share times the national amount at the final weights, and the misses are from target_final.
    Returns the filers with their new weights, the fit table, the held-out scores, and each state's relative miss on
    its non-filer targets by age band."""
    f = df[filer].reset_index(drop=True).copy()
    f['weight'] = w1[filer]
    reach = [(sp['Z'].T @ wis[sp['all_rows']]).T + sp['fixed'] for sp in specs]     # where each target lands, [areas, items] per group
    national = [rc.sum(0) for rc in reach]                                           # each item's national amount, [items] per group
    fit['final'] = [reach[int(g) - 1][int(a_), int(k)] for g, a_, k in zip(fit['group'], fit['a'], fit['k'])]
    fit['target_final'] = [s * national[int(g) - 1][int(k)] for g, k, s in zip(fit['group'], fit['k'], fit['share'])]
    fit['miss_se'] = (fit['final'] - fit['target_final']) / fit['se']
    fit['miss_rel'] = (fit['final'] / fit['target_final'] - 1).abs()
    fit.to_csv(f'{od}/state_fit.csv.gz', index=False)
    group = ST.agi_group(f['calc_agi'])
    cells = SW.heldout_cells(f, group, Q[filer], ht2, areas)
    assert not cells.isna().any().any(), 'a missing value in the held-out cells'
    cells.to_csv(f'{od}/heldout_cells.csv.gz', index=False)
    s = SW.score(cells)
    nr = reach[-1][:51]
    share_n = tgn.pivot(index='state', columns='band', values='share').loc[ST.STATES, ST.AGE_BAND_NAMES].to_numpy(float)
    nfr = share_n * national[-1][None, :]
    miss_n = np.abs(nr / nfr - 1)
    return f, fit, s, miss_n


def write_year_files(a, year, od, df, w1, Q, areas, info, within_near):
    """The year's file with the new national weights and the national income columns; the state weights file (one
    row per record and area: id, state, weight); each record's shares in full, for the projection years; and the
    check of the state weights file."""
    # 1. The inputs step's file with the final weights.
    tb = pq.read_table(f'{a.run}/{year}/tilt/y{year}/file_{year}.parquet')
    tb = tb.set_column(tb.schema.get_field_index('weight'), 'weight', pa.array(w1))
    # 2. The national income columns, computed on the records in hand with the final weights (national_income/
    #    final.py), appended after the file's own columns. Their checks stop the run on a failure. A past year reads
    #    no other year's file; the folder of final files is passed for the rule that a projection year needs.
    fd = f'{od}/tilt/y{year}'
    os.makedirs(fd, exist_ok=True)
    ni, ni_checks = NIF.add_columns(tb.select(NIF.READ).to_pandas(), year, f'{a.out}/final')
    for name, values in ni.items():
        tb = tb.append_column(name, pa.array(values))
    ni_checks.to_csv(f'{fd}/national_income_checks.csv', index=False)
    # 3. Write the year's file, once.
    pq.write_table(tb, f'{fd}/file_{year}.parquet', compression='zstd')
    del tb
    ids = df['record_id'].to_numpy()
    path = f'{od}/state_weights_{year}.parquet'
    SW.write_long(path, ids, w1, Q, areas)
    # The state weights file leaves out a record's areas where its weight is zero, so the shares are saved in full.
    os.makedirs(f'{a.out}/shares', exist_ok=True)
    np.savez(f'{a.out}/shares/shares_{year}.npz', record_id=ids, areas=np.array(areas), P=Q)
    df['weight'] = w1
    chk = SW.check_written(path, df, ST.item_vectors(df, list(ST.ITEMS))) | {'year': year, 'newton_largest_group': info['newton_steps'], 'newton_all_groups': info['newton_steps'],
                                                                             'all_converged': bool(info['converged']), 'within_near': bool(within_near), 'largest_gradient': info['largest_gradient']}
    say(json.dumps(chk))
    json.dump(chk, open(f'{od}/check.json', 'w'), indent=1)


def write_solve_info(od, info, mv, mv_free, tau, budget, J):
    """solve_info.json: the description of the solve that the reweighting's summary (tilt.py finish) prints, with the
    keys solver.solve gives."""
    how = (f'one cost, tau = {tau:g}: {info["status"]} in {info["newton_steps"]} Newton steps of a budget of {budget} '
           f'({info["rounds"]} round(s)); largest gradient {info["largest_gradient"]:.2e}'
           + ('; ' + '; '.join(info['notes']) if info['notes'] else '')
           + f'; the integrated solve of the national and the state targets together ({J.mS} state multipliers, state_joint.py)')
    out = dict(tau=tau, converged=bool(info['converged']), how=how, status=info['status'], newton_steps=info['newton_steps'],
               newton_calls=info['newton_calls'], newton_budget=budget, soft_cap=True, largest_gradient=info['largest_gradient'],
               rounds=info['rounds'], notes=info['notes'], solve_minutes=info['solve_minutes'], kl_move=mv['kl_move'],
               effective_sample_kept=mv['effective_sample_kept'], kl_move_free=mv_free['kl_move'],
               effective_sample_kept_free=mv_free['effective_sample_kept'], national_multipliers=J.mN, state_multipliers=J.mS)
    json.dump(out, open(f'{od}/solve_info.json', 'w'), indent=1)


# ---- The whole run ----

def parse_args():
    ap = argparse.ArgumentParser()
    ap.add_argument('--run', required=True, help='the inputs step\'s folders: <run>/<year>/tilt/y<year>/file_<year>.parquet (every weight at its start) and <run>/<year>/solve_inputs.pkl (tilt.py prepare)')
    ap.add_argument('--out', required=True, help='the output folder; the year\'s results go to <out>/integrated/y<year>')
    ap.add_argument('--year', type=int, required=True)
    ap.add_argument('--start-dir', required=True, help='the folder of start_<year>.npz (state_start.py)')
    return ap.parse_args()


def main():
    c = SW.common_settings()
    a = parse_args()
    year = a.year
    tolerance, tau = c['tolerance'], float(c['tau'])
    t_all = time.time()
    common.return_large_blocks()

    # 1. Read the year's file, the saved inputs of the national targets, Historic Table 2 and the starting chances of
    #    the states.
    df, inp, ht2, areas, filer, pi = load_year(a.run, year, a.start_dir)
    w0 = np.asarray(inp['w0'], float)
    fixed = np.asarray(inp['fixed'], bool)

    # 2. Set the starting shares and build the state targets. Write the cells with no target and the non-filer targets.
    P0, specs, fit, tgn, table, notes, items = state_problem(df, inp, ht2, areas, filer, pi, year, ST.FINAL_ITEMS, tolerance, c['nonfiler_tolerance'], f'{a.run}/{year}/data')
    od = f'{a.out}/integrated/y{year}'
    os.makedirs(od, exist_ok=True)
    notes.to_csv(f'{od}/no_target.csv', index=False)
    table.to_csv(f'{od}/nonfiler_states.csv')
    tgn.to_csv(f'{od}/nonfiler_targets.csv', index=False)

    # 3. Set up the joint problem. The table of national conditions is kept aside for the fit table. The scaled
    #    record amounts are released from the problem, which holds its own copy by group.
    cfg = inp['reweighting']
    J, nat, free = joint_problem(w0, fixed, inp, P0, specs, tau, cfg, year, t_all)
    F = inp.pop('F')
    nat['X'] = None
    common.release_memory()

    # 4. Solve, and compute each record's area weights, national weight and shares across the areas.
    try:
        lam, fields, info, within_near = run_solve(J, c, cfg, year)
        wis, w1, Q, sum_err = area_weights(J, fields, w0, P0, free, fixed, year)
    finally:
        J.close()
    # The solve's own arrays are not needed again: the weights by group, the factored Newton system and each group's
    # record amounts.
    del fields
    J.F, J.groups, J._hv_buf, J._y_buf = None, None, None, None
    common.release_memory()

    # 6. The national fit (solver.py's table, written to fit.csv) and how far the weights moved.
    nfit = SV.fit_table(w0, w1, F, np.asarray(inp['T'], float), np.asarray(inp['se'], float), inp['averages'], inp['rows'], np.asarray(inp['identity'], bool))
    nfit.to_csv(f'{od}/fit.csv', index=False)
    mv = SV.move(w0, w1)
    miss_se = np.nan_to_num(nfit['miss_in_se'].to_numpy(float))
    D_joint = move_by_area(J, wis, w0, P0, free)
    write_solve_info(od, info, mv, SV.move(w0[free], w1[free]), tau, c['newton_budget'], J)

    # 7. The state fit and the held-out items' scores.
    f, fit, s, miss_n = state_fit(df, filer, w1, wis, specs, fit, Q, ht2, areas, tgn, od)

    # 8. The summary of the year: the solve, the fits and the weights. Write it and the multipliers.
    r = dict(year=year, tag='integrated', items='final', tolerance=tolerance, tau=tau, national_multipliers=J.mN, state_multipliers=J.mS, records=len(w0), status=info['status'],
             converged=info['converged'], within_near=within_near, newton_steps=info['newton_steps'], rounds=info['rounds'],
             solve_minutes=info['solve_minutes'], largest_gradient=info['largest_gradient'], notes=info['notes'], largest_share_sum_error=float(sum_err.max()),
             targets_state=len(fit), within_2pct=100 * float((fit['miss_rel'] <= 0.02).mean()), plain_targeted=100 * float(fit['miss_rel'].mean()),
             largest_miss_se_state=float(fit['miss_se'].abs().max()), nonfiler_mean_miss=100 * float(miss_n.mean()),
             national_over_1se=int((np.abs(miss_se) > 1).sum()), national_over_2se=int((np.abs(miss_se) > 2).sum()), national_largest_miss_se=float(np.abs(miss_se).max()),
             national_miss_cost=float((0.5 * np.asarray(inp['rho'], float) * miss_se ** 2).sum()), kl_national=mv['kl_move'], effective_sample_kept=100 * mv['effective_sample_kept'],
             smallest_weight_factor=mv['smallest_weight_factor'], largest_weight_factor=mv['largest_weight_factor_overall'], kl_record_by_state=D_joint,
             income_tax_after_credits_filers=float((f['weight'] * f['calc_liab_after_credits']).sum()),
             **SW.quality(f, Q[filer], areas), **{f'heldout {k}': v for k, v in s.items()})
    say(json.dumps({k: (round(v, 4) if isinstance(v, float) else v) for k, v in r.items() if not k.startswith('heldout plain ') and not k.startswith('heldout weighted ')}))
    json.dump(r, open(f'{od}/summary.json', 'w'), indent=1)
    np.savez_compressed(f'{od}/multipliers.npz', lam=lam)

    # 9. Write the year's file, the state weights file and the shares, and check the state weights file.
    write_year_files(a, year, od, df, w1, Q, areas, info, within_near)
    say(f'all done in {(time.time() - t_all) / 60:.1f} minutes')
    if not info['converged'] and not within_near:
        sys.exit(3)


if __name__ == '__main__':
    main()
