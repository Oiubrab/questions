#!/usr/bin/env python3
# Depth analysis (CATCH_RATE_PLAN Phase R, the depth-9 failure): what trained weights do with a vision unit, by brain depth.
# Exact single-unit chain of the sight brain then the central brain (as .theory.chainMod), from exported weights
# (results/model/w/<arm>_<id>.txt, stacked sight 3, touch 3, central R rows; 12 columns).
# Per run:
#   L       steps on each slice's dominant path (sight + central; the hand-off step counted once)
#   pstep   geometric-mean share of the dominant choice at each step of that path; dev = 1 - product
#   exitS   share of a unit's energy that exits within S steps (S = steps per bar of the arm)
#   align   uniform-slice alignment of the policy (exit within S steps, renormalised; CATCH_RATE_ANALYSIS §2.1)
#   good    slices whose most likely exit is a correct slot (cos >= 0.85)
#   Iexit   mutual information slice -> exit slot (bits; 3 = every slice to its own slot)
#   Ihalf   mutual information slice -> directed state, halfway through the central brain (bits)
#   merge   pairs of slices whose dominant paths meet (and so exit at the same slot)
# Usage (repo root): python3 scripts/model/depth.py ARM:S [ARM:S ...]     e.g. cr_open_c9_derived_r5_c9:29
import os, sys, glob, numpy as np
HERE = os.path.dirname(os.path.abspath(__file__))
W_DIR = os.path.join(os.environ.get('MODEL_OUT', os.path.join(HERE, '..', '..', 'results', 'model')), 'w')
NC, SENSE = 12, 3
DR = np.array([-1, -1, -1, 0, 0, 1, 1, 1]); DC = np.array([-1, 0, 1, -1, 1, -1, 0, 1])
BIAS = np.array([.5, .5, .5, 1, 1, 1.5, 1.8, 1.5])
ENTRY = 6
MK = np.array([np.mean(np.cos(np.radians(45 * k - (np.arange(720) + .5) / 720 * 45))) for k in range(8)])
COS = np.array([[MK[(a - s) % 8] for a in range(8)] for s in range(8)])

def chain(W):
    """W: (nr,12,8,8). Returns P (ns,8) route shares, to (ns,8) next state or -1, ex (ns,8) exit slot or -1."""
    nr = W.shape[0]; ns = nr * NC * 8
    P = np.zeros((ns, 8)); to = -np.ones((ns, 8), int); ex = -np.ones((ns, 8), int)
    for r in range(nr):
        for c in range(NC):
            for d in range(8):
                k = (r * NC + c) * 8 + d; w = np.zeros(8)
                for o in range(8):
                    tr, tc = r + DR[o], c + DC[o]
                    if 0 <= tr < nr and 0 <= tc < NC: to[k, o] = (tr * NC + tc) * 8 + 7 - o; w[o] = BIAS[o] * W[r, c, d, o]
                    elif r == nr - 1 and tr == nr and 2 <= tc <= 9: ex[k, o] = tc - 2; w[o] = BIAS[o] * W[r, c, d, o]
                P[k] = w / w.sum()
    return P, to, ex

def step(x, P, to, ex):
    m = x[:, None] * P; nx = np.zeros_like(x); e = np.zeros(8)
    np.add.at(nx, to[to >= 0], m[to >= 0]); np.add.at(e, ex[ex >= 0], m[ex >= 0]); return nx, e

def mi(J):
    """Mutual information (bits) of a joint table J (rows: 8 equiprobable slices), normalised to a distribution."""
    J = J / J.sum(); pr = J.sum(1, keepdims=True); pc = J.sum(0, keepdims=True)
    nz = J > 0; return float((J[nz] * np.log2(J[nz] / (pr @ pc)[nz])).sum())

def analyse(stack, S):
    nc = stack.shape[0] - 2 * SENSE
    Ps, ts, es = chain(stack[0:SENSE]); Pc, tc_, ec = chain(stack[2 * SENSE:])
    nsS, nsC = Ps.shape[0], Pc.shape[0]
    entS = [(0 * NC + 2 + j) * 8 + ENTRY for j in range(8)]
    # forward: per slice, exit within S steps and the central state distribution at each step
    A = np.zeros((8, 8)); occ = []
    half = max(1, int(round((nc + 1) / 2)))           # a central step count around the middle of the central brain
    Ihalf_rows = []
    for s in range(8):
        xs = np.zeros(nsS); xs[entS[s]] = 1; xc = np.zeros(nsC); rows = []
        for t in range(S):
            xs, o = step(xs, Ps, ts, es)
            xc = xc.copy(); xc[[(2 + j) * 8 + ENTRY for j in range(8)]] += o
            xc, e = step(xc, Pc, tc_, ec); A[s] += e; rows.append(xc.copy())
        Ihalf_rows.append(rows)
    exitS = A.sum(1).mean()
    pol = A / np.maximum(A.sum(1, keepdims=True), 1e-12)
    align = float((pol * COS).sum() / 8)
    good = int(sum(COS[s, pol[s].argmax()] >= .85 for s in range(8)))
    Iexit = mi(A)
    # information about the slice carried by the central state, a few steps after entering the central brain
    tH = min(S - 1, SENSE + half); Ihalf = mi(np.array([Ihalf_rows[s][tH] for s in range(8)]))
    # dominant paths
    L = []; ps = []; paths = []; exits = []
    for s in range(8):
        b, k, n, path, lp = 0, entS[s], 0, [], []
        while n < 400:
            P_, T_, E_ = (Ps, ts, es) if b == 0 else (Pc, tc_, ec)
            o = int(P_[k].argmax()); lp.append(P_[k, o]); n += 1
            if b == 1: path.append(k)
            if E_[k, o] >= 0:
                if b == 0: b, k = 1, (2 + E_[k, o]) * 8 + ENTRY; n -= 1; continue   # hand-off happens in the same step
                exits.append(int(E_[k, o])); break
            k = T_[k, o]
        L.append(n); ps.append(np.exp(np.mean(np.log(lp)))); paths.append(set(path))
        if len(exits) < s + 1: exits.append(-1)
    merge = sum(1 for i in range(8) for j in range(i + 1, 8) if paths[i] & paths[j])
    dev = 1 - np.mean([p ** l for p, l in zip(ps, L)])
    return dict(L=np.mean(L), pstep=float(np.exp(np.mean(np.log(ps)))), dev=dev, exitS=exitS, align=align, good=good,
                Iexit=Iexit, Ihalf=Ihalf, merge=merge, nexit=len(set(exits)))

def dk(S, n, lam=.25, thr=.7, nu=720):
    """Expected direct log-gain per route use for an exit k slots from the slice (bar_loop.q rules, momentum 1)."""
    R = lam * (np.log(1.2) + S * np.log(1 / .95)); P = lam * (np.log(1.25) + S * np.log(1 / .95))
    u = (np.arange(nu) + .5) / nu * 45; D = np.zeros(8)
    for k in range(8):
        c = np.cos(np.radians(45 * k - u)); calls = np.round(2 * (.5 + 1.5 * c))
        D[k] = np.mean(np.where(c > thr, calls * R, -n * P))
    return D, R, P

def sharing(stack, S, n, c1k, lam=.25):
    """Central-brain routes: traffic from each slice (expected uses per visit, over S steps), each slice's expected direct
    reward for taking the route (from the exact absorbing exit distribution), and the route's net gain with the common
    mode C (strategic on at scope 20, magnitude 1, plus the catch boost at the arm's catch rate).
    Returns: conflicted share of traffic, wrong traffic protected (on routes with positive net gain), mean slices per route."""
    nc = stack.shape[0] - 2 * SENSE
    Ps, ts, es = chain(stack[0:SENSE]); Pc, tc_, ec = chain(stack[2 * SENSE:]); ns = Pc.shape[0]
    Q = np.zeros((ns, ns)); Rm = np.zeros((ns, 8))
    for o in range(8):
        m = tc_[:, o] >= 0; Q[np.where(m)[0], tc_[m, o]] += Pc[m, o]
        m = ec[:, o] >= 0; Rm[np.where(m)[0], ec[m, o]] += Pc[m, o]
    H = np.linalg.solve(np.eye(ns) - Q, Rm)                      # exit distribution from each central state
    D, Rc, Pp = dk(S, n, lam)
    C = lam * (20 * np.log(1.1) + 20 * (c1k / 1000) * np.log(1.5))
    Dsa = np.array([[D[(a - s) % 8] for a in range(8)] for s in range(8)])   # slice x exit slot
    # value of each route for each slice: expected direct reward of the exit it leads to
    nxt = np.where(tc_ >= 0, tc_, 0)
    entS = [(2 + j) * 8 + ENTRY for j in range(8)]
    T = np.zeros((8, ns, 8)); Vr = np.zeros((8, ns, 8))
    for s in range(8):
        xs = np.zeros(Ps.shape[0]); xs[(0 * NC + 2 + s) * 8 + ENTRY] = 1; xc = np.zeros(ns)
        for t in range(S):
            xs, o = step(xs, Ps, ts, es); xc = xc.copy(); xc[entS] += o
            T[s] += xc[:, None] * Pc; xc, _ = step(xc, Pc, tc_, ec)
        Vr[s] = np.where(tc_ >= 0, (H[nxt] @ Dsa[s]), 0) + np.where(ec >= 0, Dsa[s][np.where(ec >= 0, ec, 0)], 0)
    tot = T.sum(0); used = tot > 1e-4
    G = np.where(used, (T * Vr).sum(0) / np.maximum(tot, 1e-12), 0) + C
    good = Vr > 0
    conf = used & (np.einsum('skr,skr->kr', T, good) / np.maximum(tot, 1e-12) > .1) & (np.einsum('skr,skr->kr', T, ~good) / np.maximum(tot, 1e-12) > .1)
    wrongT = (T * ~good).sum(0)
    shareConf = tot[conf].sum() / tot[used].sum()
    protected = wrongT[used & (G > 0)].sum() / max(wrongT[used].sum(), 1e-12)
    slicesPer = np.mean([(T[:, k, r] / tot[k, r] > .1).sum() for k, r in zip(*np.where(used))])
    return dict(conf=shareConf, prot=protected, slices=slicesPer, C=C, nP=n * Pp, Rgood=D[0])

def arm(a, S):
    out = []
    for f in sorted(glob.glob(os.path.join(W_DIR, a + '_*.txt'))):
        v = np.loadtxt(f, dtype=float); out.append(analyse(v.reshape(-1, NC, 8, 8), S))
    return out

def arm_share(a, S, n, c1k):
    out = []
    for f in sorted(glob.glob(os.path.join(W_DIR, a + '_*.txt'))):
        v = np.loadtxt(f, dtype=float); out.append(sharing(v.reshape(-1, NC, 8, 8), S, n, c1k))
    return out

if __name__ == '__main__' and len(sys.argv) > 1 and sys.argv[1] == 'share':
    keys = ['conf', 'prot', 'slices', 'C', 'nP', 'Rgood']
    print(f"{'arm':34}{'S':>4}{'n':>3}" + ''.join(f"{k:>8}" for k in keys))
    for spec in sys.argv[2:]:
        a, S, n, c = spec.split(':'); R = arm_share(a, int(S), int(n), float(c))
        print(f"{a:34}{S:>4}{n:>3}" + ''.join(f"{np.mean([r[k] for r in R]):>8.3f}" for k in keys))
    sys.exit(0)

if __name__ == '__main__' and sys.argv[1] not in ('rows','share','signal','sens'):
    keys = ['L', 'pstep', 'dev', 'exitS', 'align', 'good', 'Iexit', 'Ihalf', 'merge', 'nexit']
    print(f"{'arm':34}{'S':>4}{'n':>4}" + ''.join(f"{k:>8}" for k in keys))
    for spec in sys.argv[1:]:
        a, S = spec.rsplit(':', 1); R = arm(a, int(S))
        print(f"{a:34}{S:>4}{len(R):>4}" + ''.join(f"{np.mean([r[k] for r in R]):>8.3f}" for k in keys))

def rows_profile(stack, S):
    """Per central row: traffic-weighted share of the chosen route (determinism), share of traffic still in the slice's own
    column band (entry column or one right of it), and information about the slice in the directed state (bits)."""
    Ps, ts, es = chain(stack[0:SENSE]); Pc, tc_, ec = chain(stack[2 * SENSE:]); ns = Pc.shape[0]; nc = ns // (NC * 8)
    entS = [(2 + j) * 8 + ENTRY for j in range(8)]
    X = np.zeros((8, ns))
    for s in range(8):
        xs = np.zeros(Ps.shape[0]); xs[(2 + s) * 8 + ENTRY] = 1; xc = np.zeros(ns)
        for t in range(S):
            xs, o = step(xs, Ps, ts, es); xc = xc.copy(); xc[entS] += o; X[s] += xc; xc, _ = step(xc, Pc, tc_, ec)
    out = []
    for r in range(nc):
        ks = np.arange(r * NC * 8, (r + 1) * NC * 8); Xr = X[:, ks]; tr = Xr.sum(0)
        det = (tr * Pc[ks].max(1)).sum() / tr.sum()
        col = (ks // 8) % NC
        own = np.mean([Xr[s][(col == 2 + s) | (col == 3 + s)].sum() / Xr[s].sum() for s in range(8)])
        out.append((det, own, mi(Xr)))
    return np.array(out)

if __name__ == '__main__' and len(sys.argv) > 1 and sys.argv[1] == 'rows':
    for spec in sys.argv[2:]:
        a, S = spec.rsplit(':', 1)
        R = [rows_profile(np.loadtxt(f, dtype=float).reshape(-1, NC, 8, 8), int(S)) for f in sorted(glob.glob(os.path.join(W_DIR, a + '_*.txt')))]
        M = np.mean(R, 0)
        print(a); print('  row:      ' + ''.join(f"{i:>6}" for i in range(len(M))))
        for j, nm in enumerate(['determin', 'own band', 'I bits']): print(f"  {nm:9} " + ''.join(f"{x:6.2f}" for x in M[:, j]))

def signal_profile(stack, S, n):
    """Learning signal per central row: at each state, the traffic-weighted spread (std over the route choice) of the
    expected direct reward of the exit each route leads to, for the slice whose unit it is. A choice that doesn't change
    where the unit exits gets no signal, however large the rewards."""
    Ps, ts, es = chain(stack[0:SENSE]); Pc, tc_, ec = chain(stack[2 * SENSE:]); ns = Pc.shape[0]; nc = ns // (NC * 8)
    Q = np.zeros((ns, ns)); Rm = np.zeros((ns, 8))
    for o in range(8):
        m = tc_[:, o] >= 0; Q[np.where(m)[0], tc_[m, o]] += Pc[m, o]
        m = ec[:, o] >= 0; Rm[np.where(m)[0], ec[m, o]] += Pc[m, o]
    H = np.linalg.solve(np.eye(ns) - Q, Rm); D, _, _ = dk(S, n)
    Dsa = np.array([[D[(a - s) % 8] for a in range(8)] for s in range(8)]); nxt = np.where(tc_ >= 0, tc_, 0)
    entS = [(2 + j) * 8 + ENTRY for j in range(8)]; sig = np.zeros(nc); tw = np.zeros(nc)
    for s in range(8):
        xs = np.zeros(Ps.shape[0]); xs[(2 + s) * 8 + ENTRY] = 1; xc = np.zeros(ns); X = np.zeros(ns)
        for t in range(S):
            xs, o = step(xs, Ps, ts, es); xc = xc.copy(); xc[entS] += o; X += xc; xc, _ = step(xc, Pc, tc_, ec)
        V = np.where(tc_ >= 0, H[nxt] @ Dsa[s], 0) + np.where(ec >= 0, Dsa[s][np.where(ec >= 0, ec, 0)], 0)
        m = (Pc * V).sum(1); sd = np.sqrt((Pc * (V - m[:, None]) ** 2).sum(1))
        for r in range(nc):
            ks = np.arange(r * NC * 8, (r + 1) * NC * 8); sig[r] += (X[ks] * sd[ks]).sum(); tw[r] += X[ks].sum()
    return sig / tw

if __name__ == '__main__' and len(sys.argv) > 1 and sys.argv[1] == 'signal':
    for spec in sys.argv[2:]:
        a, S, n = spec.split(':')
        M = np.mean([signal_profile(np.loadtxt(f, dtype=float).reshape(-1, NC, 8, 8), int(S), int(n)) for f in sorted(glob.glob(os.path.join(W_DIR, a + '_*.txt')))], 0)
        print(f"{a:30} " + ''.join(f"{x:6.3f}" for x in M))

def exit_dist(Pc, tc_, ec):
    """Absorbing exit distribution H (states x 8) and fundamental matrix N = (I-Q)^-1 of one chain."""
    ns = Pc.shape[0]; Q = np.zeros((ns, ns)); Rm = np.zeros((ns, 8))
    for o in range(8):
        m = tc_[:, o] >= 0; Q[np.where(m)[0], tc_[m, o]] += Pc[m, o]
        m = ec[:, o] >= 0; Rm[np.where(m)[0], ec[m, o]] += Pc[m, o]
    N = np.linalg.inv(np.eye(ns) - Q); return N, Rm

def cell_sens(H, to, ex, E=None):
    """Per cell: bias-weighted mean total-variation distance between the exit distributions of two different routes
    (CONSTANT_SCALING §10.2). E[j]: the final exit distribution of a unit leaving this brain at slot j (identity for
    the central brain; the central brain's H at the entry state for sight and touch). Python reference for .scale.cellSens."""
    if E is None: E = np.eye(8)
    ncell = to.shape[0] // 8; out = np.full(ncell, np.nan)
    for cl in range(ncell):
        k = 8 * cl; D = []; b = []
        for o in range(8):
            if to[k, o] >= 0: D.append(H[to[k, o]]); b.append(BIAS[o])
            elif ex[k, o] >= 0: D.append(E[ex[k, o]]); b.append(BIAS[o])
        if len(D) < 2: continue
        num = den = 0.0
        for i in range(len(D)):
            for j in range(len(D)):
                if i != j: w = b[i] * b[j]; num += w * 0.5 * np.abs(D[i] - D[j]).sum(); den += w
        out[cl] = num / den
    return out

def row_mean(sig, vis):
    ncell = len(sig); tw = vis.reshape(ncell, 8).sum(1) * ~np.isnan(sig); s = np.nan_to_num(sig); out = []
    for r in range(ncell // NC):
        t = tw[r * NC:(r + 1) * NC]
        if t.sum() <= 0: t = (~np.isnan(sig[r * NC:(r + 1) * NC])).astype(float)
        out.append((t * s[r * NC:(r + 1) * NC]).sum() / t.sum())
    return np.array(out)

def row_signal(stack, sight_lab=7, touch_lab=6, vis_lab=7):
    """Phase D signal strength a_r of every stacked row (sight, touch, central), relative to the bottom central row."""
    Ps, ts, es = chain(stack[0:SENSE]); Pt, tt, et = chain(stack[SENSE:2 * SENSE]); Pc, tc_, ec = chain(stack[2 * SENSE:])
    Nc, Rc = exit_dist(Pc, tc_, ec); Hc = Nc @ Rc
    entS = [(2 + j) * 8 + sight_lab - 1 for j in range(8)]; entT = [(2 + j) * 8 + touch_lab - 1 for j in range(8)]
    Ns, Rs = exit_dist(Ps, ts, es); Hs = Ns @ (Rs @ Hc[entS])
    Nt, Rt = exit_dist(Pt, tt, et); Ht = Nt @ (Rt @ Hc[entT])
    x0 = np.zeros(Ps.shape[0]); x0[[(2 + j) * 8 + vis_lab - 1 for j in range(8)]] = 1 / 8
    vs = x0 @ Ns; xc = np.zeros(Pc.shape[0]); xc[entS] = vs @ Rs; vc = xc @ Nc
    a = np.concatenate([row_mean(cell_sens(Hs, ts, es, Hc[entS]), vs), row_mean(cell_sens(Ht, tt, et, Hc[entT]), np.ones(Ht.shape[0])),
                        row_mean(cell_sens(Hc, tc_, ec), vc)])
    return np.minimum(1, a / a[-1])

if __name__ == '__main__' and len(sys.argv) > 1 and sys.argv[1] == 'sens':
    # a_r per stacked row (sight 0-2, touch 3-5, central 6..), mean over the arm's runs; optional S:n adds the
    # §9.2 signal profile on the same brains and the correlation of the central rows' a_r with it.
    for spec in sys.argv[2:]:
        parts = spec.split(':'); a = parts[0]
        fs = sorted(glob.glob(os.path.join(W_DIR, a + '_*.txt'))); W = [np.loadtxt(f, dtype=float).reshape(-1, NC, 8, 8) for f in fs]
        A = np.array([row_signal(w) for w in W]); M = A.mean(0)
        print(f"{a} ({len(W)} runs)  a_r: " + ' '.join(f"{x:.3f}" for x in M))
        if len(parts) == 3:
            Sg = np.mean([signal_profile(w, int(parts[1]), int(parts[2])) for w in W], 0)
            print(f"  signal (§9.2): " + ' '.join(f"{x:.3f}" for x in Sg) + f"   corr(central a_r, signal) = {np.corrcoef(M[2*SENSE:], Sg)[0,1]:.3f}")
        if os.environ.get('SENS_DUMP'):
            for f, r in zip(fs, A): print('  ' + os.path.basename(f) + ' ' + ' '.join(f"{x:.12f}" for x in r))
