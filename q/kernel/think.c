/* One bar of thinking, in C: every step of every brain of the primary side (vision plan V.B1).
   The rule is .brain.stepNeuron (q/modules/brain/brain.q) and the order of the brains is brainThink's (brain_side.q); q's version
   stays the reference, and q/tests/test_kernel.q checks that both give the same brain, bit for bit, from the same random
   numbers. It is here because two whole eyes send some 45 units a move where one named mouse sent one, and q needs about 30 us
   for each cell it looks at. Built by .kernel.start (q/modules/brain/kernel.q) when it is missing or older than this file. */
#include <string.h>
#include <stdlib.h>
typedef struct k0 { signed char m, a, t; char u; int r; union { unsigned char g; int i; long long j; double f; char *s; struct k0 *k; struct { long long n; unsigned char G0[1]; }; }; } *K;
extern K ktn(int, long long), knk(int, ...), krr(const char *), ki(int); extern void r0(K);
#define I(x) ((int *)(x)->G0)
#define J(x) ((long long *)(x)->G0)
#define F(x) ((double *)(x)->G0)
#define L(x) ((K *)(x)->G0)
static const int DR[8] = {-1, -1, -1, 0, 0, 1, 1, 1}, DC[8] = {-1, 0, 1, -1, 1, -1, 0, 1};
/* Steering (mind-control plan): somebody else says which outputs this bar's energy should leave by (goal: a flag for each brain and
   output). V[t][8 x cell + way in] is how likely the likeliest route is that takes a unit acting at step t from there to such an output
   before the bar ends, by the weights the bar began with and as if every cell had room. A brain below the central one has goals of its
   own, so that a unit that reached the central brain's goal goes on to them. Worked out backwards, from the last step to the first */
static double *routes(int nC, int steps, int nb, int mid, const long long *b, const int *o, const int *e, const long long *goal, const int *W, const double *bias, long long cells) {
	double *V = calloc((size_t)(steps + 1) * cells * 8, sizeof(double)), *P = calloc(cells * 64, sizeof(double));
	if (!V || !P) { free(V); free(P); return 0; }
	for (int k = 0; k < nb; k++) for (int r = b[4 * k]; r < b[4 * k] + b[4 * k + 1]; r++) for (int c = 0; c < b[4 * k + 2]; c++) for (int in = 0; in < 8; in++) {
		double *q = P + 64 * (r * nC + c) + 8 * in, all = 0; const int *w = W + 64 * (r * nC + c) + 8 * in, end = b[4 * k] + b[4 * k + 1];
		for (int d = 0; d < 8; d++) {
			const int nr = r + DR[d], nc = c + DC[d];
			if (nc >= 0 && nc < b[4 * k + 2] && nr >= b[4 * k] && (nr < end || o[k * nC + nc] >= 0)) all += q[d] = w[d] * bias[d];
		}
		if (all > 0) for (int d = 0; d < 8; d++) q[d] /= all;
	}
	for (int t = steps - 1; t >= 0; t--) for (int k = nb - 1; k >= 0; k--) {      /* (the central brain before the senses that feed it in the same step) */
		const int end = b[4 * k] + b[4 * k + 1];
		for (int r = b[4 * k]; r < end; r++) for (int c = 0; c < b[4 * k + 2]; c++) for (int in = 0; in < 8; in++) {
			const double *q = P + 64 * (r * nC + c) + 8 * in; double best = 0;
			for (int d = 0; d < 8; d++) if (q[d] > 0) {
				const int nr = r + DR[d], nc = c + DC[d]; double on;
				if (nr < end) on = V[((t + 1) * cells + nr * nC + nc) * 8 + 7 - d];
				else { const int x = k * nC + o[k * nC + nc];
					on = k >= mid ? goal[x] != 0 : e[x] < 0 ? 0 : V[(t * cells + b[4 * mid] * nC + e[x]) * 8 + b[4 * k + 3] - 1]; }
				if (q[d] * on > best) best = q[d] * on;
			}
			V[(t * cells + r * nC + c) * 8 + in] = best;
		}
	}
	free(P); return V;
}

static K copy(K x) { K y = ktn(x->t, x->n); memcpy(y->G0, x->G0, 4 * x->n); return y; }

/* p: stack width, steps, hebb (0: no learning), highest weight, keep every step (0/1), which brain is the central one;
      and, when somebody steers, a flag for each brain and output: is it one that the energy should leave by (routes)
   bias: the 8 directions' bias
   b: for each brain its first row, rows, columns, and the label its units get in the brain they go on into. The brains before the
      central one feed it; the central one feeds the next, if there is one (the speed brain)
   o: for each brain, for each column of the stack, the output below it (-1: none)
   e: for each brain, for each output, the column it enters the next brain by (-1: none, the unit is let go)
   w: weights, flat; s: (energy; first and second way in), flat; u: random numbers from 0 to 1, enough of them. A brain after the
      central one takes them from the end, so that it changes nobody else's luck
   returns weights, energy, both ways in, routes used, units out (by brain, then output), lost, every step, let go */
K think(K p, K bias, K b, K o, K e, K w, K s, K u) {
	const int nC = J(p)[0], steps = J(p)[1], hebb = J(p)[2], top = J(p)[3], keep = J(p)[4], mid = J(p)[5], nb = b->n / 4;
	if (p->t != 7 || (p->n != 6 && p->n != 6 + nb * nC) || w->t != 6 || o->t != 6 || e->t != 6 || b->t != 7 || u->t != 9 || L(s)[0]->t != 6 || bias->n != 8) return krr("think: types");
	const long long cells = L(s)[0]->n; long long at = 0, back = 0;
	if (w->n != 64 * cells || o->n != nb * nC || e->n != nb * nC) return krr("think: sizes");
	K kw = copy(w), kb = copy(L(s)[0]), k0 = copy(L(s)[1]), k1 = copy(L(s)[2]), sum = ktn(6, nb * nC), used = ktn(4, 64 * cells), frames = ktn(0, 0), out = ktn(6, nb * nC);
	int *W = I(kw), *E = I(kb), *i0 = I(k0), *i1 = I(k1), *O = I(out), lost = 0, gone = 0, act[cells], short_of = 0;
	if (keep) { r0(frames); frames = ktn(0, steps); }
	const long long *goal = p->n > 6 ? J(p) + 6 : 0;
	double *V = goal ? routes(nC, steps, nb, mid, J(b), I(o), I(e), goal, W, F(bias), cells) : 0;
	if (goal && !V) return krr("think: memory");
	memset(I(sum), 0, 4 * nb * nC); memset(used->G0, 0, 64 * cells);
	for (int t = 0; t < steps && !short_of; t++) {
		memset(O, 0, 4 * nb * nC);
		for (int k = 0; k < nb && !short_of; k++) {
			const int first = J(b)[4 * k], rows = J(b)[4 * k + 1], cols = J(b)[4 * k + 2], *slot = I(o) + k * nC; int n = 0, *left = O + k * nC;
			if (k >= mid)        /* what left the brains above in this step enters first: the senses into the central brain, that into the next */
				for (int j = k == mid ? 0 : k - 1; j < k; j++) for (int q = 0; q < nC; q++) for (int c = O[j * nC + q]; c > 0; c--) {
					const int in = I(e)[j * nC + q], to = first * nC + in;
					if (in < 0) { gone++; continue; }      /* an output that leads nowhere: seen, and let go */
					if (E[to] >= 2) { lost++; continue; }
					if (E[to]++ == 0) i0[to] = J(b)[4 * j + 3]; else i1[to] = J(b)[4 * j + 3];
				}
			for (int r = first; r < first + rows; r++) for (int c = 0; c < cols; c++) if (E[r * nC + c] > 0) act[n++] = r * nC + c;
			for (int a = 0; a < n; a++) {
				const int at_ = act[a], r = at_ / nC, c = at_ % nC, v = E[at_], d1 = i0[at_], d2 = i1[at_], two = v == 2 && d2 > 0;
				if (v == 0 || d1 == 0) continue;
				const int A = 64 * at_ + 8 * (d1 - 1), B = 64 * at_ + 8 * (d2 - 1); double wb[8], total = 0, run = 0;
				for (int d = 0; d < 8; d++) {
					const int nr = r + DR[d], nc = c + DC[d]; int room = 0;
					if (nc >= 0 && nc < cols) {
						if (nr >= first && nr < first + rows) room = E[nr * nC + nc] != 2;
						else if (nr == first + rows && slot[nc] >= 0) room = left[slot[nc]] != 2;
					}
					if (V && room && k >= mid && nr == first + rows && !goal[k * nC + slot[nc]]) room = 0;      /* steered: by no other output */
					wb[d] = room ? (two ? (double)(W[A + d] + W[B + d]) / 2 : (double)W[A + d]) * F(bias)[d] : 0; total += wb[d];
				}
				if (total <= 0) continue;
				int way = -1;
				if (V) { double best = 0;
					for (int d = 0; d < 8; d++) if (wb[d] > 0) {
						const int nr = r + DR[d], nc = c + DC[d]; double on;
						if (nr < first + rows) on = V[((t + 1) * cells + nr * nC + nc) * 8 + 7 - d];
						else { const int x = k * nC + slot[nc]; on = k >= mid ? 1 : I(e)[x] < 0 ? 0 : V[(t * cells + J(b)[4 * mid] * nC + I(e)[x]) * 8 + J(b)[4 * k + 3] - 1]; }
						if (wb[d] * on > best) { best = wb[d] * on; way = d; }
					} }
				if (way < 0 && at + back >= u->n) { short_of = 1; break; }
				int d = way;
				if (way < 0) {      /* by chance; when steered, only a unit that can't get there before the bar ends */
					const double pick = total * F(u)[k > mid ? u->n - ++back : at++];
					for (d = 0; d < 7; d++) { run += wb[d]; if (run >= pick) break; }
					while (d > 0 && wb[d] == 0) d--;
				}
				const int nr = r + DR[d], nc = c + DC[d];
				if (nr < first + rows) { const int to = nr * nC + nc; if (E[to]++ == 0) i0[to] = 8 - d; else i1[to] = 8 - d; }
				else left[slot[nc]]++;
				if (--E[at_] == 0) i0[at_] = i1[at_] = 0; else i1[at_] = 0;
				used->G0[A + d] = 1; if (two) used->G0[B + d] = 1;
				if (hebb) { W[A + d] = W[A + d] + hebb > top ? top : W[A + d] + hebb; if (two) W[B + d] = W[B + d] + hebb > top ? top : W[B + d] + hebb; }
			}
		}
		for (int c = 0; c < nb * nC; c++) I(sum)[c] += O[c];
		if (keep) L(frames)[t] = knk(4, copy(kb), copy(k0), copy(out), ki(lost));
	}
	free(V);
	long long m = 0; for (long long i = 0; i < 64 * cells; i++) m += used->G0[i];
	K idx = ktn(6, m); m = 0; for (long long i = 0; i < 64 * cells; i++) if (used->G0[i]) I(idx)[m++] = i;
	r0(used); r0(out);
	K all = knk(9, kw, kb, k0, k1, idx, sum, ki(lost), frames, ki(gone));
	if (short_of) { r0(all); return krr("think: too few random numbers"); }
	return all;
}
