! The central brain by itself, as the theory has it (THEORY.md 2, 6 and 7; balance plan A.3): units walk alone through a sheet of cells, take routes by bias x weight, strengthen
! what they use, and are taught by where they left. What a life of 2 minutes shows, this shows in a second, so that coefficients can be looked for by the thousand.
! Left out: the eyes, the direction brain, units that meet, walls, the reward brain. The mouse is a direction, which holds for some moves; the legs may be turned.
! Each line of the standard input is a brain: name rows cols way use floor relax bend lesson gamma usual units junk own turn after seed gap
!   way: columns of a direction; use: added at each passage; relax: the share a weight of 10,000 loses in a move; bend: the power by which that share grows with the weight;
!   lesson: what a call is multiplied by (--reward-scale); gamma: ... times a^gamma, a as measured in cats; usual: how fast the usual lesson is followed, which is taken off each (0: nothing is);
!   units: of the mouse's light in a move; junk: units that come in anywhere; own, after: moves before and after the legs are turned by `turn` (in eighths); seed;
!   gap: moves between the two in which nothing comes in, and everything relaxes
! NOT A MEASURE OF A CAT (2027-01-02): it scores how straight a move points at the mouse, and has no moving mouse, speed, catches, walls or dogs.
! Don't choose constants by it until it counts catches.
! Out: name, aim (1: straight at the mouse) in each tenth of the moves before the turn and each tenth of those after it
program sheet
  use omp_lib
  implicit none
  integer, parameter :: most = 20000, steps = 4000
  character(40) :: name(most); real :: par(17, most), got(20, most); integer :: n, i, io
  n = 0
  do
    read(*, *, iostat=io) name(n+1), par(:, n+1); if (io /= 0) exit
    n = n + 1
  end do
  !$omp parallel do schedule(dynamic)
  do i = 1, n
    call life(par(:, i), got(:, i))
  end do
  do i = 1, n; write(*, '(a,20(1x,f6.3))') trim(name(i)), got(:, i); end do
contains
  subroutine life(q, got)
    real, intent(in) :: q(17); real, intent(out) :: got(20)
    real, parameter :: bias(8) = [0.5, 0.5, 0.5, 1.0, 1.0, 1.5, 1.8, 1.5], top = 2e6, turn45 = acos(-1.0) / 4
    integer, parameter :: dr(8) = [-1, -1, -1, 0, 0, 1, 1, 1], dc(8) = [-1, 0, 1, -1, 1, -1, 0, 1], offs(4) = [1, 6, 13, 18]
    integer :: nr, nc, way, own, after, t, u, r, c, d, k, s, nu, nj, x(63), hist(steps, 63), m(63), b, left, seen(20)
    integer(8) :: rng
    real :: h, fl, rl, p, lam, gam, us, mouse, goal, w(8), sm, z, say, ca, usual, hx, hy, f, a, mean
    integer(8) :: key
    real, allocatable :: wt(:, :); integer, allocatable :: last(:), mark(:, :)
    logical :: ok(8)
    nr = int(q(1)); nc = int(q(2)); way = int(q(3)); h = q(4); fl = q(5); rl = q(6); p = q(7); lam = q(8); gam = q(9); us = q(10); nu = int(q(11)); nj = int(q(12))
    own = int(q(13)); after = int(q(15)); rng = 88172645463325252_8 + 7919_8 * int(q(16), 8); do k = 1, 20; z = rnd(rng); end do
    allocate(wt(8, 8*nr*nc), last(8*nr*nc), mark(8, 8*nr*nc)); last = 0; mark = 0
    do s = 1, 8*nr*nc; do k = 1, 8; wt(k, s) = max(fl, 25 + 975 * rnd(rng)); end do; end do
    got = 0; seen = 0; usual = 0; mouse = 8 * rnd(rng)
    do t = 1, own + after
      if (rnd(rng) < 0.1) then; mouse = 8 * rnd(rng); else; mouse = modulo(mouse + 0.3 * (rnd(rng) - 0.5), 8.0); end if
      if (t == own + 1) last = last - int(q(17))
      goal = mouse; if (t > own) goal = modulo(mouse - q(14), 8.0)       ! (the way of its own legs that leads to the mouse)
      hx = 0; hy = 0; left = 0
      do u = 1, nu + nj
        if (u <= nu) then
          d = int(mouse); if (rnd(rng) < mouse - d) d = d + 1; d = modulo(d, 8)
          c = 3 + d * way + modulo(offs(1 + int(4 * rnd(rng))), way)
        else; c = 3 + int(8 * way * rnd(rng)); end if
        r = 1; d = 7; m(u) = 0; x(u) = -1
        do k = 1, steps
          s = d + 8 * (c - 1 + nc * (r - 1))
          if (last(s) < t) then; if (last(s) > 0 .or. t > 1) call fade(wt(:, s), real(t - last(s)), fl, rl, p); last(s) = t; end if
          ok = r + dr >= 1 .and. c + dc >= 1 .and. c + dc <= nc .and. (r + dr <= nr .or. (c + dc >= 3 .and. c + dc <= 2 + 8 * way))
          w = merge(bias * wt(:, s), 0.0, ok); sm = sum(w); z = rnd(rng) * sm
          do b = 1, 7; z = z - w(b); if (z < 0 .and. ok(b)) exit; end do
          if (.not. ok(b)) b = 7
          if (.not. ok(b)) b = maxloc(w, 1)
          wt(b, s) = min(top, wt(b, s) + h); m(u) = m(u) + 1; hist(m(u), u) = b + 8 * (s - 1)
          r = r + dr(b); c = c + dc(b); d = b
          if (r > nr) then; x(u) = (c - 3) / way; exit; end if
        end do
        if (x(u) >= 0) then; hx = hx + cos(x(u) * turn45); hy = hy + sin(x(u) * turn45); left = left + 1; end if
      end do
      if (left > 0 .and. hx * hx + hy * hy > 1e-6) then
        b = merge(1 + (t - 1) * 10 / max(1, own), 11 + (t - own - 1) * 10 / max(1, after), t <= own)
        got(b) = got(b) + (hx * cos(goal * turn45) + hy * sin(goal * turn45)) / sqrt(hx * hx + hy * hy); seen(b) = seen(b) + 1
      end if
      a = min(0.85, 0.42 + 0.0004 * t); mean = 0
      do u = 1, nu + nj
        if (x(u) < 0) cycle
        ca = nint(4 * (cos((x(u) - goal) * turn45) - 0.25)); mean = mean + ca / max(1, left); ca = ca - usual
        do k = 1, m(u)
          s = 1 + (hist(k, u) - 1) / 8; b = 1 + modulo(hist(k, u) - 1, 8); if (mark(b, s) == t * 64 + u) cycle
          mark(b, s) = t * 64 + u
          say = merge(0.952, 0.993, ca > 0) * ca + sqrt(abs(ca)) * log(0.9 + 0.2 * rnd(rng)); wt(b, s) = min(top, max(fl, wt(b, s) * exp(lam * a**gam * say)))
        end do
      end do
      usual = usual + us * (mean - usual)
    end do
    got = got / max(1, seen)
  end subroutine
  ! what dt moves of relaxation leave of a crossing's 8 routes, all at once
  subroutine fade(v, dt, fl, rl, p)
    real, intent(inout) :: v(8); real, intent(in) :: dt, fl, rl, p
    if (rl <= 0) return
    if (p == 0) then; v = max(fl, v * exp(-rl * dt)); else; v = max(fl, (v**(-p) + p * rl * dt / 1e4**p)**(-1 / p)); end if
  end subroutine
  real function rnd(s)
    integer(8), intent(inout) :: s
    s = ieor(s, ishft(s, 13)); s = ieor(s, ishft(s, -7)); s = ieor(s, ishft(s, 17))
    rnd = real(iand(s, 16777215_8)) / 16777216.0
  end function
end program
