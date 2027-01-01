! Trial for the brain sizes plan (S.0, 2026-12-27): one sheet of neurons that lives in Fortran between q's calls. It measures speed;
! it is not the brain: no downward pull, one sheet only, no lessons, no outputs below the last row.
! One source, two libraries. Build and run, in this folder:
!   nvfortran -O3 -stdpar=gpu -gpu=cc89,mem:managed -fPIC -shared -o liblive_gpu.so live.f90 && LIB=liblive_gpu q live.q < /dev/null
!   nvfortran -O3 -tp=native -stdpar=multicore -fPIC -shared -o liblive_cpu.so live.f90 && ACC_NUM_CORES=8 LIB=liblive_cpu q live.q < /dev/null
! One sheet of trinary neurons, every neuron moving at once. The same source runs on the card or on every core (do concurrent).
! Choose: each neuron with energy picks a way, by its weights, among the neighbours with room at the start of the step.
! Claim: each neuron takes the units that chose it, in a random order, as long as it has room. The rest stay where they were.
! Settle: energy, ways in, and strengthening by use.
module sheet
  implicit none
  integer, parameter :: dr(8) = [-1,-1,-1,0,0,1,1,1], dc(8) = [-1,0,1,-1,1,-1,0,1], hebb = 600, top = 2000000
  integer, allocatable :: w(:,:,:,:)
  integer(1), allocatable :: e(:,:), a(:,:), b(:,:), ch(:,:), ok(:,:), n1(:,:), n2(:,:)
contains
  pure integer function mix(x)                    ! a random whole number from a cell, a step and a seed
    !$acc routine seq
    integer, value :: x
    x = ieor(x, ishft(x, -16)); x = x*73244475; x = ieor(x, ishft(x, -16)); x = x*73244475; mix = ieor(x, ishft(x, -16))
  end function
  subroutine step(nr, nc, t)
    integer, intent(in) :: nr, nc, t
    integer :: i, j, k, q, ni, nj, room, m, s1, s2
    real :: v1, v2, v3, v4, v5, v6, v7, v8, tot, run, x
    real :: v(8)
    do concurrent (j = 1:nc, i = 1:nr) local(v, k, ni, nj, tot, run, x, m)
      ch(i,j) = 0; ok(i,j) = 0
      if (e(i,j) > 0) then
        tot = 0
        do k = 1, 8
          ni = i + dr(k); nj = j + dc(k); v(k) = 0
          if (ni >= 1 .and. ni <= nr .and. nj >= 1 .and. nj <= nc) then
            if (e(ni,nj) < 2) then
              v(k) = w(k,a(i,j),i,j)
              if (b(i,j) > 0) v(k) = 0.5*(v(k) + w(k,b(i,j),i,j))
            end if
          end if
          tot = tot + v(k)
        end do
        if (tot > 0) then
          x = tot*(iand(mix(i + nr*(j - 1) + 7919*t), 16777215)/16777216.0); run = 0; m = 0
          do k = 1, 8
            if (v(k) > 0 .and. run <= x) m = k
            run = run + v(k)
          end do
          ch(i,j) = m
        end if
      end if
    end do
    do concurrent (j = 1:nc, i = 1:nr) local(room, q, m, k, ni, nj, s1, s2)
      room = 2 - e(i,j); s1 = 0; s2 = 0
      if (room > 0) then
        q = iand(mix(i + nr*(j - 1) - 104729*t), 7)
        do m = 0, 7
          k = iand(q + m, 7) + 1; ni = i - dr(k); nj = j - dc(k)
          if (room > 0 .and. ni >= 1 .and. ni <= nr .and. nj >= 1 .and. nj <= nc) then
            if (ch(ni,nj) == k) then
              ok(ni,nj) = 1; room = room - 1
              if (s1 == 0) then; s1 = 9 - k; else; s2 = 9 - k; end if
            end if
          end if
        end do
      end if
      n1(i,j) = s1; n2(i,j) = s2
    end do
    do concurrent (j = 1:nc, i = 1:nr) local(k)
      if (ok(i,j) == 1) then
        k = ch(i,j)
        w(k,a(i,j),i,j) = min(top, w(k,a(i,j),i,j) + hebb)
        if (b(i,j) > 0) w(k,b(i,j),i,j) = min(top, w(k,b(i,j),i,j) + hebb)
        e(i,j) = e(i,j) - 1_1
        if (e(i,j) == 0) a(i,j) = 0
        b(i,j) = 0
      end if
      if (n1(i,j) > 0) then
        if (e(i,j) == 0) then; a(i,j) = n1(i,j); else; b(i,j) = n1(i,j); end if
        e(i,j) = e(i,j) + 1_1
      end if
      if (n2(i,j) > 0) then
        b(i,j) = n2(i,j); e(i,j) = e(i,j) + 1_1
      end if
    end do
  end subroutine
  subroutine fade(nr, nc)                         ! one pass over every weight: what a lesson or relaxation costs at most
    integer, intent(in) :: nr, nc
    integer :: i, j, k, m
    do concurrent (j = 1:nc, i = 1:nr, m = 1:8, k = 1:8)
      w(k,m,i,j) = max(100, int(w(k,m,i,j)*0.999))
    end do
  end subroutine
  integer(8) function energy(nr, nc)
    integer, intent(in) :: nr, nc
    integer :: i, j
    energy = 0
    do concurrent (j = 1:nc, i = 1:nr) reduce(+:energy)
      energy = energy + e(i,j)
    end do
  end function
end module
! What q calls. The brain stays here (on the card) between calls; q sends what the senses say and gets the bottom row's energy back
module door
  use iso_c_binding
  use sheet
  implicit none
  integer :: rows, cols, clock
  interface
    function ktn(t, n) bind(c) result(k)
      import :: c_int, c_long_long, c_ptr
      integer(c_int), value :: t
      integer(c_long_long), value :: n
      type(c_ptr) :: k
    end function
  end interface
contains
  subroutine numbers(k, x)
    type(c_ptr), intent(in) :: k
    integer(c_int), pointer, intent(out) :: x(:)
    integer(c_long_long), pointer :: head(:)
    integer(c_int), pointer :: all(:)
    call c_f_pointer(k, head, [2]); call c_f_pointer(k, all, [head(2) + 4]); x => all(5:)
  end subroutine
  function born(k) bind(c) result(r)              ! rows, columns
    type(c_ptr), value :: k
    type(c_ptr) :: r
    integer(c_int), pointer :: x(:), y(:)
    integer :: i, j, m, q
    call numbers(k, x); rows = x(1); cols = x(2); clock = 0
    if (allocated(w)) deallocate(w, e, a, b, ch, ok, n1, n2)
    allocate(w(8,8,rows,cols), e(rows,cols), a(rows,cols), b(rows,cols), ch(rows,cols), ok(rows,cols), n1(rows,cols), n2(rows,cols))
    do concurrent (j = 1:cols, i = 1:rows) local(m, q)
      do m = 1, 8; do q = 1, 8
        w(q,m,i,j) = 25 + modulo(mix(q + 8*m + 64*(i + rows*(j - 1))), 976)
      end do; end do
      e(i,j) = 0; a(i,j) = 0; b(i,j) = 0
    end do
    r = ktn(6, 1_c_long_long); call numbers(r, y); y(1) = rows*cols
  end function
  function move(k) bind(c) result(r)              ! steps, then a number for each column of the top row
    type(c_ptr), value :: k
    type(c_ptr) :: r
    integer(c_int), pointer :: x(:), y(:)
    integer(c_int), allocatable :: into(:), from(:)
    integer :: j, t
    call numbers(k, x); allocate(into(cols), from(cols)); into = x(2:cols+1)
    do concurrent (j = 1:cols)
      if (into(j) > 0 .and. e(1,j) == 0) then; e(1,j) = 1; a(1,j) = 2; end if
    end do
    do t = 1, x(1); clock = clock + 1; call step(rows, cols, clock); end do
    do concurrent (j = 1:cols)
      from(j) = e(rows,j)
    end do
    r = ktn(6, int(cols, c_long_long)); call numbers(r, y); y = from
  end function
  function print_of(k) bind(c) result(r)          ! a fingerprint of the whole brain: energy, and every weight
    type(c_ptr), value :: k
    type(c_ptr) :: r
    integer(c_int), pointer :: y(:)
    integer :: i, j, m, q, s1, s2
    s1 = 0; s2 = 0
    do concurrent (j = 1:cols, i = 1:rows) reduce(+:s1)
      s1 = s1 + e(i,j)
    end do
    do concurrent (j = 1:cols, i = 1:rows, m = 1:8, q = 1:8) reduce(+:s2)
      s2 = s2 + iand(mix(w(q,m,i,j) + 64*(i + rows*(j-1)) + 8*m + q), 1048575)
    end do
    r = ktn(6, 2_c_long_long); call numbers(r, y); y(1) = s1; y(2) = s2
  end function
end module
