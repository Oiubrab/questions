/ Direction constants module
/ 8 directions (1-indexed to match Fortran):
/   1=NW(-1,-1)  2=N(-1,0)  3=NE(-1,+1)
/   4=W(0,-1)    5=E(0,+1)
/   6=SW(+1,-1)  7=S(+1,0)  8=SE(+1,+1)
/ Mirrors direction constants in brain_module.f90

\d .dirs

/ Row and column deltas for directions 1-8 (access as dr[dir-1], dc[dir-1])
dr: `int$-1 -1 -1 0 0 1 1 1
dc: `int$-1 0 1 -1 1 -1 0 1

/ Opposite directions (1-indexed values, access as opp[dir-1])
/ direction_opposites(8) = [8,7,6,5,4,3,2,1]
opp: `int$8 7 6 5 4 3 2 1

/ Vertical bias: favours downward propagation (for vision signals entering top row)
/ direction_bias(8) = [0.5,0.5,0.5,1.0,1.0,1.5,1.8,1.5]
vBias: 0.5 0.5 0.5 1.0 1.0 1.5 1.8 1.5

/ RING: a brain whose left and right sides meet: its first row in the stack, its rows and its columns (none: every brain is a strip). What it sees lies
/ round the animal, so south-east and east are neighbours, and on a strip they are at opposite ends (balance plan, A.5). ringed: column c, for a cell in row r
RING: `long$()
ringed:{[r;c] $[count RING; ?[(r>=RING 0)&r<sum RING 0 1; c mod RING 2; c]; c]}

/ Move directions in angle order (E SE S SW W NW N NE), as 0-based indices into dr and dc: one place on is 45 degrees
/ (x right, y down = "S"). The vision slices and the move messages count this way
ANGLE_ORDER: 4 7 6 5 3 0 1 2i

HEADING_GRAIN: 1000        / headings are kept to a thousandth of a slot (0.045 degrees), so that a log holds them exactly
CANCELS: 1e-9              / arrows that add up to less than this have cancelled

/ The angle of (x,y) in radians, -pi to pi
atan2:{[y;x] pi: acos -1; $[x>0; atan y%x; x<0; (atan y%x)+$[y<0; neg pi; pi]; y>0; pi%2; y<0; neg pi%2; 0n]}

/ The heading of several outputs at once: each is an arrow in direction d (0 E .. 7 NE, in angle order) as long as the units
/ in it, and the heading is where their sum points, as a real number of slots: 1.5 is halfway between 1 and 2.
/ Null when nothing came out or the arrows cancel (left and right alike), like two opposite arrow keys
heading:{[units;d]
  a: d*0.25*acos -1;
  x: sum units*cos a; y: sum units*sin a;
  if[CANCELS>sqrt (x*x)+y*y; :0n];
  ((floor 0.5+HEADING_GRAIN*atan2[y;x]%0.25*acos -1) mod 8*HEADING_GRAIN)%HEADING_GRAIN}

\d .
