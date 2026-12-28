/ Is the room used (.room; brain-sizes plan S.10)? On made-up traffic whose answer is known, then on a run
/ Run from the repo root: q q/tests/test_room.q
\l q/tests/harness.q
\l q/modules/analysis/room.q
-1 "test_room";
system "S 7";

/ ---- how many cells do the work ----
.t.eq["a cell's traffic is its routes in use, over all bars";.room.traffic[(0 63 64;64 65;`int$());3];2 3 0];
.t.eq["ten cells with the same traffic: 5 carry half, 9 nine tenths";.room.carry[10#7] each 0.5 0.9;5 9];
.t.eq["one cell does nearly everything";.room.carry[1000,9#1] each 0.5 0.9;1 1];
.t.eq["no traffic, no cells";.room.carry[4#0;0.5];0];

/ ---- ways apart ----
.t.near["the same ways: 0";.room.gap[(1 2;3 4);(3 4;1 2)];0f;1e-12];
.t.near["no way in common: 1";.room.gap[(1 2;3 4);(5 6;7 8)];1f;1e-12];
.t.near["half of it in common: 0.5";.room.gap[enlist 1 2;enlist 2 3];0.5;1e-12];
n: 4000; label: (n div 20)#`x`y; label: raze 20#'label;
one: {asc distinct 40?x} each n#1000;                                              / everywhere the same crowd
two: {asc distinct $[x=`x; 40?1000; 1000+40?1000]} each label;                     / each condition has a crowd of its own
mix: {asc distinct (20?1000),$[x=`x; 1000; 2000]+20?1000} each label;              / half in common
f: {first .room.apart[x;label;50;500]};
r: f each (one;two;mix);
.t.near["conditions that take the same ways: no further apart than two halves of one";(r[0]`other)-r[0]`own;0f;0.01];
.t.near["conditions with ways of their own have none in common";r[1]`other;1f;1e-12];
.t.near["half and half: half way";(r[2]`other)-0.5*r[2]`own;0.5;0.02];
.t.eq["a condition seen too seldom is left out";count .room.apart[one;@[label;til 90;:;`z];50;500];1];
.t.eq["three conditions, three pairs";exec (a,'b) from .room.apart[one;n#`x`y`z;50;500];(`x`y;`x`z;`y`z)];
.t.eq["what a bar was like";.room.labels ([] dogVision:3 -1 -1 -1; touch:("00100000";"00000001";"00000000";"00000000"); visible:1110b);`dog`wall`mouse`nothing];

/ ---- a brain's own log ----
dir: "results/_test_room/"; system "rm -rf ",dir;
.t.run "--senses-from ",.t.WALLS," --bars 60 --output-dir ",dir,"a"; .t.run "--senses-from ",.t.WALLS," --bars 60 --log-use 25 --output-dir ",dir,"b";
w: {get hsym `$dir,x,"/weights_seed7.bin"} each "ab"; u: get hsym `$dir,"b/use_log.bin";
.t.ok["--log-use only looks: the brain ends the same";(~). w];
.t.eq["the last 25 bars";u`bar;36+til 25];
/ the history in the weights file has the same routes, numbered in the stack (100 columns; the central brain from row 9)
C: u`cols; h: w[1;8] u[`bar]-1; nC: count first w[1;0];
own: {[C;nC;i] c: i div 64; k: where (c div nC) within 9,8+u`rows; i@:k; c@:k; (i mod 64)+64*(c mod nC)+C*(c div nC)-9}[C;nC] each `long$h;
.t.ok["they are the central brain's part of the history, numbered by its own columns";(own~`long$u`used)&all 0<count each own];
system "rm -rf ",dir;
.t.done[];
