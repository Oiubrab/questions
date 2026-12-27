/ The brains' steps in C (.kernel): q/kernel/think.c, for brains with whole eyes (vision plan V.B1)
/ .brain.propagate is the rule and the reference: test_kernel.q runs both on the same random numbers and wants the same brain.
/ The library is built with gcc when it is missing or older than its source, into q/kernel/ (gitignored).

\d .kernel

SRC: "q/kernel/think.c"; LIB: "q/kernel/think"
/ builds under a name of its own and moves it into place, so that brains starting together don't read half a library
start:{[]
  / (in a shell of its own: q keeps the output of the last command only)
  built: "yes"~raze system "env sh -c 'test ",LIB,".so -nt ",SRC," && echo yes || echo no'";
  if[not built;
    tmp: LIB,".",(string .z.i),".so";
    @[system;"gcc -O3 -march=native -shared -fPIC -o ",tmp," ",SRC," && mv ",tmp," ",LIB,".so";
      {'"kernel: cannot build ",.kernel.SRC," (is gcc installed?): ",x," -- --engine q needs no library, and is far slower"}]];
  think:: (`$":",(first system "pwd"),"/",LIB) 2: (`think;8);}

/ A network: nC the stack's width; blocks: (first row; rows; columns; label) of each brain, senses first, then the central one,
/ and at most one it feeds (the speed brain); outs: the columns above each brain's outputs; entry: for each brain but the last, the
/ column of the next brain each of its outputs enters by (outputs beyond those let their energy go); mid: which one is central
shape:{[nC;blocks;outs;entry;mid]
  slots: {[nC;cs] @[nC#-1i;cs;:;`int$til count cs]}[nC] each outs;
  enter: {[nC;cs] nC#(`int$cs),nC#-1i}[nC] each entry,enlist `int$();
  `nC`b`o`e`mid!(`long$nC;`long$raze blocks;raze slots;raze enter;`long$mid)}

/ One bar: steps of every brain. s: (energy; first way in; second), as grids; syns nested, as everywhere
/ Returns (syns;br;inc0;inc1;routes used;units out, for each brain by output;units lost;frames;units let go)
/ goal: a flag for each brain and output (.steer.goals), when somebody steers this bar's energy to those; an empty list: nobody does
bar:{[g;syns;s;steps;keep] steered[g;syns;s;steps;keep;`long$()]}
steered:{[g;syns;s;steps;keep;goal]
  n: count raze s 0;
  r: think[`long$(g`nC;steps;$[.brain.hebbEnabled; .brain.HEBB; 0];.syn.MAX_STRENGTH;keep;g`mid),goal;.dirs.vBias;g`b;g`o;g`e;.syn.flat syns;raze each s;(steps*n)?1f];
  r[0]: .syn.asWas[syns;r 0];
  r[1 2 3]: (0N;g`nC)#/:r 1 2 3; r[5]: (g`nC) cut r 5;
  r}

\d .
