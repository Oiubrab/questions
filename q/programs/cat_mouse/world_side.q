/ cat_mouse.q part: the world side of the bar (viewer plan G1.1: the internal world)
/ Loaded by q/programs/cat_mouse.q before bar_loop.q; defines functions only. The world owns the field, walls,
/ layouts, the mouse, the dog, the cat's body (position, legs, satiety), vision and touch as computed from
/ positions, catches and respawns, and every measurement it logs. It talks to the brain only in messages
/ (researchNotes/BRAIN_WORLD_INTERFACE.md §2): it answers the brain's request with `senses`, receives `move`, and
/ sends `ate`, `bitten` and `judged` through toBrain at the moment each happens (the internal world's channel;
/ G1.3 puts a socket in its place). It never reads the brain's state: test_split.q checks every global these
/ functions name against the brain side's names.
/ State is global (as in the single script); assignments to it inside these functions use :: or an amend.

/ ---- one world tick before the brain's bar: returns the senses message ----
worldTick:{[bar]
  / re-learning world (G.4): the body's legs and eyes, and the goal
  if[relearn;
    worldNow:: (relearnSched 0) relearnEnds binr bar;
    wd: .relearn.WORLDS worldNow;
    legPerm:: wd 0; eyePerm:: wd 1; goalSign:: wd 2];
  / the body's food store decays on world time (D9)
  satiety*: SAT_DECAY;
  / the true distance before anything moves (the brain's adaptive threshold reads it as `dist`)
  prevDist:: .vision.toroidalDist[catPos;mousePos;FIELD_SIZE];
  / W.6: a new random layout every LAYOUT_EVERY bars (cat, mice and dog moved clear of walls)
  if[(not null LAYOUT_EVERY) & (bar>1i) & 0i=(bar-1i) mod LAYOUT_EVERY;
    system "S ",string 104729+userSeed+(bar-1i) div LAYOUT_EVERY;
    wallsRaw:: .world.randomLayout[6;FIELD_SIZE]; WT:: .world.tile[wallsRaw;FIELD_SIZE];
    clr:{[p] $[.world.inWall[WT;p;2f]; .world.clearPos[WT;2f;{FIELD_SIZE*2?1f}]; p]};
    catPos:: clr catPos; mice:: clr each mice; if[distractor; dogPos:: clr dogPos];
    if[POLICY=`planner; planFree:: .world.freeGrid[WT;FIELD_SIZE;PLAN_G;1f]; planFor:: 0n 0n];
    system "S ",string userSeed+bar];
  / mouse movement (every MOUSE_MOVE_INTERVAL bars; stepM is defined in state.q)
  if[0i=bar mod MOUSE_MOVE_INTERVAL;
    mousePos:: stepM mousePos;
    if[NMICE>1i; mice[mouseIdx]: mousePos; mice:: @[mice;(til count mice) except mouseIdx;stepM]];
    if[distractor; dogPos:: stepM dogPos]];
  / W.5 evasive: a mouse within EVADE_R steps away from the cat (flee, defined in state.q)
  / The current mouse's position (its random step, or its respawn after a catch) is copied into mice
  / first, for one mouse as for several: otherwise a single evasive mouse kept fleeing from where it
  / was caught, next to the cat, and was caught again every bar (fixed 2026-11-03)
  if[evasive;
    mice[mouseIdx]: mousePos;
    mice:: flee each mice; mousePos:: mice mouseIdx];
  / W.5 several mice: the one the cat sees (and the world judges moves against) this bar is the nearest
  / visible one, or the nearest if none is visible
  if[NMICE>1i;
    mice[mouseIdx]: mousePos;
    md: {.vision.toroidalDist[catPos;x;FIELD_SIZE]} each mice;
    mv: $[worldOn & not seeThrough; {.world.visible[WT;catPos;catPos+.vision.torDelta[catPos;x;FIELD_SIZE]]} each mice; (count mice)#1b];
    mouseIdx:: $[any mv; first (where mv) iasc md where mv; first iasc md];
    mousePos:: mice mouseIdx];

  / vision: in a wrapped world the cat sees the nearest copy of the mouse across the edges
  mouseSeen:: $[wrapWorld; catPos+.vision.torDelta[catPos;mousePos;FIELD_SIZE]; mousePos];
  visionSlice:: .vision.visionSlice[catPos;mouseSeen;IN_LEN];
  / Phase W: the mouse is hidden in the blink cycle's hidden bars, or behind a wall. Hidden means no
  / vision input at all (the slice is logged as -1)
  visible:: $[blink; BLINK[0]>(bar-1i) mod sum BLINK; 1b];
  if[worldOn & visible & not seeThrough; visible:: .world.visible[WT;catPos;mouseSeen]];
  if[not visible; visionSlice:: -1i];
  sinceSeen:: $[visible; 0i; sinceSeen+1i];
  wVis[bar-1]: visible; wSince[bar-1]: sinceSeen;
  / eyes: in a remapped world the true slice lights a different input column
  col: $[visionSlice<0i; -1i; relearn; eyePerm visionSlice; visionSlice];
  / W.5 dog: its slice, if visible (the brain injects it with its own label)
  if[distractor;
    dogSeen:: catPos+.vision.torDelta[catPos;dogPos;FIELD_SIZE];
    dogVis:: $[worldOn & not seeThrough; .world.visible[WT;catPos;dogSeen]; 1b];
    dogSlice:: $[dogVis; .vision.visionSlice[catPos;dogSeen;IN_LEN]; -1i]];
  / touch: whiskers within reach of a wall; the direction of last bar's blocked move
  wh: $[worldOn; `int$.world.whiskers[WT;catPos;WHISKER]; `int$8#0i];

  `t`v`tick`vision`dogVision`visible`whiskers`blocked`satiety`goal`dist!
    (`senses;1i;bar;col;$[distractor; dogSlice; -1i];visible;wh;$[null lastBlockedDir; -1i; lastBlockedDir];
     satiety;goalSign;prevDist)}

/ ---- the brain's move arrives: move the body, catch, respawn, measure ----
/ mv: the `move` message (dir: a direction in angle order, after the brain's wiring; dist: output count, 0 = none)
worldApply:{[bar;mv]
  wMoveDist:: mv`dist;
  / scripted baseline policy (W.0): a controller of the world's that drives the body instead of the brain;
  / one 5-unit move a bar
  if[scripted;
    mouseV: $[wrapWorld; .vision.torDelta[catPos;mousePos;FIELD_SIZE]; mousePos-catPos];
    polDir:: $[POLICY=`planner;
      [if[not planFor~mousePos; planD:: .world.distField[planFree;mousePos;FIELD_SIZE]; planFor:: mousePos];
       .world.plannerDir[WT;planD;catPos;mouseV;5f;FIELD_SIZE]];
      .world.policyDir[POLICY;visible;visionSlice;mouseV;lastSeenDir;rand 2i;`int$rand 8]];
    if[visible & POLICY in `reactive`persist; lastSeenDir:: polDir];
    wMoveDist:: 1i];
  moveAlignment:: 0n;
  if[wMoveDist>0i;
    oldCat: catPos;
    targetPos: mousePos;
    / legs (re-learning worlds) remap the commanded direction; the identity by default
    moveDir: $[scripted; polDir; legPerm .relearn.ANGLE_ORDER mv`dir];     / angle order -> .dirs index -> legs
    catDx: `float$moveDirCol[moveDir] * wMoveDist * 5.0;
    catDy: `float$moveDirRow[moveDir] * wMoveDist * 5.0;
    / Wrapped world: the cat wraps; otherwise it is clamped to the box (F12)
    / Walled world: the move stops just short of the first wall in its way (end unwrapped)
    wMove: $[worldOn; .world.move[WT;oldCat;(catDx;catDy)]; (oldCat;0b)];
    blocked:: wMove 1; wBlocked[bar-1]: blocked;
    lastBlockedDir:: $[blocked; `int$.relearn.ANGLE_ORDER?moveDir; 0Ni];   / touch: felt on the next bar
    newX: $[worldOn; wMove[0;0] mod FIELD_SIZE; wrapWorld; (catPos[0]+catDx) mod FIELD_SIZE; 0.0 | FIELD_SIZE & catPos[0]+catDx];
    newY: $[worldOn; wMove[0;1] mod FIELD_SIZE; wrapWorld; (catPos[1]+catDy) mod FIELD_SIZE; 0.0 | FIELD_SIZE & catPos[1]+catDy];
    actualMove: $[worldOn; wMove[0]-oldCat; wrapWorld; (catDx;catDy); (newX-oldCat[0];newY-oldCat[1])];
    targetMove: $[wrapWorld; .vision.torDelta[oldCat;targetPos;FIELD_SIZE]; (targetPos[0]-oldCat[0];targetPos[1]-oldCat[1])];
    if[((.vision.norm actualMove)>0.001)&((.vision.norm targetMove)>0.001);
      moveAlignment:: .vision.alignment[actualMove;targetMove];
      ep: (bar-1i) div EPOCH_SIZE;
      epochAlignSum[ep]+:moveAlignment;
      epochAlignCount[ep]+:1i];

    / catch check: path to point distance. Wrapped world: test the unwrapped path against the nearest copy
    closestDist: $[worldOn;
      .vision.pathDist[oldCat;wMove 0;oldCat+.vision.torDelta[oldCat;mousePos;FIELD_SIZE]];
      wrapWorld;
      .vision.pathDist[oldCat;oldCat+(catDx;catDy);oldCat+.vision.torDelta[oldCat;mousePos;FIELD_SIZE]];
      .vision.pathDist[oldCat;(newX;newY);mousePos]];
    if[closestDist<2.0;
      catchesCount+:1i;
      wCaught[bar-1]: 1b;
      satiety+: 1f;                               / food: the brain feels it in next bar's satiety
      show "CATCH #",(string catchesCount)," at bar ",(string bar)," (dist: ",(string closestDist),")";
      / the brain hears of the catch now, before the respawn (its catch boost draws random numbers, and the
      / internal world keeps today's order of draws)
      toBrain `t`v`bar!(`ate;1i;bar);
      / respawn the mouse 30-45 units from the cat
      rdx: (2*(rand 1.0))-1.0; rdy: (2*(rand 1.0))-1.0;
      rd: .vision.norm (rdx;rdy);
      if[rd>0.0; rdx:rdx%rd; rdy:rdy%rd];
      rDist: 30.0 + 15.0*(rand 1.0);
      mousePos:: $[wrapWorld;
        .vision.wrapPos[(newX+rdx*rDist; newY+rdy*rDist);FIELD_SIZE];
        (0.0 | FIELD_SIZE & newX+rdx*rDist;
         0.0 | FIELD_SIZE & newY+rdy*rDist)];
      if[worldOn; if[.world.inWall[WT;mousePos;2f]; mousePos:: .world.clearPos[WT;2f;ringPos[(newX;newY);FIELD_SIZE]]]]];

    / W.5 dog: touching it bites (the brain is told, before the dog respawns) and the dog respawns
    dogCos: 0n; dogDist: 0n;
    if[distractor;
      dogV: .vision.torDelta[oldCat;dogPos;FIELD_SIZE];
      if[2f>.vision.pathDist[oldCat;oldCat+actualMove;oldCat+dogV];
        dogContacts+:1i;
        toBrain `t`v`bar!(`bitten;1i;bar);
        dogPos:: $[worldOn; .world.clearPos[WT;2f;ringPos[(newX;newY);FIELD_SIZE]]; ringPos[(newX;newY);FIELD_SIZE;0]]];
      / the move's cosine to the dog and the dog's distance before the move (the approach punishment reads them)
      dogDist: .vision.norm dogV;
      dogCos: .vision.dot[actualMove%.vision.norm actualMove;dogV%dogDist]];

    catPos:: (newX;newY);
    currDist: .vision.toroidalDist[catPos;mousePos;FIELD_SIZE];

    / the move judged against the mouse it was aimed at (targetPos, before the move): on a catch bar mousePos has
    / already respawned (fixed 2026-12-13; test: test_weights.q, greedy moves all count as towards).
    / cos: the move's cosine to it; dot: the unnormalised move on the unit direction (--raw-dot-reward)
    desV: $[wrapWorld; .vision.torDelta[oldCat;targetPos;FIELD_SIZE]; targetPos-oldCat];
    desLen: .vision.norm desV;
    cosV: 0n; dotV: 0n;
    if[desLen>0.001;
      des: (desV[0]%desLen;desV[1]%desLen);
      cosV: .vision.dot[(catDx;catDy)%.vision.norm (catDx;catDy);des];
      dotV: .vision.dot[(catDx;catDy);des]];
    toBrain `t`v`bar`cos`dot`dist`dogCos`dogDist!(`judged;1i;bar;cosV;dotV;currDist;dogCos;dogDist)];

  / G.4: goal alignment this bar (null if no move) = move cosine x goal sign
  if[relearn; relearnGA[bar-1]: goalSign*moveAlignment];
  if[wMoveDist<=0i; lastBlockedDir:: 0Ni];           / no move, nothing blocked
  if[NMICE>1i; mice[mouseIdx]: mousePos];
  }

/ Every name the world side owns (state and settings): the brain side never names one (test_split.q)
WORLD_NAMES: `relearn`relearnSched`relearnEnds`worldNow`legPerm`eyePerm`goalSign`satiety`SAT_DECAY`prevDist,
  `catPos`mousePos`FIELD_SIZE`LAYOUT_EVERY`userSeed`wallsRaw`WT`mice`distractor`dogPos`POLICY`planFree`PLAN_G,
  `planFor`planD`MOUSE_MOVE_INTERVAL`stepM`NMICE`mouseIdx`evasive`flee`worldOn`seeThrough`wrapWorld`mouseSeen,
  `visionSlice`visible`blink`BLINK`sinceSeen`wVis`wSince`dogSeen`dogVis`dogSlice`WHISKER`lastBlockedDir,
  `wMoveDist`scripted`polDir`lastSeenDir`moveAlignment`moveDirCol`moveDirRow`blocked`wBlocked`epochAlignSum,
  `epochAlignCount`catchesCount`wCaught`ringPos`dogContacts`relearnGA
