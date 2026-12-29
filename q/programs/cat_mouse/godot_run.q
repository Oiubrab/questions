/ cat_mouse.q part: a run in the Godot world, the default (viewer plan G2.6; the user's decision of 2026-12-13)
/ Loaded by q/programs/cat_mouse.q instead of everything else when the run has neither --external-world nor
/ --senses-from. It turns the command line into the game's (godot/game/settings.gd): the world's flags become its
/ settings, with bars turned into the same length of time, and every other flag goes on to the brain the game starts.
/ Any of the game's own settings can be given as well, by its own name (--tick-rate, --lockstep, --mouse-moves ...).
/ Afterwards simLog is the run's log.

args: .z.x
die:{[why] -2 why; exit 1}
/ the game's settings and their defaults, read from its own list
settingsFile: read0 `:godot/game/settings.gd
settingLine: settingsFile where settingsFile like "\t\"*"
settingName: {(1+first where x="\"")_ (first 1_where x="\"")#x} each settingLine
settingDefault: {v: (2+first x ss "\":")_x; trim (first (where v in ",#"),count v)#v} each settingLine
defaultOf:{[n] settingDefault first where settingName~\:n}

/ a flag and its value, if the next word isn't a flag itself (a negative number isn't one)
isFlag:{x like "--*"}
starts: where isFlag each args
if[(count args) & not 0 in starts; args: ("--seed";first args),1_args; starts: where isFlag each args]   / a bare first number is the seed
words: starts cut args
if[any 2<count each words; die "Unexpected: "," " sv first words where 2<count each words]
given: (`$2_'first each words)!{$[1<count x; x 1; ""]} each words

/ the game counts time in seconds; the flags in bars, of which there are brain-rate a second
get0:{[n] $[(`$n) in key given; given `$n; defaultOf n]}
RATE: "F"$get0 "brain-rate"; TICK: "F"$get0 "tick-rate"
DEFAULT_BARS: "20000"            / as params.q MAX_BARS
/ world seconds a second when a brain plays in real time and no --speed is given: 1 is the fastest at which today's brain answers
/ all but every tick (researchNotes/BRAIN_SIZES.md §5). That of before 2026-12-28 keeps up at 4 (researchNotes/LATENCY_RESULTS.md)
DEFAULT_SPEED: enlist "1"
barsOf:{[x] b: "F"$x; if[(null b)|b<=0f; die "Not a number of bars: ",x]; b}
secs:{[x] string barsOf[x]%RATE}
ticks:{[x] string `long$TICK*barsOf[x]%RATE}

/ flags of the original world, written in q, which was removed on 2026-12-25 (viewer plan G6.1)
GONE: `$("internal-world";"walled-world";"shared-rng";"viz-port";"viz-delay-ms")
if[any b: GONE in key given; die "Removed with the q world on 2026-12-25: ",(", " sv "--",/:string GONE where b),
  ". For a run at its grain that waits for nothing: --tick-rate 10 --even-steps false --mouse-moves jumps --lockstep"]

/ flag -> the game's words for it
SAME: `seed`world`mice`evasive`distractor,`$("see-through";"mouse-step";"field-size")
toGame:{[f;v]
  s: string f;
  $[f=`$"output-dir"; ("--out-dir";v);
    f=`receptors; ("--eye-receptors";v);                    / the brain is told by the game how many its eyes have
    f=`$"load-weights"; ("--weights";v);
    f=`bars; ("--run-for";ticks v);
    f=`policy; ("--controller";v);
    f=`blink; ("--blink";":" sv secs each ":" vs v);
    f=`$"layout-every"; ("--layout-every-s";secs v);
    f=`$"relearn-schedule"; [b: ":" vs/: "," vs v;
      if[any 2<>count each b; die "--relearn-schedule must be WORLD:BARS,..."];
      ("--relearn";"," sv {x[0],":",secs x 1} each b;"--run-for";ticks string sum "J"$b[;1])];
    f=`conditions; [b: ":" vs/: "," vs v;
      if[any 2<>count each b; die "--conditions must be CONDITION:BARS,..."];
      ("--conditions";"," sv {x[0],":",secs x 1} each b;"--run-for";ticks string sum "J"$b[;1])];
    f=`$"wrap-world"; ();
    (f in SAME)|s in settingName; $[count v; ("--",s;v); enlist "--",s];
    `brain]}
turned: toGame'[key given;value given]
isBrain: `brain~/:turned
gameArgs: raze turned where not isBrain
brainFlags: " " sv raze {$[count y; ("--",string x;y); enlist "--",string x]}'[(key given) where isBrain;(value given) where isBrain]
has:{[n] any gameArgs~\:"--",n}
if[not any has each ("run-for";"run-for-s";"replay"); gameArgs,: ("--run-for";ticks DEFAULT_BARS)]
if[count brainFlags; gameArgs,: ("--brain-flags";brainFlags)]
/ nothing to wait for in lockstep or with a scripted cat: as fast as the machine goes (0)
flagOn:{[n] $[has n; not "false"~(gameArgs,enlist"") 1+first where gameArgs~\:"--",n; 0b]}
waits: flagOn["lockstep"]|$[has "controller"; not (gameArgs 1+first where gameArgs~\:"--controller") in ("brain";"keys"); 0b]
if[not any has each ("speed";"replay"); gameArgs,: ("--speed";$[waits; enlist "0"; DEFAULT_SPEED])]
/ tests compare lives of one length: here the cat dies of its bites only when asked to (the game's own default: settings.gd)
if[not any has each ("bites-to-die";"replay"); gameArgs,: ("--bites-to-die";enlist "0")]
if[not has "seed"; gameArgs,: ("--seed";string `int$.z.t)]
if[not has "out-dir"; gameArgs,: ("--out-dir";"results/seed",(gameArgs 1+first where gameArgs~\:"--seed"),"/")]
outputDir: gameArgs 1+first where gameArgs~\:"--out-dir"

quoted:{"'",ssr[x;"'";"'\\''"],"'"}
cmd: "env ",$[count g: getenv `GODOT; g; "godot"]," --headless --path godot -- "," " sv quoted each gameArgs
-1 "The Godot world: ",cmd;
/ (q keeps the output of the last command only, so the game's own words appear as they come)
said: @[system;cmd," 2>&1; echo \"exit $?\"";{die "Cannot start Godot (set GODOT to its path): ",x}]
if[not "exit 0"~last said; exit 1];
simLog: ("IIIIIIIIIFFIFI";enlist ",") 0: hsym `$outputDir,$["/"=last outputDir;"";"/"],"simulation_log.csv";
