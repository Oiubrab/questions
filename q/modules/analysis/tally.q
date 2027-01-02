/ What a cat is judged by (.tally), for every report (the user, 2027-01-02: "the only metrics we should be analyzing on is the metrics that matter"):
/   catches   mice caught, in 1,000 bars
/   bites     bites of a dog, in 1,000 bars
/   walls     moves that a wall stopped, % of all
/   away      of the moves with a dog within NEAR_DOG units, the % that took the cat further from where the dog was. Standing still, or pushing a wall, isn't moving away
/   still     moves that went nowhere, %: a cat that stands still is bitten less and hits no walls, so it is read beside the others
/ and, when something changes, by how much of its catches comes back and how soon (back). How straight a cat heads at a mouse is no measure: one that meets the
/ mouse where it will be, or goes round a wall, heads elsewhere and catches more. The same in Python: scripts/experiments/tally.py (test_analysis.q holds the two together)

\d .tally

NEAR_DOG: 20f       / units between their edges: the dog is near
STEP: 0.01          / units: a move has to take it this much further to count as one away
SLOT: 0.25*acos -1  / a direction of the logs, in radians
TYPES: `tick`catX`catY`dist`blocked`caught`bitten`dogGap`dogWay!"IFFFBBBFF"

/ How wide the world of run d is (it wraps, so a move over the edge is a short one)
field:{[d] `float$(.j.k raze read0 hsym `$d,"/run.json")[`settings]`$"field-size"}

/ A row a tick: caught, bitten, blocked, still, near (a dog), away (from it). t: world_ticks.csv, in which dogGap and dogWay are of before the tick's move, catX
/ and catY of after it (logs from before the dog's place was logged: never near)
judge:{[field;t]
  has:{[t;c] $[c in cols t; t c; count[t]#0n]}[t];
  way: SLOT*has`dogWay;
  went:{[f;x] neg[0.5*f]+((x-prev x)+0.5*f) mod f}[field] each (t`catX;t`catY);
  along: (went[0]*cos way)+went[1]*sin way;
  near: ((has`dogGap) within (0f;NEAR_DOG))&not null along;
  (`tick`caught`bitten`blocked#t),'([] still:not 0f<t`dist; near:near; away:near&along<neg STEP)}

read:{[d] f: hsym `$d,"/world_ticks.csv"; h: `$"," vs first read0 f; judge[field d;((" "^TYPES h);enlist ",") 0: f]}

/ The measures over the rows of t; f: rows a bar (.arm.stretch)
NAMES: `catches`bites`walls`away`still
of:{[f;t] n: count t; NAMES!(1000f*f*sum[t`caught]%n;1000f*f*sum[t`bitten]%n;100f*sum[t`blocked]%n;100f*sum[t`away]%sum t`near;100f*sum[t`still]%n)}

/ How many bars until, over the last win bars, it caught `goal` in 1,000 (null: never, or there was no goal to reach). caught: one value a bar
back:{[win;goal;caught] if[(null goal)|goal<=0f; :0N]; m: 1000f*(win msum caught)%win; w: where ((til count caught)>=win-1)&m>=goal; $[count w; 1+first w; 0N]}

\d .
