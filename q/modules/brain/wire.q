/ The messages between world and brain as text: JSON, one message a line (researchNotes/BRAIN_WORLD_INTERFACE.md §2)
/ The sense tape (--record-senses, --senses-from) and the socket (--external-world) both use it. JSON has only one kind of
/ number, so decode gives every field the type the schema says; decode[encode m] is m exactly (test_wire.q).

\d .wire

VERSION: 1i          / schema version: a message with another version is refused
DIGITS: 17           / decimal digits that carry a float exactly

/ message type -> its fields and their types: i int, f float (JSON null = 0n), b boolean, I list of ints
FIELDS: (!) . flip (
  (`senses; `tick`visible`whiskers`blocked`satiety`goal`dist`left`right`steer`pace`gap!"ibIifffIIiff");
  (`ate;    (enlist `bar)!enlist "i");
  (`bitten; (enlist `bar)!enlist "i");
  (`learning; (enlist `on)!enlist "b");
  (`watch;  `on`every!"bi");
  (`look;   `part`cell!"ii");
  (`judged; `bar`cos`dot`dist`blocked`sin`wall`mice!"ifffbffF"))

/ left, right: what each eye's cells report of everything in view, by one rule: nothing in a message says what a thing is
/ fields added since recordings were first made, and what a message without them means. mice: the way to every mouse in sight, for the lessons.
/ steer: the direction a person holds (0-7, of the cat's own legs; -1: nobody steers), pace: how fast they want to go
/ gap: how far off the nearest thing is that can hurt (null: none). No input of the brain's: only a test setting reads it (--feeling told)
LATER: `judged`senses!(enlist[`mice]!enlist `float$();`steer`pace`gap!(-1;1f;0n))

encode:{[m] p: system "P"; system "P ",string DIGITS; r: .j.j m; system "P ",string p; r}

cast:{[c;x] $[c="i"; `int$x; c="f"; `float$x; c="b"; `boolean$x; c="I"; `int$x; c="F"; `float$x; '"wire: unknown field type"]}

/ Checks that hold for every message: an object with a type, and this schema version
parse0:{[x]
  m: @[.j.k;x;{[x;e] '"wire: not JSON: ",x}[x]];
  if[not 99h=type m; '"wire: not a message: ",x];
  if[not all `t`v in key m; '"wire: no type or version: ",x];
  if[not VERSION~`int$m`v; '"wire: schema version ",(.Q.s1 m`v),", this side speaks ",string VERSION];
  m}

/ A world-to-brain message, with the schema's types and field order. Extra fields are ignored; a missing one is an error
decode:{[x]
  m: parse0 x; t: `$m`t;
  if[not t in key FIELDS; '"wire: not a message for the brain: ",x];
  f: FIELDS t;
  if[t in key LATER; m: LATER[t],m];
  if[count miss: (key f) except key m; '"wire: ",(string t)," without ",", " sv string miss];
  (`t`v!(t;VERSION)),(key f)!cast'[value f;m key f]}

\d .
