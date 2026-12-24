/ Two random-number streams, one for the world and one for the brain (viewer plan G1.2)
/ A brain re-run from its senses alone has no world drawing numbers beside it, so its own draws must not depend on
/ the world's. Each side keeps a stream; .rng.turn switches to a side's stream, saving where the other one stood
/ (q gives its generator's exact state as `system "S 0N"`; a switch costs about 1 us). With --shared-rng
/ (.rng.split 0b) both sides draw from one stream, as in every run before 2026-12-24.

\d .rng

split: 1b                          / 0b: one shared stream, .rng.turn does nothing
side: `brain                       / whose stream is live now
saved: `brain`world!("";"")        / where the stream that isn't live stands (a seed or a generator state, as text)

/ The brain keeps the stream that is running; the world's starts from its own seed the first time it is used
start:{[worldSeed] saved[`world]: string worldSeed; side:: `brain}

turn:{[s]
  if[split & s<>side;
    saved[side]: string system "S 0N";
    system "S ",saved s;
    side:: s]}

\d .
