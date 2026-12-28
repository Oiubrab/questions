/ Steering (.steer): somebody else says which way the cat goes, and the brain's own energy takes it there (mind-control plan)
/ The brain (.sync.lead) sends each unit along the likeliest route, by the brain's own weights, to the outputs named here.
/ The energy really travels that way, so every rule that learns from the routes used works as it always does.

\d .steer

/ The goals of one bar as a flag for each brain and output, as .home.think wants them. g: the network (.mod.shape)
/ want: brain -> the outputs its energy may leave by (the central brain's for the way, the speed brain's for the pace)
goals:{[g;want] `long$raze {[nC;want;k] $[k in key want; (til nC) in want k; nC#0b]}[g`nC;want] each til (count g`b) div 4}

/ The one of the paces ps that is nearest to x
nearest:{[ps;x] first iasc abs ps-x}

\d .
