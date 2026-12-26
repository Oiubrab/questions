# Plan: more computing power, here or rented

> **Status (2026-12-26): planned, not started** (branch `offload`). Research only: its product is a note with a recommendation, and nothing in the brain or the world changes. §2 and §3 are a first look (existing timings, web pages read on 2026-12-26); nothing has been rented, benchmarked or signed up for. The predictions in §5 were written before any measurement. Tick a task only when its acceptance check passes, with the date, and add to the progress log (§9). Decisions in §7 belong to the user.

## 0. Goal

The user (2026-12-26): the internet connection here is good, so would it be useful "to offload … just for speed, and so maybe we can grow the brain and start testing on larger and larger data sets"? Compute first; "storage actually is probably fine". Something "relatively cheap at least". "It should just be a research plan."

Done when `researchNotes/OFFLOADING.md` answers, with measured numbers:
1. **What limits us** today, and what will limit a bigger brain?
2. **What does each way out give, and cost?** This machine used better, rented processors, a rented graphics card, a free service.
3. **What should we do,** at which size of experiment does renting start to pay, and what would have to be built?

For the north star: bigger brains, longer lives and the evolution plan's searches all cost computing time. This plan finds out how much of it we can have.

## 1. In short, from the first look

- **Our work suits renting.** An experiment is hundreds of separate lives that never talk to each other.
- **The price is small.** One arm of the two fundamental experiments is about 8 processor-hours: roughly 5 cents to 50 cents.
- **The q licence is the obstacle.** The free edition allows one machine and 24 cores in all. A rented machine running q *beside* this one is outside that.
- **So the brain's inner loop in a compiled language looks like the key.** It could be faster here for nothing, and a brain without q could run on any number of machines.
- **Storage needs nothing now,** except perhaps a second copy of the results.

## 2. Where we stand

| | |
|---|---|
| This machine | i9-9900K, 8 cores / 16 threads, 39 GB of memory; an RTX 4060 with 8 GB, unused by the experiments |
| Both fundamental experiments, one arm, with the scripted cats | 560 lives, 16 at once, **30 minutes** (1,826 s, `results/fe_ref`): 8.1 thread-hours for 4.4 million moves of the brain and 2 million of the scripted cats |
| One move, those runs, median | 3.6 ms for the exchange between world and brain, 2.7 ms of it in the brain. That brain predates `credit-trace`; the new one takes longer |
| Bigger brains | 6 central rows think 1.5 times as long as 3, and 9 rows 2.0 times (LATENCY_RESULTS.md, the brain of 2026-12-24) |
| Results on disk | 36 GB, with 194 GB free. One arm as above: 1.9 GB. One life packed with `zstd`: 8.0 MB → 1.5 MB |

**What follows from these:**
1. **Send whole lives away, never single moves.** The world waits for each move, so a brain on another machine would add the network's delay, probably several times today's 3.6 ms, to every one.
2. **More machines have a limit.** A life can't be split. The longest is 28,000 moves, about 2 to 3 minutes, so 30 minutes can become 3 at best, however many processors there are. Only a faster brain and world shorten it further.
3. **A faster brain alone has a limit too.** Three quarters of the exchange is the brain; the rest is messages. Making the brain free would speed the exchange up by 4 at most, and the world's own time comes on top. Beyond that, the messages and the world have to change as well.
4. **The connection is no bottleneck.** An arm's results, packed, are about 0.35 GB: half a minute at 100 Mbit/s.
5. **"Larger data sets" here means more lives, longer lives and richer worlds.** The world makes its own data, so there is nothing big to store or send.

## 3. The ways out

Prices are from the pages in §10, in US dollars before tax unless marked. Most are from price trackers and need checking at the source (R.3). "An arm" is the 8.1 thread-hours of §2, **assuming that a rented processor does as much as one of the 16 threads here, which is unmeasured.**

| | Way | Price | An arm | What stands in the way |
|---|---|---|---|---|
| **A** | **This machine, compiled brain:** the inner loop in C, called from q | nothing | nothing | has to be written, and proved to be the same brain |
| **B** | **This machine's graphics card:** many cats side by side | nothing | nothing | A first; the world has to run there too, or feed it fast enough; neurons in a brain take turns, so the gain comes from many cats, not from one big brain |
| **C** | **Rented processors, spare capacity** (AWS spot, 192 at once) | about $1.27 an hour in Singapore: 0.7 cents a processor-hour | about 5 cents | the q licence; the machine can be taken back mid-run |
| **D** | **Rented processors, steady** (Hetzner CCX63, 48) | about €1.37 an hour in Germany: 2.9 cents a processor-hour | about 23 cents | the q licence; the price has roughly tripled since 2025 |
| **E** | **A dedicated machine by the month** (Hetzner AX102) | up to €259 a month, plus €129 to set up | | far more than occasional experiments need |
| **F** | **A rented graphics card** (RTX 4090) | $0.35 to $0.90 an hour | unknown | everything under B |
| **G** | **Free: Kaggle** | nothing: about 30 card-hours a week, 4 processors | | 12 hours at a time; the q licence |
| **H** | **Free: GitHub Actions** (our repository is public) | nothing: 20 jobs at once | | its terms allow only producing, testing or publishing the project's software, so tests fit and long research runs are doubtful; the q licence |
| **I** | **A newer computer, or more of it** | to be priced | electricity | money up front |

### The q licence

KX's page for the free Community Edition says: "Usage is restricted to a single physical or virtual instance"; "All instances of the software can use a maximum of 24 CPU cores"; at most 16 GB of memory for q; and no registering several licences to get round this. So:
- **Allowed on that page's wording:** q on this machine. Moving it to one rented machine of up to 24 cores also seems to fit, but then not here at the same time, and the gain is small.
- **Not allowed:** q here and on a rented machine at once, or on several.
- **Open:** the licence agreement itself, which I haven't found, and whether KX would permit research use on more machines. The user can ask (decision 2).
- **Free of all this:** a brain that doesn't need q. Our own code is GPL-3.0 and can run anywhere.

### Storage

At 1.9 GB an arm there is room for about 100 more. Packed, five times as many. A second copy matters more than space: `results/` is left out of git, and I know of no backup. All 36 GB would cost about 25 cents a month at Backblaze B2 ($6.95 a TB); packed, about 7 GB, it would fit in its free 10 GB, or on any storage the user already has.

## 4. How it is judged

**The workload is the two fundamental experiments**, so this plan runs both, as every plan does. The brain doesn't change here, so they serve as the measuring stick rather than the question:
- **Same cats?** A life with the same seed, here and elsewhere, must give the same moves. A compiled brain must do so too, or, if it can't draw q's random numbers, must match over 16 pairs with every interval for catches and aim including 0.
- **How fast?** Lives an hour, for a whole arm and for one life alone.
- **What does it cost?** Dollars an arm, everything counted: starting up, copying, idle time, storage, tax.
- **How much work?** What has to be built and looked after.

Then the same for three sizes of ambition, each worked out from the measured times: **today** (an arm of the fundamental experiments), **bigger** (9×100 brains from the brain-sizes plan), **a search** (the evolution plan: about 5 hours on this machine for one search in one world, by its own estimate from before the Godot world; three repeats and a control are about 320 thread-hours, some $2 at C's price and €9 at D's).

## 5. Predictions (2026-12-26, before any measurement)

1. **Where the time goes:** at least 60% of a life's time is the brain, at today's size and with one life running alone.
2. **This machine has 8 cores, not 16:** 16 lives at once finish at most 1.4 times as many an hour as 8 at once.
3. **A compiled inner loop** does the propagation at least 20 times faster than q. A whole life gets only 1.5 to 3 times faster, because messages, rewards and the world remain.
4. **Same machine code, same cats:** q on another Intel or AMD processor gives identical moves for the same seeds.
5. **A rented processor** does between 0.8 and 2 times the work of one of the 16 threads here.
6. **An arm rented on spare capacity** costs under $1 with everything counted and takes under 6 minutes, of which more than a third is starting up and copying.
7. **The recommendation will be** to compile first and rent only for searches and big brains.

The fundamental experiments' own results are predicted to be unchanged: every catch count identical where the moves are, and otherwise as in §4.

## 6. Tasks

**Stage A: facts (free; no accounts)**
- [ ] **R.1 Where the time goes.** Time one life alone, then 4, 8, 12 and 16 at once, split into propagation, rewards, the rest of the brain, messages, world and writing files; memory for each life; the same at 6 and 9 central rows. *Accept:* the parts add up to within 10% of the whole; predictions 1 and 2 scored.
- [ ] **R.2 The q licence.** Read the agreement itself; list what it says about other machines, rented machines and containers, with quotes; draft the question to KX for the user to send (decision 2). *Accept:* every claim has a quote and a link, or is marked open.
- [ ] **R.3 Prices at the source.** Each way in §3 from the provider's own page: price in Australian dollars with tax, nearest region, shortest billing, limits on new accounts, what happens when a machine is taken back, how spending can be capped. Add any better provider found, and price way I with electricity. *Accept:* the table in the note has a link and a date for every price.

**Stage B: small trials (free; on this machine)**
- [ ] **R.4 A compiled inner loop, as a throwaway trial.** One function, `.brain.stepNeuron` and its fold, in C, called from q; kept out of the default. *Accept:* the same output as q on 10,000 random states, given the same random draws; speed for one step and for a whole life; prediction 3 scored; an estimate of the work for the whole brain without q.
- [ ] **R.5 Would the graphics card help?** On paper first, from R.1 and R.4: how many cats at once, what the world would have to become. A trial of the same loop for many brains at once only if the paper says at least 5 times the whole processor. *Accept:* a yes or no with the numbers behind it.
- [ ] **R.6 A life that can travel.** List all that a life needs (q or its replacement, Godot, our code, settings) and what it leaves; check that no result file or setting carries personal details, such as names in paths. *Accept:* a life run from a clean folder with only those things gives the same moves as before.

**Stage C: one rented trial (costs money; only after decisions 1 to 3)**
- [ ] **R.7 Both fundamental experiments on a rented machine**, seeds 65–80, against the same arm here. *Accept:* judged as in §4; predictions 4 to 6 scored; the bill in the note; the machine deleted, and the account shows nothing still running. If the licence rules out every way of doing it and there is no brain without q yet, this task is closed as "not possible yet", with the reason, and both experiments run here only, as the baseline.

**Stage D: write it down**
- [ ] **R.8 `researchNotes/OFFLOADING.md`:** the answer in five lines, one table over all ways, the three sizes of ambition, and the recommendation. *Accept:* every number traces to a run or a dated link.
- [ ] **R.9 What follows.** If the answer is to build something (a compiled brain, a runner for rented machines), propose it as a plan of its own. *Accept:* the user has decided (decision 5).

## 7. Decisions for the user

1. **How much may it cost?** (a) Nothing: stages A and B only. (b) Up to $20 for the one trial. (c) A monthly amount for real use. **Recommendation: (b)**, asked again before anything is rented.
2. **The q licence:** will you ask KX whether a rented machine beside this one is allowed? **Recommendation: yes.** The answer decides how much has to be built. R.2 drafts the message.
3. **Which kinds of provider are acceptable?** (a) Big clouds. (b) Also smaller hosts such as Hetzner. (c) Also marketplaces such as Vast.ai, where the machine belongs to a stranger. **Recommendation: (a) and (b).** The code is public, so little is at stake, but (c) saves cents.
4. **May the brain's inner loop leave q?** q would stay the language of the project and call the compiled part. **Recommendation: allow the trial (R.4), decide on adoption from its numbers.**
5. **What gets built afterwards,** if anything. Decide from the note.
6. **When?** **Recommendation:** stages A and B before `evolution`, `cell-network` and `3d`, which need the computing power most. Nothing else waits for it.
7. **A second copy of the results:** is there one already? If not, where should it go?

## 8. Risks and overlaps

- **Forgotten machines cost money.** A spending cap and an automatic shut-off are set before the first start.
- **A second version of the brain can drift from the first.** The substrate lab already has to be kept in step with `.brain.stepNeuron`. A compiled loop needs the same kind of test, and only one version should be the default.
- **Faster experiments tempt us to run more of them,** and with many comparisons some will look good by chance. Fresh seeds still decide.
- **Other plans:** the 3D plan's Stage C has speed-ups of the same loop, and the cell-network plan's N2 measures what networks cost here. R.1 and R.4 should be written so that both can use them. The brain-sizes plan (T.1) times big brains.

## 9. Progress log

- **2026-12-26.** Written at the user's request. Timings come from runs already on disk, prices and terms from the pages below. No benchmark, account or purchase was made.

## 10. Sources (read 2026-12-26)

- q licence: [KX usage restrictions](https://code.kx.com/licensing/usage-restrictions.html), [Licensing](https://code.kx.com/q/learn/licensing/)
- AWS spot: [RunsOn, c7a](https://go.runs-on.com/instances/ec2/c7a) (tracker, typical price over 7 days)
- Hetzner: [cloud prices](https://cloudtally.eu/hetzner-cloud-prices) and [price history](https://trackvps.com/hetzner-price-increase) (trackers), [dedicated machines](https://www.hetzner.com/dedicated-rootserver/matrix-ax/) (seen in search results only)
- Graphics cards: [Vast.ai prices](https://aicomputeradar.dev/compute/rent/vast-ai), [RunPod and Vast.ai](https://aliteq.com/runpod-vs-vast-vs-lambda-cheapest-gpu-cloud) (trackers, search results only)
- Free services: [Kaggle's limits](https://fastero.com/blog/kaggle-gpu) (third party, search results only), [GitHub Actions limits](https://docs.github.com/en/actions/reference/limits), [GitHub's terms](https://docs.github.com/en/site-policy/github-terms/github-terms-for-additional-products-and-features)
- Storage: [prices compared](https://lizard.build/blog/s3-compatible-storage) (search results only)
