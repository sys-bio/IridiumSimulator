# Specification — Stochastic Simulation for Iridium (Delphi)

**Status:** Built, 2026-09-08. §10 records what shipped and what it cost; read that before
changing the panel, because three of the four bugs found during the build are invisible until
you re-run something twice.
**Engine:** libRoadRunner's Gillespie SSA, via the wrappers added to
`..\libRoadRunner_Delphi_Bindings\uRoadRunner.pas` on 2026-07-15.

---

## 1. The decision this document exists to record

**Stochastic simulation is a mode of the existing time-course panel, not a fourth analysis
frame.**

The metadata format settles it. In `..\Antimony_Metadata_Library\simulation-metadata-spec.md`
§314–322 a stochastic run is not a new task kind — it is `@simulate` with `solver: gillespie`,
and `implementation.md:711` already maps that name to `KISAO:0000029`. `uMetaExperiments`
routes an experiment to a panel by **task kind**. Make stochastic its own panel and that
routing has to start switching on solver name instead, which breaks the one rule that unit is
built on.

Everything else agrees. Time start/end/points, the X and Y observable selection, the sliders,
the plot styling, CSV export, `@plot` handling and the Text tab are identical between the two.
A second frame duplicates all of it and then has to be kept in step with it forever.

So `btnStochasticClick` shows `FFrameTimeCourse` and puts it in stochastic mode. It is a
shortcut to a mode, not a separate destination.

**Both toolbar buttons are the switch.** `btnStochastic` calls `SetStochastic(True)` and
`btnTimeCourse` calls `SetStochastic(False)`. The panel carries no mode control of its own —
a dropdown was built and then removed to save vertical space — so the Time Course button
setting the mode back is not a nicety: without it a user who had gone stochastic could reach
the panel with no way back to CVODE.

## 2. What the engine actually does — measured, not assumed

Before designing the ensemble loop, three things were verified by running a probe against
Iridium's own `roadrunner_c_api.dll` (`getVersion()` = 20902, i.e. 2.9.2). This section is the
evidence for §3 and §4; do not change those without re-running something equivalent.

### 2.1 The single-run entry points work

`gillespie`, `gillespieEx`, `gillespieOnGrid` and `gillespieOnGridEx` all return proper
mass-conserving trajectories. The bindings' own suite covers this
(`Tests/TestRoadRunner.pas`, four Gillespie tests inside a 68/68 pass), and
`GillespieOnGrid_ConservesMassOnGrid` asserts S1+S2 = 10 at **every** one of 11 grid points
over 0..20 — which no amount of accidental success would produce.

### 2.2 A repeated call CONTINUES; it does not start over

This is the finding that matters most, and it is what makes `gillespieOnGridEx` *look* broken
when it is not. Five successive calls on `S1 -> S2`, `k1 = 0.5`, `S1(0) = 100`, over 0..5:

```
Q1: five calls, NO reset between them
  call 1     S1[t=0] = 100.00   S1[t=5] =   7.00
  call 2     S1[t=0] =   7.00   S1[t=5] =   1.00
  call 3     S1[t=0] =   1.00   S1[t=5] =   0.00
  call 4     S1[t=0] =   0.00   S1[t=5] =   0.00
  call 5     S1[t=0] =   0.00   S1[t=5] =   0.00
```

Each run resumes from the state the previous one left. Write the obvious ensemble loop — call
it N times, collect the matrices — and trajectory 2 starts at trajectory 1's endpoint,
trajectory 3 lower still, and from the fourth on every "trajectory" is a flat line at zero.
The symptom is an ensemble that collapses to nothing after a few repeats, which reads exactly
like a broken entry point.

```
Q2: five calls, reset() before each
  call 1     S1[t=0] = 100.00   S1[t=5] =   8.00
  call 2     S1[t=0] = 100.00   S1[t=5] =  13.00
  call 3     S1[t=0] = 100.00   S1[t=5] =  11.00
  call 4     S1[t=0] = 100.00   S1[t=5] =   7.00
  call 5     S1[t=0] = 100.00   S1[t=5] =   8.00
```

**`reset` before every repeat is not defensive tidiness — it is what makes an ensemble an
ensemble.** Same shape as the rule the steady-state panel already lives by: one reset covers
exactly one run.

### 2.3 The RNG advances between calls

The five reset runs above end at 8, 13, 11, 7, 8 — five genuinely different trajectories, not
five copies of one. So no explicit re-seeding is needed to get variation; seeding is only
needed for *reproducibility* (§4.2).

### 2.4 The averaging entry points are unusable

`gillespieMeanOnGrid`, `gillespieMeanOnGridEx`, `gillespieMeanSDOnGrid` and
`gillespieMeanSDOnGridEx` are **guarded off in the bindings** — each raises a clear exception
rather than crashing or returning silent zeros. In roadrunner 2.9.2 they access-violate when
no prior gillespie run has happened, and otherwise return a correctly-shaped matrix in which
every species column is 0.0. Confirmed independently from Delphi and from Python/ctypes
against the same DLL; see `..\libRoadRunner_Delphi_Bindings\Tests\gillespie_mean_bug.md`.

**Iridium therefore computes mean and SD itself.** That is not a workaround to feel bad
about — it is what the binding's own comment instructs. It does mean the repeat loop is
Iridium's code, and §4 through §7 all follow from that.

## 3. Two kinds of ensemble

Both are wanted, and they are not interchangeable.

| | On grid | Off grid ("raw") |
| :---- | :---- | :---- |
| Call | `gillespieOnGridEx (t0, t1, nPoints)` | `gillespieEx (t0, t1)` |
| Time points | the same for every trajectory | each trajectory's own reaction event times |
| Rows per run | fixed, known in advance | varies per run |
| Mean / SD / bands | **yes** | **no** — see below |
| Shows the discrete steps | no, sampled | yes, this is what the algorithm really does |

An off-grid ensemble cannot be averaged. The trajectories do not share time points and do not
even have the same number of them, so there is nothing to average *across*. Getting statistics
out of raw runs means resampling them onto a common grid first, which is a deliberate
"later, if asked" item and not part of this design.

**This difference must be visible in the UI, not silently implied.** In off-grid mode the
mean / SD options are *hidden*, not merely ignored — see §4.5 for why hidden rather than
greyed out. A user who ticks "show mean" and gets no mean has been lied to.

Single-run (repeats = 1) should default to **off grid**, because that is the honest picture of
one stochastic trajectory. Ensembles default to **on grid**, because that is the only one that
supports the statistics people run ensembles for.

## 4. Panel controls

New controls on `uFrameTimeCourse`, visible only in stochastic mode.

### 4.1 Mode

`SetStochastic(AOn)` is the single entry point, called from the two toolbar buttons. It sets
`FStochastic`, then calls `ApplyIntegratorForMode`, which is what actually matters:
`setIntegrator('gillespie')` or `setIntegrator('cvode')`. RoadRunner's own view of the world
is that this is an integrator choice, and the panel must not build a parallel notion of mode
that can disagree with the engine — **the switch sets the integrator, and the integrator is
the truth.** `FStochastic` only records what to push.

Two things that look like defensiveness and are not:

- **Re-entering the same mode is not a no-op.** The panel may never have been shown, so the
  group box has not been laid out; and a reload may have rebuilt the engine on its default
  integrator since last time. Only the cache invalidation is gated on an actual change, so
  pressing Time Course while already deterministic does not discard results.
- **`SessionModelReloaded` re-applies the mode.** A reload rebuilds the engine from the model
  text, and it comes back on CVODE regardless of what the panel is showing.

### 4.2 Repeats and seed

| Control | Meaning |
| :---- | :---- |
| `Repeats` | ensemble size, ≥ 1. 1 means a single trajectory, and no statistics are computed from it. |
| `Seed` | fixed value, or "random each run". |

Both names come from the spec's own forward-looking section (§739: *"`repeats`, `seed` on
`@simulate`"*), so they are already chosen for us and should not be renamed to something
Iridium prefers.

Seeding exists for reproducibility, not for variation — §2.3 shows variation is free. A fixed
seed must make a run repeatable, which means the seed is applied **once before the ensemble**,
not re-applied per repeat (re-seeding identically before each repeat would produce N identical
trajectories — the exact bug §2.3 rules out by accident).

### 4.3 Grid / raw

`chkOnGrid` follows §3, and it **stays live at all times**. An earlier version locked it while
the statistics boxes were ticked, to "explain" the dependency. Once those boxes are hidden
rather than greyed (§4.5), that lock becomes a disabled checkbox that is the only route back —
the exact trap the hiding was meant to avoid.

### 4.4 Display

What is drawn from an ensemble: individual trajectories, mean, mean ± SD band, or a
combination. Percentile bands are a plausible later addition and the design should not
foreclose them, but they are not in scope now.

### 4.5 Hidden, never greyed out

**Options that do not apply are hidden. There are no `Enabled := False` lines in
`UpdateStochasticControls`, and adding one is a change of policy rather than a tweak.**

A disabled control tells the user they cannot have something without telling them how to get
it; they are left hunting for the switch that would wake it up. A control that is simply
absent until it becomes meaningful asks no such question, and its *appearing* is itself the
feedback that what they just ticked mattered.

The corollary, learned the hard way: **the visibility condition must be ONE thing.** The
statistics boxes were first gated on `repeats > 1 AND on-grid`, and they then stayed invisible
however many times the grid switch was toggled — which is the greying-out problem in a new
costume, since nothing said the other half was the repeat count. The rule that sorts it:

> gate visibility on what makes the option **impossible**, not on what makes it *degenerate*.

Off the grid, statistics are impossible — there are no common time points to average at. At
one repeat they are merely degenerate. So visibility hangs on the grid switch alone, and the
repeat count is handled in `WantStats`, which still requires more than one run. The hints say
so, which is where a soft condition belongs.

`edtSeed` follows the same rule: hidden while "Random seed" is ticked, not greyed.

## 5. The run loop

```
snapshot user styling  (PlotBeginRebuild)
apply seed if fixed
for i := 1 to Repeats:
    Session.RoadRunner.reset            <- §2.2, mandatory
    m := gillespieOnGridEx(...)  or  gillespieEx(...)
    accumulate / retain
    update progress; allow cancel
compute mean and SD if on grid and requested   <- §2.4, in Delphi
plot
restore styling  (PlotEndRebuild), then ApplyPlotMetadata
```

Points that are not negotiable:

- **`reset` before each repeat.** §2.2.
- **Mean and SD accumulate in Delphi.** §2.4. Use a running sum and sum-of-squares rather than
  retaining N full matrices when only statistics are wanted — an on-grid ensemble of 1000 runs
  over a 1000-point grid is otherwise a lot of memory held for no reason. When individual
  trajectories are being *displayed*, they have to be retained anyway.
- **`chkAlwaysReset` does not govern this.** In deterministic mode it is the user's choice; in
  ensemble mode the reset is the definition of the run, so the checkbox is irrelevant and
  should not be consulted.
- **Progress and cancel.** Copy `uFrameParameterScan` — `pbScanProgress` plus the
  `Application.ProcessMessages` loop and, importantly, its `FRunningScan` re-entrancy guard.
  Pumping messages means slider events and repeat button-presses can arrive mid-run; the scan
  panel already learned this and the guard is the lesson.

## 6. The plot

### 6.1 `skEnsemble`

`TSeriesKind` in `..\RhodyComponents\PlottingComponent\Source\uPlotSeries.pas:16` gains a third
member:

```pascal
TSeriesKind = (skSimulation, skData, skEnsemble);
```

**Append it; never insert it.** The kind is persisted as `Ord(SeriesKind)` in the styling JSON
(`uPlotSeries.pas:712`, read back at `:748`), so appending keeps every existing snapshot
readable — 0 stays `skSimulation`, 1 stays `skData`. Inserting would silently re-label every
saved series in every application that shares this component.

Why a new kind rather than distinct names (`S1 #1`, `S1 #2`, …): the styling snapshot matches
saved entries to live series by **name + kind, each consumed once**, precisely because a data
overlay and its simulated counterpart usually share a name. N identically-named `skSimulation`
series would defeat that matching outright. Distinct names would work but pollute the legend
and the exported CSV headers with N columns per observable, and would make "colour all the
trajectories of S1" impossible to express.

Consequences to implement in `SkPlotPaintBox`:

- `ClearSeriesKind(skEnsemble)` works as for the other kinds (the existing implementation at
  `:1247` is already generic — no change needed there).
- `PlotClearSimulationSeries` in `TfrmMain` must clear `skEnsemble` **as well as**
  `skSimulation`. Ensemble traces are computed output and belong to whichever analysis
  produced them; they are emphatically not durable the way `skData` is.
- `SaveSettings` currently skips only `skData` (`:1538`) on the grounds that overlays are
  host-managed. Ensemble traces should be styled **as a group**, not as N independent entries,
  so the snapshot stores one entry per ensemble rather than one per trajectory.

This is a change in the RhodyComponents tree, which is compiled into several other
applications. It is additive and the enum is appended, so nothing existing changes behaviour —
but it is still a shared-tree change and was agreed before being made.

### 6.2 Styling and CSV overlays are shared with deterministic mode

`ActiveAnalysisKey` (`ufMain.pas:4068`) is the filing label under which the plot's styling is
saved (`Plot.SaveSettings` / `RestoreSettings`) and under which `FDataFilesByPanel` keys the
loaded CSV overlays.

**Decision: stochastic and deterministic share the single key `'TimeCourse'`.** Colours a user
sets on a deterministic run carry over to the stochastic one, and a CSV overlay loaded against
one is still there for the other. This is what was asked for, and it is defensible on its own
terms — the usual reason to run both is to compare them, and a comparison in which the two
change colour and lose the reference data when you flip modes is a worse comparison.

`ActiveAnalysisKey` therefore needs **no change at all**, which is the other argument for it.
If the shared styling ever becomes annoying — an ensemble and a single curve do want different
line widths — splitting it is a one-line change to that function to consult the panel's mode.
Recorded here so that option is not rediscovered from scratch.

## 7. Things that will be got wrong

- **Non-integer molecule counts.** Gillespie tracks discrete molecules. A model written in
  concentrations with a compartment volume ≠ 1 yields fractional populations, and the results
  are quietly wrong rather than refused. Warn in the panel; do not block — the user may know
  exactly what they are doing.
- **Sliders re-running the whole ensemble.** In deterministic mode a drag re-simulates
  continuously. With an ensemble behind it that is unusable, so stochastic mode sets
  `ReleaseOnlyMode := True` (steady state already does this) and should cap repeats while
  dragging. This meets the batch-reset work already in `uFrameSliderContainer`: "Reset all"
  reports once through `OnSlidersBatchChanged`, so it costs one ensemble, not one per slider.
- **A stochastic run cannot be validated by eye against a deterministic one.** They differ
  legitimately. Any "does this look right" check has to be against the mean of a large
  ensemble, or against a conserved quantity — which, as §2.1 shows, is the sharpest available
  test and the one the bindings' own suite uses.

## 8. Downstream, not in the first cut

| Consumer | What it needs |
| :---- | :---- |
| Text tab (`ITextViewProvider`) | What does an ensemble show as text? Mean and SD grid, presumably, rather than N trajectories. |
| `GetPythonScript` | `te.gillespie` plus the repeat loop and the `reset` inside it — the generated script must reproduce §5, including the reset, or it will exhibit §2.2 in Tellurium. |
| SED-ML export | `KISAO:0000029` on the algorithm; `repeats` as a `repeatedTask`. The metadata library already knows the KISAO term. |
| `@simulate solver: gillespie` | Applying the preset must set the mode, and hence the integrator. Per the standing rule, applying **never** computes. |

## 9. Open

- Percentile bands as an alternative to ± SD.
- Resampling raw ensembles onto a grid so §3's statistics restriction can be lifted.
- Whether a fixed seed should be recorded into the metadata block on export, so a figure is
  reproducible from the file alone. Probably yes, but it interacts with `@simulate seed:`
  which the spec lists as forward-looking rather than defined.

---

## 10. What shipped, and what it cost

Built 2026-09-08. §8 is still outstanding in full — Python export, SED-ML, `@simulate
solver: gillespie` and `@output` are untouched, so a stochastic result cannot yet be exported
or driven from a metadata block.

### 10.1 Verified, not merely compiled

The ensemble loop was checked against a case with a closed-form answer, because a stochastic
result cannot be eyeballed (§7). For `S1 → S2` with mass action, S1 at time *t* is
Binomial(N₀, e^−kt), which gives a mean **and** a standard deviation to compare against —
the SD is the half a wrong variance formula would fail silently:

```
   t     ens.mean   binomial   determ.    ens.sd   binom.sd
   0.0    100.000    100.000    100.000     0.000     0.000
   1.0     60.765     60.653     60.653     4.792     4.885
   3.0     22.760     22.313     22.313     4.046     4.163
   5.0      8.580      8.208      8.209     2.845     2.745
```

400 repeats; worst mean deviation 0.522, worst SD deviation 0.118. The same harness runs the
loop **without** the reset and asserts it breaks: mean S1 at *t* = 0 comes out as **0.0375**
instead of 100, which is §2.2 reproduced on demand. Re-run something equivalent before
changing `RunOneTrajectory` or the accumulation in `RunStochastic`.

### 10.2 The styling snapshot cannot be trusted with per-member facts

**This is the lesson most likely to bite the next change, and it bit three times in a row.**

`skEnsemble` series are saved as ONE styling entry and that entry is applied to every member
of the group (§6.1) — which is what makes a colour edit apply to the whole cloud, and is
right. But the entry is a *full* style blob, so on restore every member also inherits the
first member's `showInLegend`, and the previous run's `lineColor` including its alpha. The
symptoms were, in order:

| symptom | cause |
| :---- | :---- |
| a single trajectory drawn nearly invisible | inherited the alpha of the last 100-run ensemble |
| the legend listing every trajectory | every member inherited member 0's `showInLegend = True` |

Both are properties of **the ensemble drawn now**, not of the one that was saved. So both are
re-imposed *after* `PlotEndRebuild`, by `IAnalysisContext.PlotStyleEnsembleGroups(alpha, width)`,
which touches only the alpha channel, the line width and the legend flag — the hue stays
whatever was restored, so a colour the user picked survives.

The general rule, and the one to apply to anything added later:

> A grouped snapshot entry may carry only what is true of the **whole group**. Anything that
> distinguishes one member from another must be re-imposed after the restore.

CLAUDE.md already records the same hazard in a different costume: `PlotEndRebuild` putting the
old X-axis title back over the one `PlotData` just set.

### 10.3 Never compute a layout from the layout

`SizeStochasticGroup` fits `gbStochastic` to whichever rows are showing. The first version
measured the live children and set the box's height from the result — and the panel grew a
little on **every** Simulate. The output of one call was part of the input to the next: the
children sit in a box whose height had just changed, FMX may adjust a child as the box
relayouts, and the whole thing ratchets.

It is now a pure function of which rows are visible, from three constants (`BOTTOM_TRAJ`,
`BOTTOM_STATS`, `BOTTOM_PROGRESS`) that mirror the `.fmx`, plus a `MAX_H` clamp so that a
drift between the constants and the `.fmx` costs a few wrong pixels once rather than unbounded
growth. **Those constants and the `.fmx` must be changed together.**

### 10.4 Layout as built

Rows, at a 25px pitch, in `gbStochastic` (width 306):

```
Repeats: [    ]   ☐ Fixed grid
☑ Random seed   [ 1234 ]                 (the seed box hides when Random is on)
☑ Show individual trajectories
☐ Show mean   ☐ Show +/- SD              (both hide when Fixed grid is off)
[======= progress =======]  [Cancel]     (only while a run is in flight)
```

Height is 104 / 129 / 155 for those three states, from `SizeStochasticGroup`. The panel has no
mode control: the toolbar is the switch (§4.1).

`BOTTOM_MARGIN` (10) is the macOS allowance as well as the visual gap: the row constants come
from the `.fmx`, whose control heights are what FMX renders on **Windows**, and macOS styles
render taller. It is the one number to raise if anything touches the frame after the port, and
`MAX_H` is derived from it so that raising it cannot silently hit the clamp.

**Trajectory opacity scales with ensemble size** — 255 at one trajectory down to 65 above a
hundred, with line width 2.5 down to 1.0. The fade exists only because a large ensemble at
full strength is a solid block rather than a distribution; applying it at one trajectory just
makes the run look washed out beside the deterministic curve it is being compared with. The
steps are a judgement about legibility, written out rather than derived from an exponent so
they can be retuned a row at a time.
