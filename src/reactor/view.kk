module reactor/view

import std/num/float64
import reactor/model
import reactor/engine

pub fun f2(x : float64) : string
  if x.is-finite then x.show-fixed(2) else x.show

pub fun f4(x : float64) : string
  if x.is-finite then x.show-fixed(4) else x.show

fun yes-no(b : bool) : string
  if b then "yes" else "no"

fun state-status(c : config, s : state) : string
  val t = temp-of(c, s)
  if s.meltdown then "Melted down"
  elif t >= c.melt-temp then "Melt temperature reached"
  elif t >= c.safety-temp then "At or above safety temperature (inherent release only)"
  elif t > c.target-temp then "Above target temperature"
  elif t < c.target-temp then "Below target temperature"
  else "At target temperature"

pub fun print-errors(errs : list<string>)
  match errs
    Nil -> ()
    Cons(e, rest) ->
      println("Error: " ++ e)
      print-errors(rest)

pub fun print-warnings(ws : list<string>)
  match ws
    Nil -> ()
    Cons(w, rest) ->
      println("Hint: " ++ w)
      print-warnings(rest)

pub fun print-config(c : config) : console ()
  val mi = mode-info(c)
  println("================ Parameters ================")
  println("Core: heat capacity " ++ f2(c.heat-capacity) ++ " EU/K | coolant capacity " ++ f2(c.coolant-capacity) ++ " mB | parallel limit " ++ c.max-parallel.show ++ " | mode " ++ mi.label ++ " | paused " ++ yes-no(c.paused))
  println("      target " ++ f2(c.target-temp) ++ " K | safety " ++ f2(c.safety-temp) ++ " K | melt " ++ f2(c.melt-temp) ++ " K | target heat " ++ f2(target-heat-of(c)) ++ " EU")
  println("Fuel: " ++ c.rod-size.show ++ "x | single-rod total energy " ++ f2(c.fuel-energy) ++ " EU | single-rod inherent release " ++ f2(c.fuel-innate) ++ " EU/s | single-rod exchange capacity " ++ f2(c.fuel-exchange) ++ " mB/s | heat loss coefficient " ++ f4(c.fuel-loss))
  println("Coolant: inlet " ++ f2(c.cold-temp) ++ " K | overheat " ++ f2(c.overheat-temp) ++ " K / " ++ f2(c.overheat-density) ++ " EU/mB | supercritical " ++ f2(c.supercritical-temp) ++ " K / " ++ f2(c.supercritical-density) ++ " EU/mB | conductivity " ++ f4(c.conductivity))
  println("Control: passive cooling coefficient " ++ f4(c.passive-coeff) ++ " /s | natural scale " ++ f2(c.natural-scale) ++ " K | hyperbolic exponent " ++ f4(c.hyperbola-power) ++ " | supply " ++ f2(c.coolant-supply) ++ " mB/s | initial stock " ++ c.stock-initial.show ++ " rods")

pub fun print-state(c : config, s : state) : console ()
  val t = temp-of(c, s)
  println("================ Current State ================")
  println("Time " ++ s.elapsed.show ++ " s | core " ++ f2(s.core-heat) ++ " EU / " ++ f2(t) ++ " K | target gap " ++ f2(target-heat-of(c) - s.core-heat) ++ " EU")
  println("Current batch: " ++ s.loaded-rods.show ++ " rods | progress " ++ f2(batch-progress(s)) ++ "% | fuel remaining " ++ f2(s.fuel-energy) ++ " / " ++ f2(s.batch-total) ++ " EU | stock " ++ s.stock.show ++ " rods | status: " ++ state-status(c, s))
  println("Coolant " ++ f2(s.coolant) ++ " / " ++ f2(c.coolant-capacity) ++ " mB | totals: fuel burned " ++ f2(s.total-fuel-burn) ++ " EU, heat released " ++ f2(s.total-release) ++ " EU, heat consumed " ++ f2(s.total-consumption) ++ " EU")
  println("Total output: overheat " ++ f2(s.total-hot-overheat) ++ " mB | supercritical " ++ f2(s.total-hot-supercritical) ++ " mB")

fun join-list(xs : list<string>, sep : string) : string
  match xs
    Nil -> ""
    Cons(x, Nil) -> x
    Cons(x, rest) -> x ++ sep ++ join-list(rest, sep)

fun step-notes(r : step-result) : string
  val all = [
    if r.initial-loaded then "initial load " ++ r.loaded-this.show ++ " rods" else "",
    if r.replacement-loaded then "batch swap: loaded candidate " ++ r.loaded-this.show ++ " rods" else "",
    if r.batch-exhausted && not(r.replacement-loaded) then "current batch depleted" else "",
    if r.target-clamped then (if r.target-limited then "target retune limited" else "target retune active") else "",
    if r.emergency-before then "above safety temperature: inherent release only" else "",
    if r.emergency-after && not(r.emergency-before) then "safety temperature reached at cycle end" else "",
    if r.meltdown-now then "core meltdown triggered" else "",
    if r.load-blocked-paused then "paused, no loading" else "",
    if r.load-blocked-coolant then "no coolant, no loading" else "",
    if r.load-blocked-stock then "no stock, no loading" else ""
  ]
  join-list(all.filter(fn(x){ x != "" }), "; ")

pub fun print-step(s : state, r : step-result) : console ()
  println("")
  println("===== Cycle " ++ (s.elapsed + 1).show ++ " =====")
  if r.no-change then
    println("  Core already melted down or melt temperature reached; skipping cycle. Reset with reset / coldstart / warmstart first.")
  else
    println("  Mode " ++ r.mode-label ++ " | temperature " ++ f2(r.temp-before) ++ " -> " ++ f2(r.temp-after) ++ " K | core heat " ++ f2(r.heat-before) ++ " -> " ++ f2(r.heat-after) ++ " EU")
    println("  Target heat " ++ f2(r.target-heat) ++ " EU | gap " ++ f2(r.target-gap) ++ " EU | heat loss multiplier " ++ f4(r.loss-multiplier) ++ " | critical temperature " ++ f2(r.critical-temp) ++ " K")
    println("  Passive cooling " ++ f2(r.passive) ++ " EU | heat exchange " ++ f2(r.exchange-heat) ++ " EU = " ++ f2(r.exchange-volume) ++ " mB " ++ r.hot-coolant-name ++ " (capacity " ++ f2(r.exchange-capacity) ++ " mB, delta T " ++ f2(r.exchange-temp-diff) ++ " K, ideal " ++ f2(r.exchange-potential) ++ " EU)")
    println("  Current batch " ++ r.rods-active.show ++ " rods / " ++ f2(r.fuel-active) ++ " EU | releasable " ++ f2(r.current-max-heat) ++ " EU")
    val candidate-note = if r.candidate-rods > 0 then " (loss coefficient " ++ f4(r.candidate-loss) ++ ", multiplier this cycle " ++ f4(r.candidate-loss-multiplier) ++ ")" else ""
    println("  Candidate batch " ++ r.candidate-rods.show ++ " rods / " ++ f2(r.candidate-energy) ++ " EU | releasable " ++ f2(r.candidate-max-heat) ++ " EU" ++ candidate-note)
    println("  Max releasable " ++ f2(r.max-releasable) ++ " EU = current + candidate | inherent release " ++ f2(r.innate) ++ " EU/s | natural " ++ f2(r.natural) ++ " | hyperbolic " ++ f2(r.hyperbolic) ++ " | release control " ++ f2(r.regulation))
    println("  Release side " ++ f2(r.release) ++ " EU (before retune " ++ f2(r.release-before) ++ ") | consumption " ++ f2(r.consumption) ++ " EU | net heat " ++ f2(r.net-heat) ++ " EU")
    println("  Fuel: burned " ++ f2(r.fuel-burn) ++ " EU (current " ++ f2(r.burn-current) ++ " + candidate " ++ f2(r.burn-candidate) ++ ") | initial load " ++ (if r.initial-loaded then r.rods-active.show else "0") ++ " rods | batch swap " ++ yes-no(r.replacement-loaded) ++ " | stock " ++ r.stock-before.show ++ " -> " ++ r.stock-after.show)
    println("  Batch at cycle end: " ++ r.state.loaded-rods.show ++ " rods | remaining " ++ f2(r.state.fuel-energy) ++ " / " ++ f2(r.state.batch-total) ++ " EU | progress " ++ f2(batch-progress(r.state)) ++ "%")
    println("  Coolant: " ++ f2(r.coolant-in) ++ " -> " ++ f2(r.coolant-final) ++ " mB (refill " ++ f2(r.refill) ++ ", before exchange " ++ f2(r.coolant-after-refill) ++ ") | produced this cycle " ++ f2(r.hot-out) ++ " mB")
    val notes = step-notes(r)
    if notes != "" then println("  Note: " ++ notes) else ()

pub fun print-compact(r : step-result) : console ()
  if r.no-change then
    println("t=" ++ (r.state.elapsed + 1).show ++ " meltdown/temperature too high; skipped")
  else
    val notes = step-notes(r)
    println("t=" ++ r.state.elapsed.show ++ " T=" ++ f2(r.temp-after) ++ "K Q=" ++ f2(r.heat-after) ++ " fuel=" ++ f2(r.fuel-after) ++ "/" ++ f2(r.state.batch-total) ++ " cool=" ++ f2(r.coolant-final) ++ " out=" ++ f2(r.hot-out) ++ " rods=" ++ r.state.loaded-rods.show ++ " [" ++ f2(batch-progress(r.state)) ++ "%]" ++ (if notes == "" then "" else " [" ++ notes ++ "]"))

pub fun print-summary(c : config, s0 : state, s1 : state, st : run-stats) : console ()
  println("")
  println("===== Batch Result =====")
  println("  Cycles executed: " ++ st.cycles.show ++ " | time " ++ s0.elapsed.show ++ " -> " ++ s1.elapsed.show ++ " s")
  println("  Temperature " ++ f2(st.first-temp) ++ " -> " ++ f2(st.last-temp) ++ " K | range " ++ f2(st.min-temp) ++ " ~ " ++ f2(st.max-temp) ++ " K")
  println("  Release side total " ++ f2(s1.total-release - s0.total-release) ++ " EU | consumption total " ++ f2(s1.total-consumption - s0.total-consumption) ++ " EU | fuel burned " ++ f2(s1.total-fuel-burn - s0.total-fuel-burn) ++ " EU")
  println("  Overheat output " ++ f2(s1.total-hot-overheat - s0.total-hot-overheat) ++ " mB | supercritical output " ++ f2(s1.total-hot-supercritical - s0.total-hot-supercritical) ++ " mB | emergency shutdown cycles " ++ st.emergency-cycles.show)
  println("  Rods loaded " ++ st.rods-loaded.show ++ " | batch swaps " ++ st.replacements.show ++ " | final status: " ++ state-status(c, s1))
  println("  Core " ++ f2(s1.core-heat) ++ " EU / " ++ f2(temp-of(c, s1)) ++ " K | coolant " ++ f2(s1.coolant) ++ " mB | current batch " ++ s1.loaded-rods.show ++ " rods | fuel remaining " ++ f2(s1.fuel-energy) ++ " / " ++ f2(s1.batch-total) ++ " EU (progress " ++ f2(batch-progress(s1)) ++ "%) | stock " ++ s1.stock.show ++ " rods")
  if s1.meltdown then println("  ** Core melted down; simulation ended early. **") else ()

pub fun print-help() : console ()
  println("")
  println("Commands:")
  println("  show                          Show parameters, current state, and hints")
  println("  calc                          Preview the next cycle without changing state")
  println("  step [n]                      Advance n cycles; step 1 shows details, step 2..20 shows one line per cycle")
  println("  run [n]                       Advance n cycles and show a summary only")
  println("  set <parameter> <value>       Change a parameter or current state")
  println("  mode <overheat|supercritical> Switch release mode manually")
  println("  pause <on|off>                Redstone/pause control; blocks new fuel loading only")
  println("  reset [cold|warm]             Reset state; default is cold start at 298 K, warm jumps to target temperature")
  println("  coldstart                     Reset to cold start (298 K, full coolant, no loaded batch)")
  println("  warmstart                     Reset to target temperature (full coolant, no loaded batch)")
  println("  defaults                      Restore all default parameters and cold-start state")
  println("  help                          Show this help")
  println("  quit                          Exit")
  println("")
  println("set parameters:")
  println("  target          safety          melt")
  println("  cap             ccap            parallel")
  println("  size            energy          innate")
  println("  excap           loss            cold")
  println("  otemp           odens           stemp")
  println("  sdens           cond            passive")
  println("  nscale          hpow            supply")
  println("  stock           heat            coolant")
  println("  mode            pause")
  println("")
  println("Units: temperature K, energy EU, volume mB, time s. Target temperature must be an integer with 299 <= target < safety.")
  println("Max releasable = current batch releasable + candidate batch releasable; the candidate only consumes stock and becomes current when a batch swap actually happens.")
  println("Example (one command per line): defaults / warmstart / set parallel 4 / set target 1200 / step / run 60")

pub fun print-banner() : console ()
  println("Fission Demo")
  println("Initial state is cold start at 298 K; use warmstart to jump to target temperature. Type help for commands, quit to exit.")
