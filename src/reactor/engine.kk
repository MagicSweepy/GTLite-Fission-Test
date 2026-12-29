module reactor/engine

import std/num/float64
import reactor/model

pub struct step-result(
  state : state,
  temp-before : float64 = 0.0,
  temp-after : float64 = 0.0,
  heat-before : float64 = 0.0,
  heat-after : float64 = 0.0,
  target-heat : float64 = 0.0,
  target-gap : float64 = 0.0,
  loss-multiplier : float64 = 1.0,
  mode-label : string = "",
  hot-coolant-name : string = "",
  critical-temp : float64 = 0.0,
  passive : float64 = 0.0,
  exchange-capacity : float64 = 0.0,
  exchange-temp-diff : float64 = 0.0,
  exchange-potential : float64 = 0.0,
  exchange-volume : float64 = 0.0,
  exchange-heat : float64 = 0.0,
  innate : float64 = 0.0,
  natural : float64 = 0.0,
  hyperbolic : float64 = 0.0,
  regulation : float64 = 0.0,
  current-max-heat : float64 = 0.0,
  candidate-max-heat : float64 = 0.0,
  candidate-rods : int = 0,
  candidate-energy : float64 = 0.0,
  candidate-loss : float64 = 1.0,
  candidate-loss-multiplier : float64 = 1.0,
  max-releasable : float64 = 0.0,
  release-before : float64 = 0.0,
  release : float64 = 0.0,
  consumption : float64 = 0.0,
  net-heat : float64 = 0.0,
  target-clamped : bool = False,
  target-limited : bool = False,
  initial-loaded : bool = False,
  replacement-loaded : bool = False,
  burn-current : float64 = 0.0,
  burn-candidate : float64 = 0.0,
  fuel-burn : float64 = 0.0,
  fuel-active : float64 = 0.0,
  fuel-after : float64 = 0.0,
  rods-active : int = 0,
  loaded-this : int = 0,
  stock-before : int = 0,
  stock-after : int = 0,
  batch-exhausted : bool = False,
  emergency-before : bool = False,
  emergency-after : bool = False,
  meltdown-now : bool = False,
  refill : float64 = 0.0,
  coolant-in : float64 = 0.0,
  coolant-after-refill : float64 = 0.0,
  coolant-final : float64 = 0.0,
  hot-out : float64 = 0.0,
  load-blocked-paused : bool = False,
  load-blocked-coolant : bool = False,
  load-blocked-stock : bool = False,
  no-change : bool = False
)

pub struct run-stats(
  cycles : int = 0,
  min-temp : float64 = 0.0,
  max-temp : float64 = 0.0,
  first-temp : float64 = 0.0,
  last-temp : float64 = 0.0,
  emergency-cycles : int = 0,
  rods-loaded : int = 0,
  replacements : int = 0
)

pub fun step(c : config, s : state) : step-result
  val t-before = temp-of(c, s)
  if s.meltdown || t-before >= c.melt-temp then
    val ns = if s.meltdown then s else s(meltdown = True)
    Step-result(
      state = ns,
      temp-before = t-before,
      temp-after = t-before,
      heat-before = s.core-heat,
      heat-after = s.core-heat,
      meltdown-now = not(s.meltdown),
      no-change = True
    )
  else
    val mi = mode-info(c)
    val (energy-factor, exchange-factor) = rod-factors(c.rod-size)
    val coolant-start = max(0.0, min(c.coolant-capacity, s.coolant))
    val refill = min(c.coolant-supply, c.coolant-capacity - coolant-start)
    val coolant-ready = coolant-start + refill

    val stock-before = s.stock
    val raw-rods = max(0, s.loaded-rods)
    val has-current-in = raw-rods > 0 && s.fuel-energy > eps
    val rods-in = if has-current-in then raw-rods else 0
    val fuel-in = if has-current-in then s.fuel-energy else 0.0

    // Loading is checked once per cycle. An empty core loads its first batch here; an existing batch only plans the next candidate.
    val can-load = not(c.paused) && coolant-ready > 0.0 && stock-before > 0
    val initial-loaded = not(has-current-in) && can-load
    val initial-rods = if initial-loaded then min(c.max-parallel, stock-before) else 0
    val initial-energy = if initial-loaded then initial-rods.float64 * c.fuel-energy * energy-factor else 0.0

    val cur-rods = if initial-loaded then initial-rods else rods-in
    val cur-energy = if initial-loaded then initial-energy else fuel-in
    val cur-exists = cur-rods > 0
    val cur-batch-total = if initial-loaded then initial-energy elif has-current-in then s.batch-total else 0.0
    val cur-innate = if initial-loaded then initial-rods.float64 * c.fuel-innate * energy-factor elif has-current-in then s.batch-innate else 0.0
    val cur-exchange = if initial-loaded then initial-rods.float64 * c.fuel-exchange * exchange-factor elif has-current-in then s.batch-exchange else 0.0
    val cur-loss-coeff = if initial-loaded then c.fuel-loss elif has-current-in then s.batch-loss else c.fuel-loss

    val cand-rods = if has-current-in && can-load then min(c.max-parallel, stock-before) else 0
    val cand-energy = if cand-rods > 0 then cand-rods.float64 * c.fuel-energy * energy-factor else 0.0
    val cand-loss = c.fuel-loss
    val cand-innate = if cand-rods > 0 then cand-rods.float64 * c.fuel-innate * energy-factor else 0.0
    val cand-exchange = if cand-rods > 0 then cand-rods.float64 * c.fuel-exchange * exchange-factor else 0.0

    val delta-core = max(0.0, t-before - base-temp)
    val loss-multiplier = cur-loss-coeff.pow(delta-core / 100.0)
    val candidate-loss-multiplier = cand-loss.pow(delta-core / 100.0)

    // Max releasable heat includes both the current batch and the loadable candidate batch, smoothing the batch-swap cycle.
    val cur-max-heat = if cur-exists then cur-energy / loss-multiplier else 0.0
    val cand-max-heat = if cand-rods > 0 then cand-energy / candidate-loss-multiplier else 0.0
    val max-releasable = cur-max-heat + cand-max-heat
    val passive-raw = c.heat-capacity * delta-core * c.passive-coeff
    val passive = if t-before > base-temp then min(max(passive-raw, 0.0), s.core-heat * 0.1) else 0.0
    val critical-temp = mi.temp + mi.density / c.conductivity
    val exchange-delta-raw = t-before - mi.temp
    val exchange-delta = if exchange-delta-raw > 0.0 then min(exchange-delta-raw, mi.density / c.conductivity) else 0.0
    val exchange-potential = cur-exchange * exchange-delta * c.conductivity
    val volume-floor = if mi.density > 0.0 then floor(exchange-potential / mi.density) else 0.0
    val exchange-volume = max(0.0, min(volume-floor, coolant-ready))
    val exchange-heat = exchange-volume * mi.density
    val coolant-after-exchange = coolant-ready - exchange-volume

    val natural = if cur-innate > 0.0 then cur-innate * exp(delta-core / c.natural-scale) else 0.0
    val below-safety = t-before < c.safety-temp
    // Assumption: the hyperbolic term equals the natural term at target temperature and diverges at safety temperature.
    val hyperbolic = if cur-innate > 0.0 && below-safety then natural * ((c.safety-temp - c.target-temp) / (c.safety-temp - t-before)).pow(c.hyperbola-power) else 0.0
    val regulation = if below-safety then natural - hyperbolic else 0.0
    val emergency-before = not(below-safety)
    val release-before = if emergency-before then min(max-releasable, cur-innate) else min(max-releasable, max(cur-innate, regulation + passive + exchange-heat))
    val consumption = min(s.core-heat, passive + exchange-heat)
    val net-before = release-before - consumption
    val target-heat = target-heat-of(c)
    val target-gap = target-heat - s.core-heat
    // Target retuning acts on the release side to keep heat and fuel accounting consistent; it is floored by inherent release and available fuel.
    val wants-clamp = (not(emergency-before)) && ((t-before < c.target-temp && net-before > target-gap) || (t-before > c.target-temp && net-before < target-gap))
    val (release-final, net-final, target-clamped, target-limited) =
      if wants-clamp then
        val desired-release = target-gap + consumption
        val min-release = min(max-releasable, cur-innate)
        val candidate = min(max-releasable, max(min-release, desired-release))
        val candidate-net = candidate - consumption
        val limited = abs(candidate-net - target-gap) > max(1.0e-6, abs(target-gap) * 1.0e-9)
        (candidate, candidate-net, True, limited)
      else
        (release-before, net-before, False, False)

    // Draw heat from the current batch first, then load the candidate and draw the remainder; for one type this equals release * single heat loss multiplier.
    val depletion-tol = max(1.0e-9, cur-max-heat * 1.0e-12)
    val replacement-loaded = has-current-in && cand-rods > 0 && release-final >= cur-max-heat - depletion-tol
    val burn-current =
      if not(cur-exists) then 0.0
      elif replacement-loaded then cur-energy
      else min(cur-energy, release-final * loss-multiplier)
    val candidate-heat = if replacement-loaded then max(0.0, release-final - cur-max-heat) else 0.0
    val burn-candidate = if replacement-loaded then min(cand-energy, candidate-heat * candidate-loss-multiplier) else 0.0
    val fuel-burn = burn-current + burn-candidate
    val cur-depleted = cur-exists && burn-current >= cur-energy - max(1.0e-9, cur-energy * 1.0e-12)
    val cand-left-raw = if replacement-loaded then max(0.0, cand-energy - burn-candidate) else 0.0
    val cand-exhausted = replacement-loaded && cand-left-raw <= max(1.0e-6, cand-energy * 1.0e-12)
    val after-has-batch = if replacement-loaded then not(cand-exhausted) else (cur-exists && not(cur-depleted))
    val fuel-left =
      if replacement-loaded then (if cand-exhausted then 0.0 else cand-left-raw)
      elif cur-exists && not(cur-depleted) then max(0.0, cur-energy - burn-current)
      else 0.0
    val rods-after = if not(after-has-batch) then 0 elif replacement-loaded then cand-rods else cur-rods
    val batch-total-after =
      if not(after-has-batch) then 0.0
      elif replacement-loaded then cand-energy
      elif initial-loaded then cur-batch-total
      else s.batch-total
    val batch-innate-after =
      if not(after-has-batch) then 0.0
      elif replacement-loaded then cand-innate
      elif initial-loaded then cur-innate
      else s.batch-innate
    val batch-exchange-after =
      if not(after-has-batch) then 0.0
      elif replacement-loaded then cand-exchange
      elif initial-loaded then cur-exchange
      else s.batch-exchange
    val batch-loss-after =
      if not(after-has-batch) then 1.0
      elif replacement-loaded then cand-loss
      elif initial-loaded then cur-loss-coeff
      else s.batch-loss

    val stock-after = stock-before - initial-rods - (if replacement-loaded then cand-rods else 0)
    val loaded-this = initial-rods + (if replacement-loaded then cand-rods else 0)
    val new-heat = max(0.0, s.core-heat + net-final)
    val new-temp = base-temp + new-heat / c.heat-capacity
    val meltdown-now = new-temp >= c.melt-temp
    val new-overheat-out = if c.mode == "overheat" then exchange-volume else 0.0
    val new-supercritical-out = if c.mode == "supercritical" then exchange-volume else 0.0
    val ns = State(
      core-heat = new-heat,
      coolant = coolant-after-exchange,
      loaded-rods = rods-after,
      fuel-energy = fuel-left,
      batch-total = batch-total-after,
      batch-innate = batch-innate-after,
      batch-exchange = batch-exchange-after,
      batch-loss = batch-loss-after,
      stock = stock-after,
      elapsed = s.elapsed + 1,
      total-fuel-burn = s.total-fuel-burn + fuel-burn,
      total-release = s.total-release + release-final,
      total-consumption = s.total-consumption + consumption,
      total-hot-overheat = s.total-hot-overheat + new-overheat-out,
      total-hot-supercritical = s.total-hot-supercritical + new-supercritical-out,
      meltdown = s.meltdown || meltdown-now
    )
    Step-result(
      state = ns,
      temp-before = t-before,
      temp-after = new-temp,
      heat-before = s.core-heat,
      heat-after = new-heat,
      target-heat = target-heat,
      target-gap = target-gap,
      loss-multiplier = loss-multiplier,
      mode-label = mi.label,
      hot-coolant-name = mi.hot-name,
      critical-temp = critical-temp,
      passive = passive,
      exchange-capacity = cur-exchange,
      exchange-temp-diff = exchange-delta,
      exchange-potential = exchange-potential,
      exchange-volume = exchange-volume,
      exchange-heat = exchange-heat,
      innate = cur-innate,
      natural = natural,
      hyperbolic = hyperbolic,
      regulation = regulation,
      current-max-heat = cur-max-heat,
      candidate-max-heat = cand-max-heat,
      candidate-rods = cand-rods,
      candidate-energy = cand-energy,
      candidate-loss = cand-loss,
      candidate-loss-multiplier = candidate-loss-multiplier,
      max-releasable = max-releasable,
      release-before = release-before,
      release = release-final,
      consumption = consumption,
      net-heat = net-final,
      target-clamped = target-clamped,
      target-limited = target-limited,
      initial-loaded = initial-loaded,
      replacement-loaded = replacement-loaded,
      burn-current = burn-current,
      burn-candidate = burn-candidate,
      fuel-burn = fuel-burn,
      fuel-active = cur-energy,
      fuel-after = fuel-left,
      rods-active = cur-rods,
      loaded-this = loaded-this,
      stock-before = stock-before,
      stock-after = stock-after,
      batch-exhausted = cur-depleted,
      emergency-before = emergency-before,
      emergency-after = new-temp >= c.safety-temp,
      meltdown-now = meltdown-now,
      refill = refill,
      coolant-in = coolant-start,
      coolant-after-refill = coolant-ready,
      coolant-final = coolant-after-exchange,
      hot-out = exchange-volume,
      load-blocked-paused = stock-before > 0 && c.paused,
      load-blocked-coolant = stock-before > 0 && not(c.paused) && coolant-ready <= 0.0,
      load-blocked-stock = stock-before <= 0
    )

pub fun start-stats(c : config, s : state) : run-stats
  val t = temp-of(c, s)
  Run-stats(cycles = 0, min-temp = t, max-temp = t, first-temp = t, last-temp = t, emergency-cycles = 0, rods-loaded = 0, replacements = 0)

pub fun add-step(st : run-stats, r : step-result) : run-stats
  Run-stats(
    cycles = st.cycles + 1,
    min-temp = min(st.min-temp, r.temp-after),
    max-temp = max(st.max-temp, r.temp-after),
    first-temp = st.first-temp,
    last-temp = r.temp-after,
    emergency-cycles = st.emergency-cycles + (if r.emergency-before then 1 else 0),
    rods-loaded = st.rods-loaded + r.loaded-this,
    replacements = st.replacements + (if r.replacement-loaded then 1 else 0)
  )

