module reactor/model

import std/num/float64

pub val base-temp : float64 = 298.0
pub val eps : float64 = 1.0e-9

pub struct config(
  target-temp : float64 = 1100.0,
  safety-temp : float64 = 1500.0,
  melt-temp : float64 = 1800.0,
  heat-capacity : float64 = 1000.0,
  coolant-capacity : float64 = 10000.0,
  max-parallel : int = 1,
  mode : string = "overheat",
  paused : bool = False,
  rod-size : int = 1,
  fuel-energy : float64 = 1000000.0,
  fuel-innate : float64 = 100.0,
  fuel-exchange : float64 = 100.0,
  fuel-loss : float64 = 1.1,
  cold-temp : float64 = 300.0,
  overheat-temp : float64 = 600.0,
  supercritical-temp : float64 = 1000.0,
  overheat-density : float64 = 100.0,
  supercritical-density : float64 = 250.0,
  conductivity : float64 = 1.0,
  passive-coeff : float64 = 0.02,
  natural-scale : float64 = 100.0,
  hyperbola-power : float64 = 1.0,
  coolant-supply : float64 = 500.0,
  stock-initial : int = 64
)

pub struct state(
  core-heat : float64,
  coolant : float64,
  loaded-rods : int,
  fuel-energy : float64,
  batch-total : float64,
  batch-innate : float64,
  batch-exchange : float64,
  batch-loss : float64,
  stock : int,
  elapsed : int,
  total-fuel-burn : float64,
  total-release : float64,
  total-consumption : float64,
  total-hot-overheat : float64,
  total-hot-supercritical : float64,
  meltdown : bool
)

pub struct mode-info(
  label : string,
  hot-name : string,
  temp : float64,
  density : float64
)

pub fun mode-info(c : config) : mode-info
  if c.mode == "supercritical" then
    Mode-info(label = "Supercritical", hot-name = "supercritical coolant", temp = c.supercritical-temp, density = c.supercritical-density)
  else
    Mode-info(label = "Overheat", hot-name = "overheated coolant", temp = c.overheat-temp, density = c.overheat-density)

pub fun rod-factors(size : int) : (float64, float64)
  match size
    2 -> (2.0, 1.75)
    4 -> (4.0, 2.5)
    _ -> (1.0, 1.0)

pub fun temp-of(c : config, s : state) : float64
  base-temp + s.core-heat / c.heat-capacity

pub fun target-heat-of(c : config) : float64
  (c.target-temp - base-temp) * c.heat-capacity

fun empty-batch-state(c : config, core-heat : float64) : state
  State(
    core-heat = core-heat,
    coolant = c.coolant-capacity,
    loaded-rods = 0,
    fuel-energy = 0.0,
    batch-total = 0.0,
    batch-innate = 0.0,
    batch-exchange = 0.0,
    batch-loss = 1.0,
    stock = c.stock-initial,
    elapsed = 0,
    total-fuel-burn = 0.0,
    total-release = 0.0,
    total-consumption = 0.0,
    total-hot-overheat = 0.0,
    total-hot-supercritical = 0.0,
    meltdown = False
  )

pub fun cold-state(c : config) : state
  empty-batch-state(c, 0.0)

pub fun warm-state(c : config) : state
  empty-batch-state(c, target-heat-of(c))

pub fun config-errors(c : config) : list<string>
  val e1 = if c.target-temp < 299.0 then ["Target temperature must be >= 299 K"] else []
  val e2 = if c.target-temp != c.target-temp.floor then ["Target temperature must be an integer"] else []
  val e3 = if c.target-temp >= c.safety-temp then ["Target temperature must be below safety temperature"] else []
  val e4 = if c.safety-temp <= 299.0 then ["Safety temperature must be > 299 K"] else []
  val e5 = if c.melt-temp <= c.safety-temp then ["Melt temperature must be above safety temperature"] else []
  val e6 = if c.heat-capacity <= 0.0 then ["Core heat capacity must be > 0"] else []
  val e7 = if c.coolant-capacity <= 0.0 then ["Coolant capacity must be > 0"] else []
  val e8 = if c.max-parallel < 1 then ["Parallel limit must be >= 1"] else []
  val e9 = if c.mode != "overheat" && c.mode != "supercritical" then ["Mode must be overheat or supercritical"] else []
  val e10 = if c.rod-size != 1 && c.rod-size != 2 && c.rod-size != 4 then ["Rod size must be 1, 2, or 4"] else []
  val e11 = if c.fuel-energy <= 0.0 then ["Single-rod total energy must be > 0"] else []
  val e12 = if c.fuel-innate < 0.0 then ["Inherent release rate cannot be negative"] else []
  val e13 = if c.fuel-exchange < 0.0 then ["Heat exchange capacity cannot be negative"] else []
  val e14 = if c.fuel-loss <= 0.0 then ["Heat loss coefficient must be > 0"] else []
  val e15 = if c.cold-temp <= 0.0 || c.overheat-temp <= 0.0 || c.supercritical-temp <= 0.0 then ["Coolant temperatures must be > 0 K"] else []
  val e16 = if c.overheat-density <= 0.0 || c.supercritical-density <= 0.0 then ["Coolant energy densities must be > 0"] else []
  val e17 = if c.conductivity <= 0.0 then ["Conductivity must be > 0"] else []
  val e18 = if c.passive-coeff < 0.0 then ["Passive cooling coefficient cannot be negative"] else []
  val e19 = if c.natural-scale <= 0.0 then ["Natural exponential scale must be > 0 K"] else []
  val e20 = if c.hyperbola-power <= 0.0 then ["Hyperbolic exponent must be > 0"] else []
  val e21 = if c.coolant-supply < 0.0 then ["Coolant supply cannot be negative"] else []
  val e22 = if c.stock-initial < 0 then ["Initial stock cannot be negative"] else []
  e1 ++ e2 ++ e3 ++ e4 ++ e5 ++ e6 ++ e7 ++ e8 ++ e9 ++ e10 ++ e11 ++ e12 ++ e13 ++ e14 ++ e15 ++ e16 ++ e17 ++ e18 ++ e19 ++ e20 ++ e21 ++ e22

pub fun config-warnings(c : config) : list<string>
  val w1 = if c.fuel-loss <= 1.0 then ["Heat loss coefficient <= 1; the draft expects > 1"] else []
  val w2 = if c.passive-coeff > 0.1 then ["Passive cooling coefficient > 0.1/s; results will be capped at 10%"] else []
  val w3 = if c.supercritical-density <= c.overheat-density then ["Supercritical energy density is not above overheat energy density"] else []
  val w4 = if c.overheat-temp <= c.cold-temp then ["Overheat coolant temperature is not above inlet coolant temperature"] else []
  val w5 = if c.supercritical-temp <= c.cold-temp then ["Supercritical coolant temperature is not above inlet coolant temperature"] else []
  w1 ++ w2 ++ w3 ++ w4 ++ w5

pub fun batch-progress(s : state) : float64
  if s.batch-total > 0.0 then min(100.0, max(0.0, (1.0 - s.fuel-energy / s.batch-total) * 100.0)) else 0.0
