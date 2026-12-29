module reactor/cli

import std/num/float64
import std/os/readline
import reactor/model
import reactor/engine
import reactor/view

type outcome
  Continue(new-config : config, new-state : state)
  Quit

fun accept-config(c : config, s : state, c1 : config) : either<string,(config,state)>
  match config-errors(c1)
    Nil -> Right((c1, s))
    errs -> Left(join-errors(errs))

fun join-errors(errs : list<string>) : string
  match errs
    Nil -> ""
    Cons(e, Nil) -> e
    Cons(e, rest) -> e ++ "; " ++ join-errors(rest)

fun set-config-float(c : config, s : state, key : string, txt : string, make : (config, float64) -> config) : either<string,(config,state)>
  match txt.parse-float64
    Nothing -> Left(key ++ " requires a number, got " ++ txt)
    Just(x) ->
      if not(x.is-finite) then Left(key ++ " must be a finite number")
      else accept-config(c, s, make(c, x))

fun set-config-int(c : config, s : state, key : string, txt : string, make : (config, int) -> config) : either<string,(config,state)>
  match txt.parse-int
    Nothing -> Left(key ++ " requires an integer, got " ++ txt)
    Just(n) -> accept-config(c, s, make(c, n))

fun set-mode-value(c : config, s : state, txt : string) : either<string,(config,state)>
  if txt == "overheat" || txt == "normal" then accept-config(c, s, c(mode = "overheat"))
  elif txt == "supercritical" || txt == "super" then accept-config(c, s, c(mode = "supercritical"))
  else Left("Mode must be overheat or supercritical")

fun set-pause-value(c : config, s : state, txt : string) : either<string,(config,state)>
  if txt == "on" || txt == "true" || txt == "1" || txt == "yes" then accept-config(c, s, c(paused = True))
  elif txt == "off" || txt == "false" || txt == "0" || txt == "no" then accept-config(c, s, c(paused = False))
  else Left("pause must be on or off")

fun set-stock(c : config, s : state, txt : string) : either<string,(config,state)>
  match txt.parse-int
    Nothing -> Left("Stock requires a non-negative integer, got " ++ txt)
    Just(n) ->
      if n < 0 then Left("Stock cannot be negative")
      else Right((c(stock-initial = n), s(stock = n)))

fun set-heat(c : config, s : state, txt : string) : either<string,(config,state)>
  match txt.parse-float64
    Nothing -> Left("Heat requires a number, got " ++ txt)
    Just(x) ->
      if not(x.is-finite) || x < 0.0 then Left("Heat must be a non-negative finite number")
      elif s.meltdown then Left("Core has already melted down; reset first")
      else Right((c, s(core-heat = x)))

fun set-coolant(c : config, s : state, txt : string) : either<string,(config,state)>
  match txt.parse-float64
    Nothing -> Left("Coolant requires a number, got " ++ txt)
    Just(x) ->
      if not(x.is-finite) || x < 0.0 then Left("Coolant must be a non-negative finite number")
      elif x > c.coolant-capacity then Left("Coolant cannot exceed capacity " ++ f2(c.coolant-capacity) ++ " mB")
      else Right((c, s(coolant = x)))

fun set-param(c : config, s : state, key : string, txt : string) : either<string,(config,state)>
  match key
    "target" -> set-config-float(c, s, key, txt, fn(cc, x){ cc(target-temp = x) })
    "safety" -> set-config-float(c, s, key, txt, fn(cc, x){ cc(safety-temp = x) })
    "melt" -> set-config-float(c, s, key, txt, fn(cc, x){ cc(melt-temp = x) })
    "cap" -> set-config-float(c, s, key, txt, fn(cc, x){ cc(heat-capacity = x) })
    "ccap" -> set-config-float(c, s, key, txt, fn(cc, x){ cc(coolant-capacity = x) })
    "parallel" -> set-config-int(c, s, key, txt, fn(cc, n){ cc(max-parallel = n) })
    "size" -> set-config-int(c, s, key, txt, fn(cc, n){ cc(rod-size = n) })
    "energy" -> set-config-float(c, s, key, txt, fn(cc, x){ cc(fuel-energy = x) })
    "innate" -> set-config-float(c, s, key, txt, fn(cc, x){ cc(fuel-innate = x) })
    "excap" -> set-config-float(c, s, key, txt, fn(cc, x){ cc(fuel-exchange = x) })
    "loss" -> set-config-float(c, s, key, txt, fn(cc, x){ cc(fuel-loss = x) })
    "cold" -> set-config-float(c, s, key, txt, fn(cc, x){ cc(cold-temp = x) })
    "otemp" -> set-config-float(c, s, key, txt, fn(cc, x){ cc(overheat-temp = x) })
    "stemp" -> set-config-float(c, s, key, txt, fn(cc, x){ cc(supercritical-temp = x) })
    "odens" -> set-config-float(c, s, key, txt, fn(cc, x){ cc(overheat-density = x) })
    "sdens" -> set-config-float(c, s, key, txt, fn(cc, x){ cc(supercritical-density = x) })
    "cond" -> set-config-float(c, s, key, txt, fn(cc, x){ cc(conductivity = x) })
    "passive" -> set-config-float(c, s, key, txt, fn(cc, x){ cc(passive-coeff = x) })
    "nscale" -> set-config-float(c, s, key, txt, fn(cc, x){ cc(natural-scale = x) })
    "hpow" -> set-config-float(c, s, key, txt, fn(cc, x){ cc(hyperbola-power = x) })
    "supply" -> set-config-float(c, s, key, txt, fn(cc, x){ cc(coolant-supply = x) })
    "stock" -> set-stock(c, s, txt)
    "mode" -> set-mode-value(c, s, txt)
    "pause" -> set-pause-value(c, s, txt)
    "heat" -> set-heat(c, s, txt)
    "coolant" -> set-coolant(c, s, txt)
    _ -> Left("Unknown parameter " ++ key)

fun parse-count(args : list<string>, def : int) : either<string,int>
  match args
    Nil -> Right(def)
    Cons(x, Nil) ->
      match x.parse-int
        Nothing -> Left("Cycle count must be an integer, got " ++ x)
        Just(n) -> if n < 0 then Left("Cycle count cannot be negative") else Right(n)
    _ -> Left("Too many cycle-count arguments")

fun ensure-can-step(s : state) : maybe<string>
  if s.meltdown then Just("Core has already melted down; reset first") else Nothing

fun affects-active-batch(key : string) : bool
  key == "parallel" || key == "size" || key == "energy" || key == "innate" || key == "excap" || key == "loss"

fun handle-set-command(c : config, s : state, args : list<string>) : console outcome
  match args
    Cons(k, Cons(v, Nil)) ->
      match set-param(c, s, k, v)
        Left(msg) ->
          println("Error: " ++ msg)
          Continue(c, s)
        Right((c1, s1)) ->
          println("Updated " ++ k ++ " = " ++ v ++ ".")
          if s1.loaded-rods > 0 && affects-active-batch(k) then println("Hint: the current batch keeps its loading-time parameters; fuel changes and the parallel limit apply from the next batch.")
          print-warnings(config-warnings(c1))
          Continue(c1, s1)
    _ ->
      println("Usage: set <parameter> <value>. Type help for the parameter table.")
      Continue(c, s)

fun handle-mode-command(c : config, s : state, args : list<string>) : console outcome
  match args
    Cons(v, Nil) ->
      match set-mode-value(c, s, v)
        Left(msg) ->
          println("Error: " ++ msg)
          Continue(c, s)
        Right((c1, s1)) ->
          println("Release mode switched to " ++ mode-info(c1).label ++ ".")
          Continue(c1, s1)
    _ ->
      println("Usage: mode <overheat|supercritical>")
      Continue(c, s)

fun handle-pause-command(c : config, s : state, args : list<string>) : console outcome
  match args
    Cons(v, Nil) ->
      match set-pause-value(c, s, v)
        Left(msg) ->
          println("Error: " ++ msg)
          Continue(c, s)
        Right((c1, s1)) ->
          println("Pause/redstone control: " ++ (if c1.paused then "yes" else "no") ++ " (blocks new fuel loading only).")
          Continue(c1, s1)
    _ ->
      println("Usage: pause <on|off>")
      Continue(c, s)

fun simulate-loop(c : config, s : state, remaining : int, print-each : bool, st : run-stats)
  if remaining <= 0 || s.meltdown then (s, st)
  else
    val r = step(c, s)
    if r.no-change then (r.state, st)
    else
      val st1 = add-step(st, r)
      if print-each then print-compact(r) else ()
      if r.state.meltdown then (r.state, st1) else simulate-loop(c, r.state, remaining - 1, print-each, st1)

fun handle-step-command(c : config, s : state, args : list<string>)
  match parse-count(args, 1)
    Left(msg) ->
      println("Error: " ++ msg)
      Continue(c, s)
    Right(n) ->
      if n <= 0 then
        println("No cycles were simulated.")
        Continue(c, s)
      else
        match ensure-can-step(s)
          Just(msg) ->
            println(msg)
            Continue(c, s)
          Nothing ->
            if n == 1 then
              val r = step(c, s)
              print-step(s, r)
              Continue(c, r.state)
            else
              val st0 = start-stats(c, s)
              val (s1, st) = simulate-loop(c, s, n, n <= 20, st0)
              print-summary(c, s, s1, st)
              Continue(c, s1)

fun handle-run-command(c : config, s : state, args : list<string>)
  match parse-count(args, 1)
    Left(msg) ->
      println("Error: " ++ msg)
      Continue(c, s)
    Right(n) ->
      if n <= 0 then
        println("No cycles were simulated.")
        Continue(c, s)
      else
        match ensure-can-step(s)
          Just(msg) ->
            println(msg)
            Continue(c, s)
          Nothing ->
            val st0 = start-stats(c, s)
            val (s1, st) = simulate-loop(c, s, n, False, st0)
            print-summary(c, s, s1, st)
            Continue(c, s1)

fun handle-start-command(c : config, s : state, args : list<string>, warm : bool) : console outcome
  match args
    Nil ->
      match config-errors(c)
        Nil ->
          val s1 = if warm then warm-state(c) else cold-state(c)
          println((if warm then "Reset to target-temperature state." else "Reset to cold-start state (298 K)."))
          Continue(c, s1)
        errs ->
          print-errors(errs)
          Continue(c, s)
    _ ->
      println(if warm then "Usage: warmstart" else "Usage: coldstart")
      Continue(c, s)

fun handle-reset-command(c : config, s : state, args : list<string>) : console outcome
  match args
    Nil -> handle-start-command(c, s, [], False)
    Cons("cold", Nil) -> handle-start-command(c, s, [], False)
    Cons("warm", Nil) -> handle-start-command(c, s, [], True)
    _ ->
      println("Usage: reset [cold|warm]")
      Continue(c, s)

fun handle-command(c : config, s : state, line : string)
  val low = line.trim.to-lower
  match low.split(" ").filter(fn(w){ w != "" })
    Nil -> Continue(c, s)
    Cons(op, args) ->
      match op
        "help" -> { print-help(); Continue(c, s) }
        "show" -> { print-config(c); print-state(c, s); print-warnings(config-warnings(c)); Continue(c, s) }
        "calc" ->
          val r = step(c, s)
          print-step(s, r)
          Continue(c, s)
        "step" -> handle-step-command(c, s, args)
        "run" -> handle-run-command(c, s, args)
        "set" -> handle-set-command(c, s, args)
        "mode" -> handle-mode-command(c, s, args)
        "pause" -> handle-pause-command(c, s, args)
        "reset" -> handle-reset-command(c, s, args)
        "coldstart" -> handle-start-command(c, s, args, False)
        "warmstart" -> handle-start-command(c, s, args, True)
        "defaults" -> { val c1 = Config(); println("Default parameters and cold-start state restored."); Continue(c1, cold-state(c1)) }
        "quit" -> Quit
        "exit" -> Quit
        _ ->
          println("Unknown command: " ++ op ++ ". Type help for the command list.")
          Continue(c, s)

fun read-line-opt() : console maybe<string>
  try({ Just(readline()) }, fn(_exn){ Nothing })

fun run-lines(c : config, s : state, lines : list<string>)
  match lines
    Nil -> Continue(c, s)
    Cons(line, rest) ->
      if line.trim == "" then run-lines(c, s, rest)
      else
        match handle-command(c, s, line)
          Quit -> Quit
          Continue(c1, s1) ->
            match run-lines(c1, s1, rest)
              Quit -> Quit
              Continue(c2, s2) -> Continue(c2, s2)

fun repl(c : config, s : state, blanks : int)
  print("reactor> ")
  match read-line-opt()
    Nothing -> println("Input ended; exiting.")
    Just(chunk) ->
      if chunk.trim == "" then
        println("")
        if blanks >= 1 then println("Input ended; exiting.")
        else repl(c, s, blanks + 1)
      else
        val lines = chunk.split("\n").map(fn(line){ line.trim })
        match run-lines(c, s, lines)
          Quit -> println("Goodbye.")
          Continue(c1, s1) -> repl(c1, s1, 0)

pub fun run-cli()
  print-banner()
  val c = Config()
  repl(c, cold-state(c), 0)
