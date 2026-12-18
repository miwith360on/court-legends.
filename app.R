# ============================================================
# Court Legends  v1.9  -  Character creation, drills and stat resets (built in Claude Duet)
# Run in RStudio: open this file and click "Run App", or in the Console:
#   shiny::runApp('C:/Users/Kqumo/Documents/court_legends_2')
#
# World:  Rookie Town -> Route 1 -> Blacktop City (Gym 1) -> Route 2 -> Riverside (Gym 2)
#
# Battles: possessions alternate.
#  - Your ball: pick a shot. The CPU picks a defense you can't see.
#  - Their ball: pick a defense. The CPU picks a shot you can't see.
#  Defense: Contest (-10% any shot), Block (great vs Drive, weak vs Three),
#           Steal (risky), Rest (+20 stamina, no D).
#  Rebounds: a miss can be an offensive rebound (you keep the ball).
#  Signature moves unlock at Lv 3, once per battle.
#  Gatorade (from the gear shop): +40 stamina, uses your possession.
#
# Progress: shots train shooting, drives train speed, stops train defense,
#  long battles train stamina. No stat cap. Wins give XP and coins.
#  Coins buy gear (permanent stat boosts) and Gatorade.
#  Progress saves to court_legends_save.rds in this folder.
# ============================================================

library(shiny)

SAVE_FILE <- "court_legends_save.rds"
`%||%` <- function(a, b) if (is.null(a)) b else a
# A creature's species (what it plays like). Created creatures have their own
# name, so the species lives in $species; everyone else is named after theirs.
kind_of <- function(cr) cr$species %||% cr$name

# ---- Species (starting stats) -------------------------------
species <- list(
  Blazehoop = list(shooting = 85, speed = 60, defense = 50, stamina = 100),
  Dunkadon  = list(shooting = 55, speed = 70, defense = 80, stamina = 120),
  Swishtail = list(shooting = 75, speed = 90, defense = 55, stamina = 90),
  # Wild-only species: you can only get these by recruiting them
  Rimrattler = list(shooting = 70, speed = 70, defense = 70, stamina = 100),
  Glasshog   = list(shooting = 50, speed = 55, defense = 85, stamina = 135),
  Zoomander  = list(shooting = 65, speed = 95, defense = 50, stamina = 85)
)
STARTERS  <- c("Blazehoop", "Dunkadon", "Swishtail")
SQUAD_MAX <- 6

new_creature <- function(name, level = 1) {
  b <- species[[name]]
  list(name = name, level = level, xp = 0,
       shooting = b$shooting, speed = b$speed, defense = b$defense,
       max_stamina = b$stamina, stamina = b$stamina, points = 0,
       train = list(shooting = 0, speed = 0, defense = 0, stamina = 0),
       wins = 0, losses = 0,
       coins = 0, gear = character(0), drinks = 0,
       badges = character(0), beaten = character(0), bench = list())
}

# Older saves don't have the newer fields yet
upgrade_save <- function(p) {
  if (is.null(p)) return(NULL)
  p$coins  <- p$coins  %||% 0
  p$gear   <- p$gear   %||% character(0)
  p$drinks <- p$drinks %||% 0
  p$badges <- p$badges %||% character(0)
  p$beaten <- p$beaten %||% character(0)
  p$bench  <- p$bench  %||% list()
  if (is.null(p$moves_used)) p$moves_used <- list(Jumper = 0, Three = 0, Drive = 0)
  p
}

# ---- Squad -----------------------------------------------------
# The active creature carries the coach's stuff (coins, gear, badges...).
# Gear and badge bonuses belong to the coach, so they move to whoever is active.
COACH_FIELDS <- c("coins", "gear", "drinks", "badges", "beaten", "bench", "wins", "losses", "rival", "moves_used",
                  "cd_seen",   # cd_seen: games already turned into coach lab drills (coach_drills.R)
                  "world")     # world: the roaming trainers' levels, records and news (roaming_trainers.R)

coach_bonus <- function(p) {
  b <- list(shooting = 0, speed = 0, defense = 0, max_stamina = 0)
  for (g in p$gear) { it <- SHOP[[g]]; if (!is.na(it$stat)) b[[it$stat]] <- b[[it$stat]] + it$amt }
  for (bd in p$badges) { st <- BADGE_STAT[[bd]] %||% "shooting"; b[[st]] <- b[[st]] + 2 }
  b
}
apply_bonus <- function(cr, b, sign) {
  for (st in names(b)) cr[[st]] <- cr[[st]] + sign * b[[st]]
  cr$stamina <- min(cr$stamina, cr$max_stamina)
  cr
}

# Swap the active creature with bench slot i
swap_active <- function(p, i) {
  b   <- coach_bonus(p)
  old <- apply_bonus(p, b, -1)
  new <- p$bench[[i]]
  for (f in COACH_FIELDS) { new[[f]] <- p[[f]]; old[[f]] <- NULL }
  new$bench[[i]] <- old
  new <- apply_bonus(new, b, +1)
  new$stamina <- new$max_stamina
  new
}

# A beaten wild creature, cleaned up to join the bench
to_recruit <- function(cpu) {
  r <- new_creature(kind_of(cpu), cpu$level)
  r$name <- cpu$name                       # an evolved CPU keeps its evolved name...
  r$species <- cpu$species; r$evo <- cpu[["evo"]]   # ...and its species and stage (evolutions.R)
  r$shooting <- cpu$shooting; r$speed <- cpu$speed; r$defense <- cpu$defense
  r$max_stamina <- cpu$max_stamina; r$stamina <- cpu$max_stamina
  r$str_pts <- cpu$str_pts; r$wt_adj <- cpu$wt_adj   # strength and weight (weight_room.R)
  for (f in COACH_FIELDS) r[[f]] <- NULL
  r
}

recruit_chance <- function(p, cpu) {
  margin <- p$points - cpu$points
  max(0.30, min(0.90, 0.40 + 0.05 * margin))
}

# CPU opponent. Wild ones land around your level; trainers set their own.
make_cpu <- function(level, kind = NULL, style = NULL, boost = 0, boost_stat = "shooting") {
  lvl  <- max(1, level)
  if (!is.null(kind) && !(kind %in% names(species))) kind <- ev_call("evo_base_of", NULL, kind)
  cpu  <- new_creature(kind %||% sample(names(species), 1), lvl)
  bump <- (lvl - 1) * 2
  cpu$shooting    <- cpu$shooting + bump
  cpu$speed       <- cpu$speed + bump
  cpu$defense     <- cpu$defense + bump
  cpu$max_stamina <- cpu$max_stamina + (lvl - 1) * 3
  cpu$stamina     <- cpu$max_stamina
  cpu[[boost_stat]] <- cpu[[boost_stat]] + boost
  cpu$style       <- style
  cpu$persona     <- pick_persona(style)
  cpu <- wr_call("wr_cpu", cpu, cpu)   # strength by the same rule as yours (weight_room.R)
  # Lv 10 and 25: the CPU evolves by the same rule as you (evolutions.R)
  ev_call("evo_cpu", cpu, cpu)
}

# ---- Progression formulas -----------------------------------
train_need <- function(stat) ceiling(10 * (stat / 50)^2)   # practice for the next +1
xp_needed  <- function(level) round(50 * level^1.5)        # XP for the next level
ovr <- function(cr) round(mean(c(cr$shooting, cr$speed, cr$defense)))

# ---- Offense moves ------------------------------------------
moves <- list(
  Jumper = list(stat = "shooting", base = 0.50, pts = 2, cost = 10),
  Three  = list(stat = "shooting", base = 0.35, pts = 3, cost = 15),
  Drive  = list(stat = "speed",    base = 0.55, pts = 2, cost = 20),
  Rest   = list(stat = NA,         base = NA,   pts = 0, cost = -30)
)
move_train <- list(
  Jumper = list(stat = "shooting", try = 2, make = 1),
  Three  = list(stat = "shooting", try = 3, make = 1),
  Drive  = list(stat = "speed",    try = 3, make = 1)
)

# ---- Defense moves ------------------------------------------
def_moves <- list(
  Contest = list(cost = 5,   label = "Contest (-10% on jumpers and threes, -5 stamina)"),
  Block   = list(cost = 10,  label = "Block (great vs Drive, weak vs Three, -10)"),
  Steal   = list(cost = 15,  label = "Steal (risky, -15 stamina)"),
  Rest    = list(cost = -20, label = "Rest (+20 stamina, no D)")
)
block_mod <- c(Jumper = -0.15, Three = -0.05, Drive = -0.25)

# ---- Signature moves (unlock at SIG_LEVEL, 1x per battle) ----
SIG_LEVEL <- 3
sig_moves <- list(
  Blazehoop = list(name = "Deep Three",    stat = "shooting", base = 0.30, pts = 4, cost = 25,
                   desc = "4-point bomb from way downtown"),
  Dunkadon  = list(name = "Posterizer",    stat = "speed",    base = 0.60, pts = 2, cost = 25,
                   effect = "drain", desc = "Slam that drains 25 of their stamina"),
  Swishtail = list(name = "Ankle Breaker", stat = "speed",    base = 0.60, pts = 2, cost = 20,
                   effect = "ankle", desc = "Crossover that ignores their defense"),
  Rimrattler = list(name = "Bank Shot",    stat = "shooting", base = 0.48, pts = 3, cost = 20,
                   desc = "Off the glass: a 3-pointer that's easier to make"),
  Glasshog  = list(name = "Putback Slam",  stat = "defense",  base = 0.60, pts = 2, cost = 20,
                   effect = "drain", desc = "Crashes the rim and drains 25 of their stamina"),
  Zoomander = list(name = "Blur Step",     stat = "speed",    base = 0.60, pts = 2, cost = 20,
                   effect = "ankle", desc = "Euro step that ignores their defense")
)
sig_ready <- function(cr) cr$level >= SIG_LEVEL && !isTRUE(cr$sig_used)
# What Professor Hoops says in the coach lab. He used to say "Level 3 unlocks your
# signature move" at every level, which read like a lock even after it was unlocked.
hoops_line <- function(p) {
  sg <- sig_moves[[kind_of(p)]]$name %||% "your signature move"
  if ((p$level %||% 1) >= SIG_LEVEL)
    sprintf("Professor Hoops: Nice work, coach! %s is unlocked, so use it once a game. Badges come from gym leaders.", sg)
  else
    sprintf("Professor Hoops: Keep training! Level %d unlocks %s. Badges come from gym leaders.", SIG_LEVEL, sg)
}

# ---- Rebounding ---------------------------------------------
reb_rating  <- function(cr) cr$defense + cr$max_stamina / 2 + wr_call("wr_reb", 0, cr)   # strength and weight (weight_room.R)
oreb_chance <- function(att, def) {
  tired <- if (att$stamina < 30) 0.10 else 0
  king  <- ds_call("ds_oreb_mod", 0, att, def)   # Rebounding King (defense_specialists.R)
  max(0.10, min(0.45 + max(0, king), 0.25 + (reb_rating(att) - reb_rating(def)) / 250 - tired + king))
}

# ---- Defense specialists hook (defense_specialists.R) ---------
# Calls a helper from that file if it loaded. If it didn't, or the helper
# errors, the game carries on as if there were no specialties.
ds_call <- function(f, default, ...) {
  if (!isTRUE(get0("DS_ON", ifnotfound = FALSE)) || !exists(f, mode = "function")) return(default)
  tryCatch(get(f, mode = "function")(...), error = function(e) default)
}

# ---- Loadouts hook (loadouts.R) -------------------------------
# Same idea: if loadouts.R didn't load, every creature carries Jumper, Three,
# Drive and its signature move, as before.
lo_call <- function(f, default, ...) {
  if (!isTRUE(get0("LO_ON", ifnotfound = FALSE)) || !exists(f, mode = "function")) return(default)
  tryCatch(get(f, mode = "function")(...), error = function(e) default)
}

# ---- Evolutions hook (evolutions.R) ---------------------------
# Same idea again: if evolutions.R didn't load, nobody evolves.
ev_call <- function(f, default, ...) {
  if (!isTRUE(get0("EV_ON", ifnotfound = FALSE)) || !exists(f, mode = "function")) return(default)
  tryCatch(get(f, mode = "function")(...), error = function(e) default)
}

# ---- Weight room hook (weight_room.R) -------------------------
# Same idea: if weight_room.R didn't load, strength and weight don't exist
# and battles play as before.
wr_call <- function(f, default, ...) {
  if (!isTRUE(get0("WR_ON", ifnotfound = FALSE)) || !exists(f, mode = "function")) return(default)
  tryCatch(get(f, mode = "function")(...), error = function(e) default)
}

# ---- Battle logic -------------------------------------------
make_chance <- function(attacker, defender, move) {
  stat_bonus <- (attacker[[move$stat]] - defender$defense) / 200
  tired_pen  <- if (attacker$stamina < 30) 0.15 else 0
  move$base + stat_bonus - tired_pen
}
clamp <- function(x) max(0.05, min(0.95, x))

# One possession: `att` runs `off_move`, `def` plays `def_move`.
resolve_possession <- function(att, def, off_move, def_move) {
  out <- list(made = NA, stolen = FALSE, oreb = FALSE)
  is_sig <- off_move == "Sig"
  sig    <- if (is_sig) sig_moves[[kind_of(att)]] else NULL
  # A move learned in loadouts.R plays like one of the starting moves (off_key)
  lm      <- if (is_sig) NULL else lo_call("lo_move", NULL, off_move)
  off_key <- if (!is.null(lm)) lm$like else off_move
  # A defense specialty plays like Contest, Block or Steal, only stronger
  sp <- ds_call("ds_spec", NULL, def_move)
  if (!is.null(sp)) { out$spec <- def_move; def_move <- sp$base }
  dcost <- if (!is.null(sp)) sp$cost else def_moves[[def_move]]$cost
  # Cold Front from their last trip: this possession only
  chill <- att$chill %||% 0
  att$chill <- NULL

  # Defense setup
  if (def_move == "Rest") {
    def$stamina <- min(def$max_stamina, def$stamina + 20)
    dtxt <- sprintf("%s rests on D", def$name)
    dmod <- 0.05
  } else if (def$stamina < dcost) {
    dtxt <- sprintf("%s is too tired to %s", def$name, if (!is.null(sp)) sp$name else tolower(def_move))
    dmod <- 0.05
    def_move <- "Tired"
    sp <- NULL; out$spec <- NULL
  } else {
    def$stamina <- def$stamina - dcost
    dtxt <- if (!is.null(sp)) sprintf("%s uses %s", def$name, toupper(sp$name)) else
            switch(def_move,
                   Contest = sprintf("%s contests", def$name),
                   Block   = sprintf("%s goes for the block", def$name),
                   Steal   = sprintf("%s goes for the steal", def$name))
    dmod <- if (!is.null(sp$dmod)) ds_call("ds_def_mod", 0, sp, off_key, att) else
            switch(def_move,
                   Contest = if (off_key == "Drive") -0.04 else -0.10,   # a hand up barely slows a drive
                   Block   = if (off_key %in% names(block_mod)) block_mod[[off_key]] else 0,
                   Steal   = 0)
    if (!is.null(sp$chill)) att$chill <- sp$chill   # Cold Front lingers on their next shot
  }
  out$def_move <- def_move

  # Offense: resting
  if (off_move == "Rest") {
    att$stamina <- min(att$max_stamina, att$stamina + 30)
    msg <- sprintf("%s holds the ball and catches their breath (+30 stamina).", att$name)
    return(c(out, list(att = att, def = def, msg = msg)))
  }

  m <- if (is_sig) sig else if (!is.null(lm)) lm else moves[[off_move]]
  if (is.null(m)) { off_move <- "Jumper"; m <- moves$Jumper }   # unknown move: plays as a jumper
  move_name <- if (is_sig) toupper(sig$name) else off_move
  if (att$stamina < m$cost) {
    msg <- sprintf("%s is too tired for a %s! Turnover.", att$name, move_name)
    return(c(out, list(att = att, def = def, msg = msg)))
  }

  # Ankle Breaker: the defender's move doesn't matter
  if (is_sig && identical(sig$effect, "ankle")) {
    dmod <- 0
    dtxt <- paste(dtxt, "but gets their ankles broken")
  } else if (def_move == "Block" && is_sig && is.null(sp)) {
    dmod <- -0.15
  }

  # Steal attempt
  if (def_move == "Steal" && !(is_sig && identical(sig$effect, "ankle"))) {
    # Drives are easiest to pick off; catch-and-shoot jumpers are hardest
    steal_mult <- switch(if (is_sig) "Sig" else off_key, Drive = 1.3, Jumper = 0.6, Three = 0.6, 1)
    p_steal <- max(0.05, min(sp$steal_cap %||% 0.45,
                             (0.20 + (def$speed - att$speed) / 300 + wr_call("wr_steal_mod", 0, att, def)) *
                               steal_mult * (sp$steal_boost %||% 1)))
    if (runif(1) < p_steal) {
      att$stamina <- att$stamina - ceiling(m$cost / 2)
      out$stolen <- TRUE
      msg <- sprintf("%s... STOLEN! %s loses the ball. (%.0f%% steal)",
                     dtxt, att$name, p_steal * 100)
      return(c(out, list(att = att, def = def, msg = msg)))
    }
    dmod <- sp$gamble %||% 0.10
    dtxt <- paste(dtxt, "and gambles wrong")
  }

  # A learned move's edge or weakness against this defense
  if (!is.null(lm$vs[[def_move]])) dmod <- dmod + lm$vs[[def_move]]

  # The shot
  out$contact <- isTRUE(wr_call("wr_contact", FALSE, off_key, is_sig, sig))   # a drive or slam (weight_room.R)
  att$stamina <- att$stamina - m$cost
  # Strength on drives and slams (weight_room.R)
  power  <- wr_call("wr_shot_mod", 0, att, def, off_key, is_sig, sig)
  chance <- clamp(make_chance(att, def, m) + dmod - chill + power)
  made   <- runif(1) < chance
  out$made <- made

  if (made) {
    att$points <- att$points + m$pts
    result <- sprintf("BUCKET! +%d", m$pts)
    if (is_sig && identical(sig$effect, "drain")) {
      def$stamina <- max(0, def$stamina - 25)
      result <- paste(result, sprintf("%s is shook (-25 stamina)", def$name))
    }
  } else if (def_move == "Block") {
    result <- "BLOCKED!"
  } else {
    result <- "missed!"
  }
  msg <- sprintf("%s. %s uses %s... %s (%.0f%% shot)",
                 dtxt, att$name, move_name, result, chance * 100)
  if (chill > 0) msg <- paste(msg, sprintf("(Still cold from the Cold Front: -%.0f%%)", chill * 100))
  if (abs(power) >= 0.02) msg <- paste(msg, sprintf("(Strength %s: %+.0f%%)", if (power > 0) "edge" else "gap", power * 100))

  # Rebound on a miss
  if (!made && isTRUE(sp$no_oreb)) {
    msg <- paste(msg, sprintf("%s boxes out and grabs the board.", def$name))
  } else if (!made) {
    p_oreb <- oreb_chance(att, def)
    if (runif(1) < p_oreb) {
      out$oreb <- TRUE
      msg <- paste(msg, sprintf("OFFENSIVE REBOUND %s! (%.0f%%)", att$name, p_oreb * 100))
    } else {
      msg <- paste(msg, sprintf("%s grabs the board.", def$name))
    }
  }
  c(out, list(att = att, def = def, msg = msg))
}

# ============================================================
# ---- Rivals (a small Nemesis system) ------------------------
# A trainer who beats you (or almost loses to you) can start a rivalry.
# Your rival remembers your record and your favorite move, shows up in the
# tall grass, counters you, and gets stronger every time they win.
# ============================================================
RIVAL_ODDS   <- list(after_loss = 0.6, close_win = 0.35)
RIVAL_EVERY  <- 40                         # about 1 in 40 grass steps
RIVAL_TRAITS <- list(
  Clutch   = list(stat = "shooting",    amt = 4,  desc = "hits big shots (+4 shooting)"),
  Lockdown = list(stat = "defense",     amt = 4,  desc = "locks you up (+4 defense)"),
  Jets     = list(stat = "speed",       amt = 4,  desc = "too quick (+4 speed)"),
  Motor    = list(stat = "max_stamina", amt = 15, desc = "never gets tired (+15 stamina)")
)
COUNTER <- c(Jumper = "Contest", Three = "Contest", Drive = "Block")

fav_move <- function(p) {
  u <- unlist(p$moves_used %||% list())
  if (!length(u) || max(u) < 5) return(NULL)   # needs a few games of data first
  names(which.max(u))
}

new_rival <- function(name, kind, mood) {
  list(name = name, kind = kind, mood = mood, bonus = 1, wins = 0, losses = 0,
       streak = 0, traits = character(0), active = TRUE)
}

maybe_rival <- function(p, opponent, cpu, won) {
  if (is.null(opponent) || (!is.null(p$rival) && isTRUE(p$rival$active))) return(p)
  close <- won && p$stamina < 0.25 * p$max_stamina
  chance <- if (!won) RIVAL_ODDS$after_loss else if (close) RIVAL_ODDS$close_win else 0
  if (runif(1) >= chance) return(p)
  p$rival <- new_rival(opponent, kind_of(cpu), if (won) "salty" else "cocky")
  if (won) p$rival$losses <- 1 else p$rival$wins <- 1
  p
}

make_rival_cpu <- function(p) {
  r <- p$rival
  cpu <- make_cpu(p$level + r$bonus, kind = r$kind)
  for (t in r$traits) { tr <- RIVAL_TRAITS[[t]]; cpu[[tr$stat]] <- cpu[[tr$stat]] + tr$amt }
  cpu$stamina <- cpu$max_stamina
  cpu$counter <- fav_move(p)
  cpu
}

rival_trash <- function(p) {
  r <- p$rival; fav <- fav_move(p)
  rec <- sprintf("I'm %d-%d against you.", r$wins, r$losses)
  line <- switch(r$mood,
    cocky      = sample(c("Back for another L?", "You again? I already know how this goes.", "Hope you stretched."), 1),
    salty      = sample(c("That last one was luck. Not tonight.", "I've been in the gym since you beat me.", "Run it back. Right now."), 1),
    respectful = sample(c("Good to see you. Let's make it a classic.", "You've been getting better. So have I."), 1),
    "Let's go.")
  scout <- if (!is.null(fav)) sprintf(" Still leaning on that %s? I studied the tape.", fav) else ""
  sprintf("%s: \"%s %s%s\"", r$name, line, rec, scout)
}

# After a rival game. Returns list(p, lines, recruit)
rival_result <- function(p, cpu, won) {
  r <- p$rival; lines <- character(0); recruit <- FALSE
  if (won) {
    r$losses <- r$losses + 1; r$streak <- r$streak + 1
    r$bonus <- max(0, r$bonus - 1)
    r$mood <- if (r$streak >= 2) "respectful" else "salty"
    lines <- c(lines, sprintf("Rival %s drops to %d-%d against you. Streak: %d/3", r$name, r$wins, r$losses, r$streak))
    if (r$streak >= 3) {
      r$active <- FALSE; r$settled <- TRUE
      p$xp <- p$xp + 150; p$coins <- p$coins + 100
      lines <- c(lines, sprintf("RIVALRY SETTLED! %s: \"Alright... you got game. Respect.\" +150 XP, +100 coins", r$name))
      if (length(p$bench) + 1 < SQUAD_MAX && runif(1) < 0.5) {
        p$bench <- c(p$bench, list(to_recruit(cpu)))
        recruit <- TRUE
        lines <- c(lines, sprintf("%s's %s wants to run with you and joins your bench!", r$name, cpu$name))
      }
    }
  } else {
    r$wins <- r$wins + 1; r$streak <- 0; r$bonus <- r$bonus + 1; r$mood <- "cocky"
    left <- setdiff(names(RIVAL_TRAITS), r$traits)
    if (length(left)) {
      t <- sample(left, 1); r$traits <- c(r$traits, t)
      lines <- c(lines, sprintf("Rival %s levels up and learns %s: %s.", r$name, t, RIVAL_TRAITS[[t]]$desc))
    } else lines <- c(lines, sprintf("Rival %s levels up again.", r$name))
  }
  p$rival <- r
  list(p = p, lines = lines, recruit = recruit)
}

rival_card <- function(p) {
  r <- p$rival
  if (is.null(r)) return(div(class = "card", div(class = "who", "Rival file"),
    div(class = "stats", "No rival yet. Lose to a trainer, or barely beat one, and they might never forget it.")))
  fav <- fav_move(p)
  div(class = "card", style = "border-color:#e05d5d",
    div(class = "who", style = "color:#e05d5d", if (isTRUE(r$settled)) "Rival file - settled" else "Rival file"),
    h3(sprintf("%s (%s)", r$name, r$kind)),
    div(class = "stats", sprintf("Their record vs you: %d-%d | Mood: %s | Your win streak: %d/3", r$wins, r$losses, r$mood, r$streak)),
    div(class = "stats", sprintf("Level edge: +%d | Traits: %s", r$bonus,
        if (length(r$traits)) paste(sprintf("%s (%s)", r$traits, sapply(r$traits, function(t) RIVAL_TRAITS[[t]]$desc)), collapse = ", ") else "none yet")),
    div(class = "stats", sprintf("What they know about you: %s", if (is.null(fav)) "not much yet"
        else sprintf("you love the %s, so they'll %s it", fav, tolower(COUNTER[[fav]])))),
    if (!isTRUE(r$settled)) div(class = "stats", "They show up in the tall grass when you least expect it."))
}

# CPU offense: rest when tired, otherwise its best-value shot.
# "shooter" CPUs (Blacktop Gym) love the three ball.
# ============================================================
# ---- Smarter AI ---------------------------------------------
# Every opponent has a personality, reads the score, and watches
# what you keep doing this game. ctx (optional) is the game
# situation: list(my, opp, target, read) where read counts the
# choices the other side has made so far this game.
# ============================================================
PERSONAS <- list(
  Gunner  = list(desc = "lives behind the arc",           temp = 0.25, read = 0.5, three = 0.35, drive = 0,    rest = 25, steal = 0),
  Slasher = list(desc = "attacks the rim all game",       temp = 0.25, read = 0.5, three = 0,    drive = 0.35, rest = 25, steal = 0.05),
  Grinder = list(desc = "studies your habits",            temp = 0.12, read = 1.0, three = 0,    drive = 0,    rest = 35, steal = 0),
  Clutch  = list(desc = "saves the big stuff for crunch", temp = 0.15, read = 0.6, three = 0.05, drive = 0.05, rest = 25, steal = 0),
  Hothead = list(desc = "plays wild and gambles",         temp = 0.55, read = 0.2, three = 0.15, drive = 0.1,  rest = 15, steal = 0.25)
)
pick_persona <- function(style = NULL) {
  if (identical(style, "shooter")) return("Gunner")
  if (identical(style, "speed")) return("Slasher")
  sample(names(PERSONAS), 1, prob = c(0.2, 0.2, 0.25, 0.2, 0.15))
}
persona_of <- function(cr) PERSONAS[[cr$persona %||% "Grinder"]]
persona_line <- function(cr) {
  if (is.null(cr$persona)) return(NULL)
  sprintf("Scouting report: %s plays like a %s (%s).", cr$name, cr$persona, persona_of(cr)$desc)
}

# pick from a named score vector: low temp = nearly always the best, high temp = wild
soft_pick <- function(value, temp) {
  if (length(value) == 1) return(names(value))
  w <- exp((value - max(value)) / max(temp, 0.01))
  sample(names(value), 1, prob = w)
}
share <- function(read, keys) {
  tot <- sum(unlist(read %||% list()))
  if (tot < 3) return(0)
  sum(unlist(read[keys]), na.rm = TRUE) / tot
}

cpu_pick <- function(cpu, player, ctx = NULL) {
  ps    <- persona_of(cpu)
  my    <- ctx$my %||% cpu$points %||% 0
  opp   <- ctx$opp %||% player$points %||% 0
  tgt   <- ctx$target %||% 11
  need  <- tgt - my; their_need <- tgt - opp
  crunch <- min(need, their_need) <= 4
  think <- NULL

  if (cpu$stamina < ps$rest && !(crunch && cpu$stamina >= moves$Jumper$cost)) {
    out <- "Rest"; attr(out, "think") <- NULL; return(out)
  }
  options <- setdiff(names(moves), "Rest")
  affordable <- options[sapply(options, function(m) moves[[m]]$cost <= cpu$stamina)]
  if (!length(affordable)) return("Rest")
  chance <- sapply(affordable, function(m) clamp(make_chance(cpu, player, moves[[m]])))
  value  <- chance * sapply(affordable, function(m) moves[[m]]$pts)

  # personality
  if ("Three" %in% names(value)) value["Three"] <- value["Three"] + ps$three
  if ("Drive" %in% names(value)) value["Drive"] <- value["Drive"] + ps$drive
  if (identical(cpu$style, "shooter") && "Three" %in% names(value)) value["Three"] <- value["Three"] + 0.1
  if (identical(cpu$style, "speed") && "Drive" %in% names(value)) value["Drive"] <- value["Drive"] + 0.1

  # read the defense: what have you been doing on D this game?
  c_sh <- share(ctx$read, "Contest"); b_sh <- share(ctx$read, "Block"); s_sh <- share(ctx$read, "Steal")
  if (c_sh > 0.45 && "Drive" %in% names(value)) {
    value["Drive"] <- value["Drive"] + 0.45 * ps$read
    value[intersect(c("Jumper", "Three"), names(value))] <- value[intersect(c("Jumper", "Three"), names(value))] - 0.15 * ps$read
    if (ps$read >= 0.6) think <- sprintf("%s noticed you contest everything, so they're attacking the rim.", cpu$name)
  } else if ((b_sh + s_sh) > 0.5) {
    if ("Drive" %in% names(value)) value["Drive"] <- value["Drive"] - 0.4 * ps$read
    if ("Jumper" %in% names(value)) value["Jumper"] <- value["Jumper"] + 0.2 * ps$read
    if (ps$read >= 0.6) think <- sprintf("%s saw you jumping the drive, so they're pulling up instead.", cpu$name)
  }

  # the score: go for the win, or protect a lead
  if (crunch) {
    for (m in names(value)) if (moves[[m]]$pts >= need) value[m] <- value[m] + 0.4 * chance[m]
    if (my < opp && "Three" %in% names(value)) {
      value["Three"] <- value["Three"] + 0.35
      think <- sprintf("%s is down %d late and hunting a three!", cpu$name, opp - my)
    } else if (my > opp) {
      value <- value + 0.4 * chance[names(value)]
    }
  }

  # signature: most save it for crunch time; hotheads fire it right away
  if (sig_ready(cpu) && sig_moves[[kind_of(cpu)]]$cost <= cpu$stamina) {
    sm <- sig_moves[[kind_of(cpu)]]
    sv <- clamp(make_chance(cpu, player, sm)) * sm$pts
    if (identical(cpu$persona, "Hothead")) {
      value["Sig"] <- sv + 0.3
    } else if (crunch || their_need <= 6) {
      value["Sig"] <- sv + if (identical(cpu$persona, "Clutch")) 0.9 else 0.5
    }
  }
  out <- soft_pick(value, ps$temp)
  # only narrate a plan the pick actually follows
  if (!is.null(think)) {
    fits <- (grepl("attacking the rim", think) && out == "Drive") ||
            (grepl("pulling up", think) && out == "Jumper") ||
            (grepl("hunting a three", think) && out == "Three")
    if (!fits) think <- NULL
  }
  if (out == "Sig") think <- sprintf("%s was saving %s for this moment...", cpu$name, sig_moves[[kind_of(cpu)]]$name)
  attr(out, "think") <- think
  out
}

cpu_def_pick <- function(cpu, ctx = NULL) {
  ps <- persona_of(cpu)
  if (cpu$stamina < 20) return("Rest")
  if (!is.null(cpu$counter) && runif(1) < 0.55) {      # rivals play the scouting report
    pick <- COUNTER[[cpu$counter]]
    if (def_moves[[pick]]$cost <= cpu$stamina) return(pick)
  }
  # base mix, then lean toward the counter of what you've been doing this game
  w <- c(Contest = 0.5, Block = 0.3, Steal = 0.2)
  if (identical(cpu$style, "speed")) w <- c(Contest = 0.35, Block = 0.20, Steal = 0.45)
  w["Steal"] <- w["Steal"] + ps$steal
  think <- NULL
  j_sh <- share(ctx$read, c("Jumper", "Three", "Sig")); d_sh <- share(ctx$read, "Drive")
  if (j_sh > 0.55) {
    w["Contest"] <- w["Contest"] + 0.8 * ps$read
    if (ps$read >= 0.6 && runif(1) < 0.5) think <- sprintf("%s has seen enough jumpers and is closing out hard.", cpu$name)
  } else if (d_sh > 0.5) {
    w["Block"] <- w["Block"] + 0.6 * ps$read; w["Steal"] <- w["Steal"] + 0.2 * ps$read
    if (ps$read >= 0.6 && runif(1) < 0.5) think <- sprintf("%s is sitting on your drive.", cpu$name)
  }
  # late game: if a three would beat them, run you off the line
  my <- ctx$my %||% 0; opp <- ctx$opp %||% 0; tgt <- ctx$target %||% 11
  if (tgt - opp <= 3) w["Contest"] <- w["Contest"] + 0.5
  pick <- sample(names(w), 1, prob = pmax(w, 0.01))
  if (def_moves[[pick]]$cost > cpu$stamina) pick <- "Contest"
  attr(pick, "think") <- think
  pick
}


# ---- End of battle: training, XP, level-ups -----------------
finish_battle <- function(p, cpu, won) {
  lines <- character(0)

  for (s in c("shooting", "speed", "defense")) {
    while (p$train[[s]] >= train_need(p[[s]])) {
      p$train[[s]] <- p$train[[s]] - train_need(p[[s]])
      p[[s]] <- p[[s]] + 1
      lines <- c(lines, sprintf("Practice paid off: %s +1 (now %d)", s, p[[s]]))
    }
  }
  while (p$train$stamina >= train_need(p$max_stamina / 2)) {
    p$train$stamina <- p$train$stamina - train_need(p$max_stamina / 2)
    p$max_stamina <- p$max_stamina + 2
    lines <- c(lines, sprintf("Conditioning paid off: max stamina +2 (now %d)", p$max_stamina))
  }
  # Strength practice from the game (weight_room.R)
  w <- wr_call("wr_convert", NULL, p)
  if (!is.null(w)) { p <- w$cr; lines <- c(lines, w$lines) }

  gain <- if (won) 40 + 5 * cpu$level else 15 + 2 * cpu$level
  p$xp <- p$xp + gain
  if (won) p$wins <- p$wins + 1 else p$losses <- p$losses + 1
  lines <- c(lines, sprintf("+%d XP", gain))

  while (p$xp >= xp_needed(p$level)) {
    p$xp <- p$xp - xp_needed(p$level)
    p$level <- p$level + 1
    p$shooting <- p$shooting + 1
    p$speed    <- p$speed + 1
    p$defense  <- p$defense + 1
    p$max_stamina <- p$max_stamina + 3
    lines <- c(lines, sprintf("LEVEL UP! %s is now level %d. All stats +1, max stamina +3",
                              p$name, p$level))
  }
  list(player = p, lines = lines)
}

# Saving: on your own computer the save goes to a file in this folder.
# Online (shinyapps.io etc.) every player gets their own save, kept in their
# own browser, so phones and other players never overwrite each other.
IS_HOSTED <- identical(Sys.getenv("R_CONFIG_ACTIVE"), "shinyapps") || nzchar(Sys.getenv("SHINY_PORT"))

N_SLOTS <- 3
# Slot 1 keeps the original file name, so older saves land in slot 1
slot_file <- function(i) if (i == 1) SAVE_FILE else sprintf("court_legends_save_%d.rds", i)

cur_slot <- function() {
  session <- shiny::getDefaultReactiveDomain()
  if (is.null(session)) 1 else (session$userData$slot %||% 1)
}

save_game <- function(p, slot = cur_slot()) {
  if (is.null(p)) return(invisible())
  p$saved_at <- as.numeric(Sys.time())
  session <- shiny::getDefaultReactiveDomain()
  if (!is.null(session) && is.function(session$userData$where)) p$where <- session$userData$where()
  if (!IS_HOSTED) try(saveRDS(p, slot_file(slot)), silent = TRUE)
  if (!is.null(session)) {
    try(session$sendCustomMessage("cl_save", list(slot = slot, data = as.character(jsonlite::serializeJSON(p)))), silent = TRUE)
    if (is.function(session$userData$on_save)) session$userData$on_save(slot, p)
    if (is.function(session$userData$cloud_push)) session$userData$cloud_push(slot, p)
    try(session$sendCustomMessage("cl_saved", 1), silent = TRUE)
  }
  invisible(p)
}
load_slot_file <- function(i) {
  f <- slot_file(i)
  if (!file.exists(f)) return(NULL)
  upgrade_save(tryCatch(readRDS(f), error = function(e) NULL))
}
clear_slot <- function(slot = cur_slot()) {
  if (!IS_HOSTED && file.exists(slot_file(slot))) file.remove(slot_file(slot))
  session <- shiny::getDefaultReactiveDomain()
  if (!is.null(session)) try(session$sendCustomMessage("cl_save", list(slot = slot, data = "")), silent = TRUE)
}

# A save is plain game data: lists, numbers and text only. Anything else is refused.
safe_save <- function(x) {
  ok <- function(v) {
    if (is.list(v)) return(all(vapply(v, ok, logical(1))))
    is.null(v) || is.numeric(v) || is.character(v) || is.logical(v)
  }
  is.list(x) && ok(x) && is.character(x$name) && kind_of(x) %in% names(species) && is.numeric(x$level)
}
decode_save_json <- function(js) {
  p <- tryCatch(jsonlite::unserializeJSON(js), error = function(e) NULL)
  if (!safe_save(p)) return(NULL)
  upgrade_save(p)
}

# Save codes: the save, squeezed and turned into text you can copy to another device
export_code <- function(p, keep_time = FALSE) {
  if (!keep_time || is.null(p$saved_at)) p$saved_at <- as.numeric(Sys.time())
  raw <- memCompress(charToRaw(as.character(jsonlite::serializeJSON(p))), "gzip")
  paste0("CL1-", jsonlite::base64_enc(raw))
}
import_code <- function(code) {
  code <- gsub("[[:space:]]", "", code %||% "")
  if (!startsWith(code, "CL1-")) return(NULL)
  js <- tryCatch(rawToChar(memDecompress(jsonlite::base64_dec(substring(code, 5)), "gzip")),
                 error = function(e) NULL)
  if (is.null(js) || nchar(js) > 2e6) return(NULL)
  decode_save_json(js)
}

# ============================================================
# ---- Cloud sync (Google Sheets) -----------------------------
# Turns on when this folder has cl-cloud-url.txt holding the web app link
# from the Apps Script in your "Court Legends Saves" sheet (see CLOUD_SCRIPT.txt).
# Keep that link private and off GitHub. Each device picks the same sync code;
# saves go up to the sheet and the newest copy wins when the game opens.
# ============================================================
CLOUD_URL_FILE <- "cl-cloud-url.txt"
CLOUD_EVERY    <- 10   # seconds between uploads while you play

cloud_url <- function() {
  if (!file.exists(CLOUD_URL_FILE)) return(NULL)
  x <- trimws(readLines(CLOUD_URL_FILE, warn = FALSE)[1])
  if (grepl("^https://script\\.google\\.com/", x)) x else NULL
}
CLOUD_ON <- !is.null(cloud_url()) && requireNamespace("curl", quietly = TRUE)

valid_sync_code <- function(x) is.character(x) && length(x) == 1 && grepl("^[A-Za-z0-9_-]{4,40}$", x)

# One POST to the sheet's script; returns the parsed JSON reply
cloud_call <- function(body) {
  h <- curl::new_handle(followlocation = TRUE, timeout = 15)
  curl::handle_setheaders(h, "Content-Type" = "text/plain")
  curl::handle_setopt(h, postfields = as.character(jsonlite::toJSON(body, auto_unbox = TRUE, digits = NA)))
  r <- curl::curl_fetch_memory(cloud_url(), handle = h)
  if (r$status_code != 200) stop("cloud said ", r$status_code)
  jsonlite::fromJSON(rawToChar(r$content), simplifyVector = FALSE)
}

# All slots for one sync code, as list(slot -> list(saved_at, code))
cloud_read <- function(sync) {
  rows <- cloud_call(list(action = "read", sync = sync))
  out <- list()
  for (r in rows) out[[as.character(r$slot)]] <- list(saved_at = as.numeric(r$saved_at), code = r$data)
  out
}

cloud_write <- function(sync, slot, p) {
  if (is.null(p$saved_at)) p$saved_at <- as.numeric(Sys.time())
  res <- cloud_call(list(action = "write", sync = sync, slot = as.integer(slot),
                         saved_at = p$saved_at, data = export_code(p, keep_time = TRUE)))
  if (!isTRUE(res$ok)) stop("cloud write failed")
  invisible(TRUE)
}

# Newest copy of each slot wins. Returns list(slots, push = slots to upload)
merge_slots <- function(local, cloud) {
  push <- integer(0)
  for (i in seq_len(N_SLOTS)) {
    lp <- local[[i]]; cl <- cloud[[as.character(i)]]
    lt <- if (is.null(lp)) -Inf else (lp$saved_at %||% 0)
    ct <- if (is.null(cl)) -Inf else (cl$saved_at %||% 0)
    if (ct > lt + 0.5) {
      cp <- import_code(cl$code)
      if (!is.null(cp)) local[i] <- list(cp)
    } else if (lt > ct + 0.5) {
      push <- c(push, i)
    }
  }
  list(slots = local, push = push)
}

# ---- Gear shop ----------------------------------------------
SHOP <- list(
  shoes  = list(name = "Speed Shoes",     price = 120, stat = "speed",       amt = 3,
                desc = "+3 speed, for good"),
  sleeve = list(name = "Shooter Sleeve",  price = 120, stat = "shooting",    amt = 3,
                desc = "+3 shooting, for good"),
  gloves = list(name = "Lockdown Gloves", price = 120, stat = "defense",     amt = 3,
                desc = "+3 defense, for good"),
  band   = list(name = "Headband",        price = 100, stat = "max_stamina", amt = 8,
                desc = "+8 max stamina, for good"),
  drink  = list(name = "Gatorade",        price = 30,  stat = NA,            amt = 0,
                desc = "Use in a battle: +40 stamina (uses your possession)")
)

COIN_REWARD <- list(wild = 20, trainer = 50, leader = 200, loss = 5)

# ---- UI helpers ---------------------------------------------
bar <- function(frac, color, height = 14) {
  pct <- round(100 * max(0, min(1, frac)))
  div(class = "bar", style = sprintf("height:%dpx;", height),
      div(class = "fill", style = sprintf("width:%d%%; background:%s;", pct, color)))
}

# The most recent play, big and right above the buttons
last_play <- function(log) {
  if (!length(log)) return(NULL)
  div(class = "lastplay", log[1])
}

battle_card <- function(cr, label, target, show_items = FALSE, ball = FALSE) {
  div(class = paste("card bcard", if (ball) "has-ball", ev_call("evo_card_class", NULL, cr)),
      div(class = "who", label),
      h3(sprintf("%s  Lv %d", cr$name, cr$level), ev_call("evo_badge", NULL, cr)),
      div(class = "stats",
          sprintf("SHT %d | SPD %d | DEF %d", cr$shooting, cr$speed, cr$defense),
          wr_call("wr_stat_text", NULL, cr),
          if (show_items && (cr$drinks %||% 0) > 0) sprintf("  |  Gatorades: %d", cr$drinks)),
      div(class = "row-label", "Points ", strong(sprintf("%d / %d", cr$points, target))),
      bar(cr$points / target, "#f28c28"),
      div(class = "row-label", "Stamina ", strong(sprintf("%d / %d", cr$stamina, cr$max_stamina))),
      bar(cr$stamina / cr$max_stamina, "#3fb950"))
}

stat_row <- function(label, value, practice, need) {
  div(class = "stat-row",
      div(class = "stat-top", span(label), strong(value)),
      bar(practice / need, "#7f77dd", height = 6),
      div(class = "stat-sub", sprintf("practice %d / %d to next +1", practice, need)))
}

hub_card <- function(p) {
  need <- xp_needed(p$level)
  gear_names <- if (length(p$gear)) paste(sapply(p$gear, function(g) SHOP[[g]]$name), collapse = ", ") else "none yet"
  div(class = paste("card", ev_call("evo_card_class", NULL, p)),
      div(class = "who", "Your creature"),
      h3(sprintf("%s  Lv %d", p$name, p$level), ev_call("evo_badge", NULL, p)),
      div(class = "stats", sprintf("OVR %d | Record %d-%d | %d coins | Gatorades: %d",
                                   ovr(p), p$wins, p$losses, p$coins, p$drinks)),
      div(class = "stats", sprintf("Badges: %s", if (length(p$badges)) paste(p$badges, collapse = ", ") else "none yet")),
      div(class = "stats", sprintf("Gear: %s", gear_names)),
      div(class = "row-label", "XP ", strong(sprintf("%d / %d", p$xp, need))),
      bar(p$xp / need, "#ffd166"),
      div(class = "sig-line",
          sprintf("Signature: %s - %s", sig_moves[[kind_of(p)]]$name, sig_moves[[kind_of(p)]]$desc),
          if (p$level < SIG_LEVEL) span(class = "locked", sprintf(" (unlocks at Lv %d)", SIG_LEVEL))
          else span(class = "unlocked", " (unlocked)")),
      stat_row("Shooting", p$shooting, p$train$shooting, train_need(p$shooting)),
      stat_row("Speed",    p$speed,    p$train$speed,    train_need(p$speed)),
      stat_row("Defense",  p$defense,  p$train$defense,  train_need(p$defense)),
      stat_row("Max stamina", p$max_stamina, p$train$stamina, train_need(p$max_stamina / 2)),
      wr_call("wr_hub_rows", NULL, p))
}

move_label <- function(m) {
  mv <- moves[[m]]
  if (m == "Rest") "Rest (+30 stamina)"
  else sprintf("%s (%d pts, -%d stamina)", m, mv$pts, mv$cost)
}

sig_button <- function(p) {
  s <- sig_moves[[kind_of(p)]]
  if (p$level < SIG_LEVEL) {
    btn <- actionButton("mv_Sig", sprintf("%s (unlocks at Lv %d)", s$name, SIG_LEVEL), class = "btn-sig")
    btn$attribs$disabled <- "disabled"
    btn
  } else {
    actionButton("mv_Sig", sprintf("%s (%d pts, -%d stamina, 1x per battle)",
                                   s$name, s$pts, s$cost), class = "btn-sig")
  }
}

css <- "
body { background: #14161c; color: #e8e8e8; font-family: 'Segoe UI', sans-serif; }
h2, h3 { margin-top: 4px; }
.card { background: #1f232b; border: 2px solid #f28c28; border-radius: 12px;
        padding: 14px 18px; margin-bottom: 14px; }
.who { color: #f28c28; font-weight: 700; text-transform: uppercase; font-size: 12px; }
.stats { color: #9aa4b2; font-size: 13px; margin-bottom: 6px; }
.row-label { margin-top: 6px; font-size: 14px; }
.bar { background: #2d333d; border-radius: 7px; overflow: hidden; margin-top: 3px; }
.fill { height: 100%; transition: width 0.4s; }
.stat-row { margin-top: 10px; }
.stat-top { display: flex; justify-content: space-between; font-size: 14px; }
.stat-sub { color: #9aa4b2; font-size: 11px; margin-top: 2px; }
.btn { margin: 4px 6px 4px 0; background: #f28c28; color: #14161c; border: none; font-weight: 700; }
.btn:hover { background: #ffa94d; color: #14161c; }
.btn-quiet { background: #2d333d; color: #e8e8e8; }
.btn-quiet:hover { background: #3a414d; color: #ffffff; }
.btn-def { background: #7f77dd; color: #ffffff; }
.btn-def:hover { background: #9d97ea; color: #ffffff; }
.btn-sig { background: #ffd166; color: #14161c; }
.btn-sig:hover { background: #ffe199; color: #14161c; }
.btn-drink { background: #3fb950; color: #0b2a12; }
.btn-drink:hover { background: #5fd36f; color: #0b2a12; }
.btn[disabled] { opacity: 0.4; cursor: not-allowed; }
.sig-line { margin-top: 10px; font-size: 13px; color: #ffd166; }
.sig-line .locked { color: #9aa4b2; } .sig-line .unlocked { color: #3fb950; }
.phase { font-size: 16px; font-weight: 700; margin: 4px 0 6px 0; }
.phase-off { color: #f28c28; } .phase-def { color: #9d97ea; }
.boss { color: #ff6b6b; font-weight: 800; font-size: 15px; margin-bottom: 6px; }
.log { background: #1f232b; border-radius: 10px; padding: 10px 14px; margin-top: 14px;
       max-height: 260px; overflow-y: auto; font-family: Consolas, monospace; font-size: 13px; }
.log div:first-child { color: #ffd166; font-weight: 700; }
.result { font-size: 26px; font-weight: 800; margin: 10px 0 4px 0; }
.win { color: #3fb950; } .lose { color: #ff6b6b; }
.summary div { font-size: 14px; margin: 2px 0; }
.summary .lvl { color: #ffd166; font-weight: 700; }
.summary .badge-line { color: #ff9f43; font-weight: 800; font-size: 16px; }
.modal-content { background: #1f232b; color: #e8e8e8; }
.town-status { color: #9aa4b2; font-size: 14px; margin-bottom: 8px; }
.town-status b { color: #f28c28; }
.dialog { max-width: 720px; background: #ffffff; color: #2c2c2a; border: 3px solid #2c2c2a;
          border-radius: 8px; padding: 12px 16px; margin-top: 10px; font-size: 15px; min-height: 64px; }
.dialog .btn { margin-top: 8px; }
.pad-wrap { margin-top: 10px; display: flex; gap: 18px; align-items: center; }
.pad-grid { display: grid; grid-template-columns: 44px 44px 44px; grid-template-rows: 40px 40px; gap: 4px; }
.pad { margin: 0; padding: 0; width: 44px; height: 40px; background: #2d333d; color: #e8e8e8; }
.pad:hover { background: #3a414d; color: #ffffff; }
.pad-a { width: 52px; height: 52px; border-radius: 26px; background: #e24b4a; color: #ffffff; }
.help { color: #9aa4b2; font-size: 12px; }
.shop-item { display: flex; justify-content: space-between; align-items: center;
             border-top: 1px solid #2d333d; padding: 10px 0; }
.shop-item .name { font-weight: 700; font-size: 15px; }
.shop-item .desc { color: #9aa4b2; font-size: 12px; }
.shop-item .price { color: #ffd166; font-weight: 700; margin-right: 10px; }
.coins { color: #ffd166; font-weight: 700; font-size: 16px; }
.lastplay { background: #2d333d; border-left: 4px solid #ffd166; border-radius: 6px; padding: 8px 10px;
            margin: 6px 0; font-size: 14px; color: #ffd166; font-weight: 700; }
.bcard.has-ball { border-color: #ffd166; box-shadow: 0 0 0 2px #ffd16655; }
.btn, .pad { touch-action: manipulation; -webkit-user-select: none; user-select: none; }
@media (max-width: 700px) {
  body { padding: 0 2px; }
  h2 { font-size: 22px; margin: 6px 0; }
  h3 { font-size: 18px; }
  .card { padding: 10px 12px; margin-bottom: 10px; }
  .town-status { font-size: 12px; }
  .dialog { font-size: 14px; padding: 10px 12px; min-height: 56px; }
  .pad-wrap { justify-content: center; gap: 34px; }
  .cards-row { display: flex; flex-wrap: wrap; margin: 0 -3px; }
  .cards-row > div { width: 50%; float: none; padding: 0 3px; }
  .bcard { padding: 7px 9px; margin-bottom: 6px; border-width: 2px; }
  .bcard h3 { font-size: 15px; margin: 2px 0; }
  .bcard .who, .bcard .stats, .bcard .row-label { font-size: 11px; }
  .bcard .bar { height: 8px !important; margin-bottom: 3px; }
  .lastplay { font-size: 13px; }
  .phase { font-size: 14px; }
  .pad-grid { grid-template-columns: 62px 62px 62px; grid-template-rows: 58px 58px; gap: 6px; }
  .pad { width: 62px; height: 58px; font-size: 20px; }
  .pad-a { width: 76px; height: 76px; border-radius: 38px; font-size: 22px; }
  .help { display: none; }
  .btn { padding: 10px 12px; font-size: 14px; white-space: normal; max-width: 100%; text-align: left; }
  .log { max-height: 180px; font-size: 12px; }
  .result { font-size: 22px; }
}
"

# ============================================================
# ---- The world: tile maps -----------------------------------
# Each letter is one tile.
#   .  ground (grass / sidewalk / stage)    #  path / street
#   T  tree          W  water         g  tall grass (wild creatures)
#   c  wood court    k  blacktop court    w  gym hardwood
#   f  fence         Z  gym wall      Q  bleachers
#   H/C/S/L/A/Y  building walls (home, Coach Center, shop, lab, apartments, gym)
#   h/p/s/l/y    building doors
#   E/U/B/R/O    exits to other areas
#   N  Rookie Rae    1-6, X  trainers    n, m  people to talk to
#   P  the Court Legends plaque (credits)
# ============================================================
TOWN <- c(
  "TTTTTTTTTTTTTTTTTTTT",
  "T.HHHH...##..CCCCC.T",
  "T.HHHH...##..CCCCC.T",
  "T.HhHH...##..CCpCC.T",
  "T##################T",
  "T.SSSS...##.cccccc.T",
  "T.SSSS...##.cccccc.T",
  "T.SsSS...##.ccNccc.T",
  "T......P.##.cccccc.T",
  "T.LLLLL..##........T",
  "T.LLLLL..##..TTTTT.T",
  "T.LLlLL..##..TTTTT.T",
  "T........##........T",
  "TTTTTTTTTEETTTTTTTTT"
)
ROUTE1 <- c(
  "TTTTTTTTTUUTTTTTTTTT",
  "Tgggggg..##......TTT",
  "Tgggggg..##......T.T",
  "T........#######...T",
  "T........#######...T",
  "TWWW.....gggg.##..2T",
  "TWWW.....gggg.##...T",
  "TWWW.....gggg.##...T",
  "T....###########...T",
  "T....###########...T",
  "T1...##.ggggggg....T",
  "T....##.ggggggg....T",
  "T....##.ggggggg..TTT",
  "T....######.....gggT",
  "TT...######.....gggT",
  "TTT......##.....gggT",
  "TTTTTTTTTBBTTTTTTTTT"
)
CITY <- c(
  "TTTTTTTTTUUTTTTTTTTT",
  "T.CCCCC..##..ffffffT",
  "T.CCCCC..##..fkkkkfT",
  "T.CCpCC..##..fk3kkfT",
  "T........##..fkkk4fT",
  "T.AAA..n.##..fkkkkfT",
  "T.AAA....##..ff.fffT",
  "T##################T",
  "T##################T",
  "T.SSSSS..##.YYYYYY.T",
  "T.SSSSS..##.YYYYYY.T",
  "T.SSsSS..##.YYYYYY.T",
  "T........##.YYyYYY.T",
  "T.TT..m..##........T",
  "T........##....D...T",
  "TTTTTTTTTRRTTTTTTTTT"
)
GYM <- c(
  "ZZZZZZZZZZZZZZZZZZZZ",
  "ZQQQQQQQ.X..QQQQQQQZ",
  "ZQQQQQQQ....QQQQQQQZ",
  "ZwwwwwwwwwwwwwwwwwwZ",
  "Zwww6wwwwwwwwwwwwwwZ",
  "ZwwwwwwwwwwwwwwwwwwZ",
  "ZwwwwwwwwwwwwwwwwwwZ",
  "Zwwwwwwwwwwwwww5wwwZ",
  "ZwwwwwwwwwwwwwwwwwwZ",
  "ZwwwwwwwwwwwwwwwwwwZ",
  "ZQQQQQQwwwwwwQQQQQQZ",
  "ZQQQQQQwwwwwwQQQQQQZ",
  "ZZZZZZZZZOOZZZZZZZZZ"
)
ROUTE2 <- c(
  "TTTTTTTTTUUTTTTTTTTT",
  "T........##....gggTT",
  "Tggg.....##....gggTT",
  "Tggg.....########..T",
  "Tggg.....########..T",
  "TWWWWWWWWWWWWWW==WWT",
  "TWWWWWWWWWWWWWW==WWT",
  "T.....gggg..8..##..T",
  "T.....gggg.....##..T",
  "T.....##########...T",
  "T.....##########...T",
  "T7....##..ggggggg..T",
  "T.....##..ggggggg..T",
  "Tggg..######.......T",
  "Tggg.....##........T",
  "TTTTTTTTTBBTTTTTTTTT"
)
RIVERSIDE <- c(
  "TTTTTTTTTUUTTTTTTTTT",
  "T.CCCCC..##..SSSSS.T",
  "T.CCCCC..##..SSSSS.T",
  "T.CCpCC..##..SSsSS.T",
  "T##################T",
  "T........##.......oT",
  "WWWWWWWWW==WWWWWWWWW",
  "WWWWWWWWW==WWWWWWWWW",
  "T........##........T",
  "T.VVVVVV.##..q.....T",
  "T.VVVVVV.##........T",
  "T.VVVVVV.##........T",
  "T.VVvVVV.##........T",
  "T........##........T",
  "TTTTTTTTTRRTTTTTTTTT"
)
GYM2 <- c(
  "ZZZZZZZZZZZZZZZZZZZZ",
  "ZQQQQQQQ.K..QQQQQQQZ",
  "ZQQQQQQQ....QQQQQQQZ",
  "ZwwwwwwwwwwwwwwwwwwZ",
  "ZwwwwwwwwwwwwwwwwJwZ",
  "ZwwwwwwwwwwwwwwwwwwZ",
  "ZwwwwwwwwwwwwwwwwwwZ",
  "Zw9wwwwwwwwwwwwwwwwZ",
  "ZwwwwwwwwwwwwwwwwwwZ",
  "ZwwwwwwwwwwwwwwwwwwZ",
  "ZQQQQQQwwwwwwQQQQQQZ",
  "ZQQQQQQwwwwwwQQQQQQZ",
  "ZZZZZZZZZOOZZZZZZZZZ"
)
to_matrix <- function(rows) do.call(rbind, strsplit(rows, ""))

MAPS <- list(
  town = list(m = to_matrix(TOWN), name = "Rookie Town",
              ground = "#7cc46a", path = "#e8d6a0", exit = "#c9b27a",
              courts = list(list(chars = c("c", "N"), line = "#ffffff", rim = "#e24b4a")),
              signs  = list(E = "Route 1"),
              exits  = list(E = list(to = "route1", row = 2, need = TRUE,
                                     msg = "Route 1. Watch out for wild creatures in the tall grass!"))),
  route1 = list(m = to_matrix(ROUTE1), name = "Route 1",
                ground = "#7cc46a", path = "#e8d6a0", exit = "#c9b27a",
                courts = list(),
                signs  = list(U = "Rookie Town", B = "Blacktop City"),
                exits  = list(U = list(to = "town", row = 13),
                              B = list(to = "city", row = 2,
                                       msg = "Welcome to Blacktop City! Gym leader Splash only respects shooters. Train up at The Cage before you step in."))),
  city = list(m = to_matrix(CITY), name = "Blacktop City",
              ground = "#c4c0b6", path = "#4a4a4f", exit = "#4a4a4f",
              courts = list(list(chars = c("k", "3", "4"), line = "#ffffff", rim = "#f28c28")),
              signs  = list(U = "Route 1", R = "Route 2"),
              exits  = list(U = list(to = "route1", row = 16),
                            R = list(to = "route2", row = 2,
                                     msg = "Route 2. The river runs through here. Cross the bridge and keep heading south to Riverside."),
                            y = list(to = "gym", row = 12, col = 10,
                                     msg = "Blacktop Gym. Splash waits at the far end. Beat both gym trainers first!"))),
  gym = list(m = to_matrix(GYM), name = "Blacktop Gym",
             ground = "#b07a45", path = "#c98b4f", exit = "#7a3e08",
             courts = list(list(box = c(4, 10, 2, 19), line = "#ffffff", rim = "#f28c28")),
             signs  = list(O = "Exit"),
             exits  = list(O = list(to = "city", row = 14, col = 15))),
  route2 = list(m = to_matrix(ROUTE2), name = "Route 2", wild_bonus = 1,
                ground = "#7cc46a", path = "#e8d6a0", exit = "#c9b27a",
                courts = list(),
                signs  = list(U = "Blacktop City", B = "Riverside"),
                exits  = list(U = list(to = "city", row = 15),
                              B = list(to = "riverside", row = 2,
                                       msg = "Welcome to Riverside! Gym leader Blur is the fastest hooper around. Block the drives!"))),
  riverside = list(m = to_matrix(RIVERSIDE), name = "Riverside",
                   ground = "#8fd07c", path = "#e8d6a0", exit = "#c9b27a",
                   courts = list(),
                   signs  = list(U = "Route 2", R = "Route 3"),
                   exits  = list(U = list(to = "route2", row = 15),
                                 R = list(blocked = "Route 3 is still under construction. More coming after the break!"),
                                 v = list(to = "gym2", row = 12, col = 10, need_badge = "Shooting Badge",
                                          msg = "Riverside Gym. Blur waits at the far end. Beat both gym trainers first!"))),
  gym2 = list(m = to_matrix(GYM2), name = "Riverside Gym",
              ground = "#2b4a7a", path = "#3d6fb6", exit = "#1d3557", floor = "#3d6fb6",
              courts = list(list(box = c(4, 10, 2, 19), line = "#ffffff", rim = "#ffd166")),
              signs  = list(O = "Exit"),
              exits  = list(O = list(to = "riverside", row = 14, col = 5)))
)
START_POS <- c(5, 4)
WALKABLE  <- c(".", "#", "c", "k", "w", "g", "=", "E", "U", "B", "R", "O", "h", "p", "s", "l", "y", "v")
TS        <- 28   # tile size in pixels

buildings <- list(
  H = list(door = "h", roof = "#c0503a", label = "Home"),
  C = list(door = "p", roof = "#d4537e", label = "Coach Center"),
  S = list(door = "s", roof = "#378add", label = "Gear shop"),
  L = list(door = "l", roof = "#f28c28", label = "Coach lab"),
  A = list(door = NULL, roof = "#6e6e74", label = NULL, wall = "#d9d4c8", windows = TRUE),
  Y = list(door = "y", roof = "#f28c28", label = "Blacktop Gym"),
  V = list(door = "v", roof = "#1d9e75", label = "Riverside Gym")
)
DOORS <- unlist(lapply(buildings, `[[`, "door"))

# Trainers. dir = where they look; walk into their line of sight and they call you out.
TRAINERS <- list(
  "1" = list(name = "Hooper Hank", jersey = "#3fb950", bg = "#7cc46a", dir = c(0, 1), bonus = 1,
             intro = "Hey! You look like you can hoop. Let's run it!",
             win = "Good game! Blacktop City is just down the road.",
             lose = "Too easy! Train in the tall grass and come back."),
  "2" = list(name = "Baller Bree", jersey = "#378add", bg = "#7cc46a", dir = c(0, -1), bonus = 1,
             intro = "You can't walk past my court without a game!",
             win = "Okay okay, you've got game.",
             lose = "Come back when you've got a jumper."),
  "3" = list(name = "Streetball Sly", jersey = "#ffd166", bg = "#2e2e33", dir = c(1, 0), bonus = 1,
             intro = "Welcome to The Cage. Winners stay, losers walk. Let's go!",
             win = "Respect. You can hoop in The Cage anytime.",
             lose = "Winners stay! Go run it back."),
  "4" = list(name = "Handles Hana", jersey = "#d4537e", bg = "#2e2e33", dir = c(0, -1), bonus = 1,
             kind = "Swishtail",
             intro = "My handle's too tight for you. Try me!",
             win = "Dang, you stayed in front of me. Splash is gonna test you though.",
             lose = "Ankles broken! Work on that defense."),
  "5" = list(name = "Swish Sam", jersey = "#f28c28", bg = "#c98b4f", dir = c(0, -1), bonus = 1,
             kind = "Blazehoop", style = "shooter",
             intro = "Blacktop Gym trainer! We live behind the arc. Can you guard a shooter?",
             win = "Nice contests. Splash shoots even better than me.",
             lose = "Splash! Contest the three next time."),
  "6" = list(name = "Range Rita", jersey = "#f28c28", bg = "#c98b4f", dir = c(0, 1), bonus = 1,
             kind = "Swishtail", style = "shooter",
             intro = "Every shot I take is a three. Stop me if you can!",
             win = "You earned your shot at Splash. Good luck.",
             lose = "Too much range! Crash the boards when I miss."),
  "X" = list(name = "Gym Leader Splash", jersey = "#2c2c2a", bg = "#b07a45", dir = NULL, bonus = 2,
             kind = "Blazehoop", style = "shooter", boost = 16, leader = TRUE,
             requires = c("5", "6"), badge = "Shooting Badge", target = 15,
             not_ready = "Splash: Nah, coach. Beat both of my gym trainers first, then we talk.",
             after = "Splash: That badge looks good on you. Riverside is next, south past Route 2.",
             intro = "Splash: So you're the rookie everybody's talking about. I don't miss. First to 15, let's see what you've got!",
             win = "Splash: ...You've got the touch, coach. Take the Shooting Badge. Riverside's leader plays way faster than me.",
             lose = "Splash: Splash! That's what happens when you leave me open. Come back when you can guard."),
  "7" = list(name = "Speedy Steph", jersey = "#ffd166", bg = "#7cc46a", dir = c(0, 1), bonus = 1,
             kind = "Swishtail",
             intro = "Race you to 11! Nobody on Route 2 is faster than me.",
             win = "Whoa, you kept up. Riverside's gym is all about speed.",
             lose = "Too slow! Try blocking my drives."),
  "8" = list(name = "Fisherman Finn", jersey = "#7f77dd", bg = "#7cc46a", dir = c(0, 1), bonus = 1,
             kind = "Dunkadon",
             intro = "I was fishing, but I'll take a game. Big man in the paint!",
             win = "Hooked and reeled in. Good game.",
             lose = "Couldn't get past the big man, huh? Crash the boards."),
  "9" = list(name = "Quick Quinn", jersey = "#ffffff", bg = "#3d6fb6", dir = c(0, 1), bonus = 1,
             kind = "Swishtail", style = "speed",
             intro = "Riverside Gym trainer! We drive, we steal, we run. Keep up!",
             win = "You blocked me out. Blur is even faster though.",
             lose = "Blew right by you! Block the drive next time."),
  "J" = list(name = "Jet Jada", jersey = "#ffffff", bg = "#3d6fb6", dir = c(0, -1), bonus = 2,
             kind = "Swishtail", style = "speed",
             intro = "Hands up or I'm taking that ball. Let's go!",
             win = "Okay, you protected the rock. Go see Blur.",
             lose = "Pick-pocketed! Don't get greedy with the ball."),
  "K" = list(name = "Gym Leader Blur", jersey = "#2c2c2a", bg = "#2b4a7a", dir = NULL, bonus = 2,
             kind = "Swishtail", style = "speed", boost = 8, boost_stat = "speed", leader = TRUE,
             requires = c("9", "J"), badge = "Speed Badge", badge_stat = "speed", target = 15,
             not_ready = "Blur: Slow down, rookie. Beat both of my gym trainers first.",
             after = "Blur: Still can't believe you kept up with me. Route 3 opens soon.",
             intro = "Blur: You took Splash's badge? Cute. Shooters stand still. I don't. First to 15, try to keep up!",
             win = "Blur: ...Nobody stays in front of me. Respect. Take the Speed Badge.",
             lose = "Blur: Blink and I'm gone! Block my drives, and watch that ball.")
)

BADGE_STAT <- list()
for (t in TRAINERS) if (!is.null(t$badge)) BADGE_STAT[[t$badge]] <- t$badge_stat %||% "shooting"

# People who just talk
NPCS <- list(
  n = list(name = "Old Head Otis", jersey = "#9aa4b2", bg = "#c4c0b6",
           text = "Old Head Otis: Here's a secret: beat a wild creature and it might join you if you ask. Back in my day we played D! Splash's team lives behind the arc. Contest everything and crash the boards when they miss."),
  m = list(name = "Kid Kev", jersey = "#3fb950", bg = "#c4c0b6",
           text = "Kid Kev: The Gear shop sells Gatorade. Clutch when you're gassed late in a game. And Speed Shoes are fire!"),
  D = list(name = "The Bash Brothers", jersey = "#e07a12", bg = "#c4c0b6", duo = TRUE,
           text = "The Bash Brothers: We only run twos. Come back when you've got a partner on your squad."),
  o = list(name = "Dock Dee", jersey = "#f28c28", bg = "#8fd07c",
           text = "Dock Dee: Welcome to Riverside! Blur won't even let you in the gym without a badge from Blacktop City."),
  q = list(name = "Coach Kim", jersey = "#d4537e", bg = "#8fd07c",
           text = "Coach Kim: Blur's team drives and gambles for steals. Block the drives, and don't waste stamina, you'll need it.")
)
PERSON_CHARS <- c("N", names(TRAINERS), names(NPCS))

tile_at <- function(pos, M) {
  if (pos[1] < 1 || pos[1] > nrow(M) || pos[2] < 1 || pos[2] > ncol(M)) return("T")
  M[pos[1], pos[2]]
}

# ---- Drawing a map as one SVG picture -----------------------
render_map <- function(mk, pos) {
  mp <- MAPS[[mk]]; M <- mp$m
  nr <- nrow(M); nc <- ncol(M)
  out <- sprintf('<svg viewBox="0 0 %d %d" width="100%%" style="max-width:720px;display:block;border-radius:8px" shape-rendering="crispEdges">',
                 nc * TS, nr * TS)
  rect <- function(i, j, col) sprintf('<rect x="%d" y="%d" width="%d" height="%d" fill="%s"/>',
                                      (j - 1) * TS, (i - 1) * TS, TS, TS, col)
  x0 <- function(j) (j - 1) * TS
  y0 <- function(i) (i - 1) * TS
  font <- 'font-family="Segoe UI, sans-serif" font-weight="700"'

  for (i in 1:nr) for (j in 1:nc) {
    ch <- M[i, j]
    piece <- if (ch == ".") rect(i, j, mp$ground)
    else if (ch == "#") rect(i, j, mp$path)
    else if (ch %in% c("E", "U", "B", "R", "O")) rect(i, j, mp$exit)
    else if (ch == "T") c(rect(i, j, mp$ground),
                          sprintf('<circle cx="%g" cy="%g" r="11" fill="#2f7d3a" shape-rendering="auto"/>',
                                  x0(j) + TS / 2, y0(i) + TS / 2))
    else if (ch == "W") rect(i, j, "#5aa9e6")
    else if (ch == "g") c(rect(i, j, "#4f9e44"),
                          sprintf('<path d="M%g %g l3 -10 l3 10 M%g %g l3 -9 l3 9" fill="none" stroke="#2f6e2a" stroke-width="1.6" shape-rendering="auto"/>',
                                  x0(j) + 5, y0(i) + 22, x0(j) + 15, y0(i) + 24))
    else if (ch == "c") rect(i, j, "#d9a066")
    else if (ch == "k") rect(i, j, "#2e2e33")
    else if (ch == "w") rect(i, j, mp$floor %||% "#c98b4f")
    else if (ch == "=") c(rect(i, j, "#a77b4f"),
                          sprintf('<path d="M%g %g H%g M%g %g H%g" stroke="#6b4a2b" stroke-width="2"/>',
                                  x0(j), y0(i) + 9, x0(j) + TS, x0(j), y0(i) + 19, x0(j) + TS))
    else if (ch == "Z") rect(i, j, "#4a2f1d")
    else if (ch == "Q") c(rect(i, j, "#8a8f96"),
                          sprintf('<line x1="%g" y1="%g" x2="%g" y2="%g" stroke="#6e737a" stroke-width="2"/>',
                                  x0(j), y0(i) + 14, x0(j) + TS, y0(i) + 14))
    else if (ch == "f") c(rect(i, j, mp$ground),
                          sprintf('<path d="M%g %g L%g %g M%g %g L%g %g" stroke="#8a8f96" stroke-width="1.5" shape-rendering="auto"/>',
                                  x0(j), y0(i), x0(j) + TS, y0(i) + TS, x0(j) + TS, y0(i), x0(j), y0(i) + TS))
    else if (ch == "N") rect(i, j, "#d9a066")
    else if (ch == "P") c(rect(i, j, mp$ground),
                          sprintf('<rect x="%g" y="%g" width="4" height="12" fill="#6b4a2b"/>', x0(j) + TS / 2 - 2, y0(i) + TS - 13),
                          sprintf('<rect x="%g" y="%g" width="%g" height="%g" rx="2" fill="#c9a227" stroke="#6b4a2b" stroke-width="2"/>',
                                  x0(j) + 3, y0(i) + 4, TS - 6, TS - 16),
                          sprintf('<path d="M%g %g H%g M%g %g H%g" stroke="#6b4a2b" stroke-width="1.5"/>',
                                  x0(j) + 8, y0(i) + 9, x0(j) + TS - 8, x0(j) + 8, y0(i) + 13, x0(j) + TS - 8))
    else if (ch %in% names(TRAINERS)) rect(i, j, TRAINERS[[ch]]$bg)
    else if (ch %in% names(NPCS)) rect(i, j, NPCS[[ch]]$bg)
    else if (ch %in% DOORS) {
      b <- buildings[[names(DOORS)[DOORS == ch][1]]]
      c(rect(i, j, b$wall %||% "#f2e6d0"),
        sprintf('<rect x="%g" y="%g" width="%g" height="%g" fill="#6b4a2b"/>',
                x0(j) + 7, y0(i) + 6, TS - 14, TS - 6))
    }
    else if (ch %in% names(buildings)) {
      b <- buildings[[ch]]
      top <- i == 1 || !(M[i - 1, j] %in% c(ch, b$door))
      if (top) rect(i, j, b$roof)
      else c(rect(i, j, b$wall %||% "#f2e6d0"),
             if (isTRUE(b$windows)) sprintf('<rect x="%g" y="%g" width="10" height="8" fill="#7fb3e0"/>',
                                            x0(j) + 9, y0(i) + 8))
    }
    else rect(i, j, mp$ground)
    out <- c(out, piece)
  }

  # Building name signs
  for (b in names(buildings)) {
    if (is.null(buildings[[b]]$label)) next
    idx <- which(M == b | M == (buildings[[b]]$door %||% "~"), arr.ind = TRUE)
    if (!nrow(idx)) next
    minr <- min(idx[, 1]); minc <- min(idx[, 2]); maxc <- max(idx[, 2])
    out <- c(out, sprintf('<text x="%g" y="%g" text-anchor="middle" dominant-baseline="central" font-size="11" %s fill="#3a2a1a">%s</text>',
                          (minc - 1 + maxc) / 2 * TS, (minr + 0.5) * TS, font, buildings[[b]]$label))
  }

  # Courts: outline, half-court line, center circle, rims
  for (ct in mp$courts) {
    if (!is.null(ct$box)) {
      r0 <- ct$box[1]; r1 <- ct$box[2]; c0 <- ct$box[3]; c1 <- ct$box[4]
    } else {
      idx <- which(matrix(M %in% ct$chars, nrow = nr), arr.ind = TRUE)
      if (!nrow(idx)) next
      r0 <- min(idx[, 1]); r1 <- max(idx[, 1]); c0 <- min(idx[, 2]); c1 <- max(idx[, 2])
    }
    xa <- (c0 - 1) * TS + 4; xb <- c1 * TS - 4
    ya <- (r0 - 1) * TS + 4; yb <- r1 * TS - 4
    xm <- (xa + xb) / 2; ym <- (ya + yb) / 2
    out <- c(out,
      sprintf('<g fill="none" stroke="%s" stroke-width="2" shape-rendering="auto"><rect x="%g" y="%g" width="%g" height="%g"/><line x1="%g" y1="%g" x2="%g" y2="%g"/><circle cx="%g" cy="%g" r="12"/></g>',
              ct$line, xa, ya, xb - xa, yb - ya, xm, ya, xm, yb, xm, ym),
      sprintf('<circle cx="%g" cy="%g" r="5" fill="none" stroke="%s" stroke-width="2.5" shape-rendering="auto"/>', xa + 9, ym, ct$rim),
      sprintf('<circle cx="%g" cy="%g" r="5" fill="none" stroke="%s" stroke-width="2.5" shape-rendering="auto"/>', xb - 9, ym, ct$rim))
  }

  # Exit signs
  for (s in names(mp$signs)) {
    idx <- which(M == s, arr.ind = TRUE)
    if (!nrow(idx)) next
    txt_col <- if (mk %in% c("city", "gym", "gym2")) "#f2e6d0" else "#3a2a1a"
    out <- c(out, sprintf('<text x="%g" y="%g" text-anchor="middle" dominant-baseline="central" font-size="10" %s fill="%s">%s</text>',
                          (min(idx[, 2]) - 1 + max(idx[, 2])) / 2 * TS, (idx[1, 1] - 0.5) * TS, font, txt_col, mp$signs[[s]]))
  }

  # People: a head and a jersey
  person <- function(i, j, jersey) {
    cx <- (j - 0.5) * TS; cy <- (i - 0.5) * TS
    sprintf('<g shape-rendering="auto"><circle cx="%g" cy="%g" r="6" fill="#5b3a29"/><rect x="%g" y="%g" width="14" height="13" rx="3" fill="%s"/></g>',
            cx, cy - 6, cx - 7, cy, jersey)
  }
  for (ch in PERSON_CHARS) {
    idx <- which(M == ch, arr.ind = TRUE)
    if (!nrow(idx)) next
    jersey <- if (ch == "N") "#7f77dd" else if (ch %in% names(TRAINERS)) TRAINERS[[ch]]$jersey else NPCS[[ch]]$jersey
    out <- c(out, person(idx[1, 1], idx[1, 2], jersey))
    if (identical(TRAINERS[[ch]]$leader, TRUE)) {   # a little crown for the gym leader
      cx <- (idx[1, 2] - 0.5) * TS; cy <- (idx[1, 1] - 0.5) * TS
      out <- c(out, sprintf('<path d="M%g %g l3 -5 l3 4 l3 -4 l3 5 z" fill="#ffd166" shape-rendering="auto"/>',
                            cx - 6, cy - 12))
    }
  }
  out <- c(out, person(pos[1], pos[2], "#e24b4a"))

  paste(c(out, "</svg>"), collapse = "")
}

# Arrow keys / WASD move, Space or Enter talks
key_js <- "
document.addEventListener('keydown', function(e) {
  var map = {ArrowUp:'up', ArrowDown:'down', ArrowLeft:'left', ArrowRight:'right',
             w:'up', s:'down', a:'left', d:'right', W:'up', S:'down', A:'left', D:'right',
             ' ':'a', Enter:'a'};
  var k = map[e.key];
  if (!k) return;
  e.preventDefault();
  Shiny.setInputValue('key', k, {priority: 'event'});
});
"
# Browser save + touch controls (hold a direction to keep walking)
mobile_js <- "
function clKey(i) { return i == 1 ? 'court_legends_save' : 'court_legends_save_' + i; }
$(document).on('shiny:connected', function() {
  var out = {};
  for (var i = 1; i <= 3; i++) { try { out['s' + i] = localStorage.getItem(clKey(i)) || ''; } catch (e) { out['s' + i] = ''; } }
  out.tz = new Date().getTimezoneOffset();
  try { out.sync = localStorage.getItem('court_legends_sync') || ''; } catch (e) { out.sync = ''; }
  Shiny.setInputValue('ls_saves', out, {priority: 'event'});
});
Shiny.addCustomMessageHandler('cl_save', function(m) {
  try { if (m.data) localStorage.setItem(clKey(m.slot), m.data); else localStorage.removeItem(clKey(m.slot)); } catch (e) {}
});
Shiny.addCustomMessageHandler('cl_saved', function(m) {
  var el = document.getElementById('cl-saved');
  if (!el) { el = document.createElement('div'); el.id = 'cl-saved'; el.innerText = '\u2713 Saved';
    el.style.cssText = 'position:fixed;top:10px;right:12px;background:#3fb950;color:#0b2a12;font-weight:700;padding:4px 10px;border-radius:12px;font-size:13px;opacity:0;transition:opacity .3s;z-index:9999;pointer-events:none;';
    document.body.appendChild(el); }
  el.style.opacity = 1; clearTimeout(el._t); el._t = setTimeout(function() { el.style.opacity = 0; }, 1200);
});
Shiny.addCustomMessageHandler('cl_sync', function(code) {
  try { if (code) localStorage.setItem('court_legends_sync', code); else localStorage.removeItem('court_legends_sync'); } catch (e) {}
});
function clCopy(id) {
  var el = document.getElementById(id); if (!el) return;
  el.select();
  try { navigator.clipboard.writeText(el.value); } catch (e) { document.execCommand('copy'); }
  var b = document.getElementById(id + '_btn'); if (b) b.innerText = 'Copied!';
}
var clHold = null;
function clSend(k) { Shiny.setInputValue('key', k, {priority: 'event'}); }
$(document).on('pointerdown', '.pad[data-k]', function(e) {
  e.preventDefault();
  var k = $(this).data('k'); clSend(k);
  clearInterval(clHold);
  if (k !== 'a') clHold = setInterval(function() { clSend(k); }, 170);
});
$(document).on('pointerup pointerleave pointercancel', '.pad[data-k]', function() { clearInterval(clHold); });
"
pad_btn <- function(k, label) {
  tags$button(class = "btn pad", `data-k` = k, label)
}

# ---- UI -----------------------------------------------------
ui <- fluidPage(
  tags$head(tags$style(HTML(css)), tags$script(HTML(key_js)), tags$script(HTML(mobile_js)),
            tags$meta(name = "apple-mobile-web-app-capable", content = "yes"),
            tags$meta(name = "mobile-web-app-capable", content = "yes"),
            tags$meta(name = "apple-mobile-web-app-title", content = "Court Legends"),
            tags$meta(name = "apple-mobile-web-app-status-bar-style", content = "black"),
            tags$meta(name = "theme-color", content = "#14161c"),
            tags$title("Court Legends")),
  titlePanel("Court Legends"),
  uiOutput("screen")
)

# ---- Server -------------------------------------------------
# ============================================================
# ---- Credits screen -------------------------------------------
# ============================================================
CL_VERSION <- "1.16"
CREDITS <- list(
  list(head = "Created by",
       lines = c("Qumonie \"Q\" Knox",
                 "Game design, world, creatures, playtesting")),
  list(head = "Coding partner",
       lines = c("Claude, by Anthropic")),
  list(head = "Starring",
       lines = c("Blazehoop", "Dunkadon", "Swishtail",
                 "Rimrattler", "Glasshog", "Zoomander")),
  list(head = "Gym leaders",
       lines = c("Splash  -  Blacktop Gym", "Blur  -  Riverside Gym")),
  list(head = "Also featuring",
       lines = c("Professor Hoops", "Rookie Rae",
                 "Every streetballer from Rookie Town to Riverside")),
  list(head = "Pixel art",
       lines = c("Game Boy battle sprites", "Art made with AI help")),
  list(head = "Built with",
       lines = "PACKAGES"),   # filled in from the packages this copy of the game uses
  list(head = "Hosting and saves",
       lines = c("shinyapps.io by Posit", "Cloud saves on Google Sheets")),
  list(head = "Special thanks",
       lines = c("Everyone who played it on the bus", "And you, for playing"))
)

# Packages credited if this copy of the game has them installed
CREDIT_PACKAGES <- list(
  list(pkg = "shiny",    who = "Posit"),
  list(pkg = "jsonlite", who = "Jeroen Ooms"),
  list(pkg = "curl",     who = "Jeroen Ooms")
)

credit_package_lines <- function() {
  out <- sprintf("R %s.%s  -  R Core Team", R.version$major, R.version$minor)
  for (p in CREDIT_PACKAGES) {
    if (nzchar(system.file(package = p$pkg))) {
      out <- c(out, sprintf("%s %s  -  %s", p$pkg,
                            as.character(utils::packageVersion(p$pkg)), p$who))
    }
  }
  out
}

credits_css <- "
.modal-content:has(#cl_roll) { background: #14161c; color: #e8e8e8; border: 2px solid #f28c28; border-radius: 12px; }
.modal-content:has(#cl_roll) .modal-footer { border-top: 1px solid #2d333d; }
.cl-roll { position: relative; height: 420px; overflow: hidden; cursor: pointer;
           text-align: center; font-family: 'Segoe UI', sans-serif;
           -webkit-mask-image: linear-gradient(transparent, #000 12%, #000 88%, transparent);
                   mask-image: linear-gradient(transparent, #000 12%, #000 88%, transparent); }
.cl-roll-inner { position: absolute; left: 0; right: 0; top: 0;
                 animation: cl-roll-up 38s linear infinite; }
.cl-roll.cl-still { overflow-y: auto; -webkit-mask-image: none; mask-image: none; }
.cl-roll.cl-still .cl-roll-inner { position: static; animation: none; padding: 10px 0; }
@keyframes cl-roll-up { from { transform: translateY(420px); } to { transform: translateY(-100%); } }
.cl-title { font-size: 34px; font-weight: 800; letter-spacing: 3px; color: #f28c28; margin-top: 10px; }
.cl-sub { color: #9aa4b2; font-size: 13px; margin-bottom: 26px; }
.cl-block { margin: 0 0 26px 0; }
.cl-head { color: #ffd166; font-size: 12px; font-weight: 700; text-transform: uppercase; letter-spacing: 2px; margin-bottom: 6px; }
.cl-line { color: #e8e8e8; font-size: 16px; line-height: 1.5; }
.cl-line:first-of-type { font-weight: 700; }
.cl-end { color: #f28c28; font-size: 22px; font-weight: 800; margin: 10px 0 40px 0; }
.cl-plaque { height: 440px; background: linear-gradient(160deg, #3a2a12, #22180a); border: 4px solid #c9a227;
             border-radius: 10px; box-shadow: inset 0 0 0 2px #6b4a2b, inset 0 0 24px #000a; padding: 6px 14px; }
.cl-plaque .cl-title { color: #e8c35a; text-shadow: 0 2px 0 #000; }
.cl-plaque .cl-head { color: #c9a227; }
.cl-plaque .cl-line { color: #f3e3b0; }
.cl-plaque .cl-end { color: #e8c35a; }
.cl-hint { color: #9aa4b2; font-size: 11px; text-align: center; margin-top: 6px; }
@media (max-width: 700px) {
  .cl-roll { height: 60vh; }
  .cl-title { font-size: 28px; }
  .cl-line { font-size: 15px; }
}
@media (prefers-reduced-motion: reduce) {
  .cl-roll { overflow-y: auto; -webkit-mask-image: none; mask-image: none; }
  .cl-roll-inner { position: static; animation: none; }
}
"

credits_ui <- function() {
  blocks <- lapply(CREDITS, function(b) {
    lines <- if (identical(b$lines, "PACKAGES")) credit_package_lines() else b$lines
    div(class = "cl-block",
        div(class = "cl-head", b$head),
        lapply(lines, function(l) div(class = "cl-line", l)))
  })
  version <- if (exists("CL_VERSION")) paste0("Version ", get("CL_VERSION")) else NULL
  tagList(
    tags$style(HTML(credits_css)),
    div(class = "cl-roll cl-still cl-plaque", id = "cl_roll",
        div(class = "cl-roll-inner",
            div(class = "cl-title", "COURT LEGENDS"),
            div(class = "cl-sub", "A retro basketball RPG built entirely in R",
                if (!is.null(version)) tags$br(), version),
            blocks,
            div(class = "cl-end", "Thanks for playing!"))),
    div(class = "cl-hint", "Scroll to read the whole plaque")
  )
}

credits_button <- function(label = "Credits") {
  actionButton("credits", label, class = "btn-quiet")
}

show_credits <- function() {
  showModal(modalDialog(credits_ui(), title = NULL, easyClose = TRUE,
                        footer = modalButton("Back to the game")))
}

credits_server <- function(input) {
  observeEvent(input$credits, show_credits())
}

# ============================================================
# Court Legends  -  Player Stats screen
#
# Built by Claude Duet (Dec 15), pasted into app.R by Claude.
# Original notes: drop this file next to app.R, then add three lines to app.R:
#   1. Near the top, after library(shiny):    source("stats.R")
#   2. In the UI, where the menu buttons are:   stats_button()
#      (for example next to "Quick battle" on the hub screen)
#   3. Inside server <- function(input, output, session) { ... },
#      after rv <- reactiveValues(...):         stats_server(input, output, function() rv$player)
#
# Tapping "Player Stats" opens a phone-friendly stats screen for your
# active creature: level and XP, record, coins, the four attributes
# (with how much each has grown since you started), badges, trainers
# beaten, gear, your squad, and your rivals if your save has them.
# It only reads your save. It never changes it.
# ============================================================


# Where to look up the game's own objects (species, SHOP, TRAINERS...).
# stats_server() points this at the game's server, so the lookups work
# however app.R was loaded (RStudio, shinyapps.io, or source()).
.st_env <- new.env()
st_get <- function(name, mode = "any", ifnotfound = NULL) {
  get0(name, envir = .st_env$where %||% environment(st_get), mode = mode, ifnotfound = ifnotfound)
}

# ---- Small helpers --------------------------------------------------------
# Each one uses the game's own function when this copy of the game has it,
# and a safe fallback when it doesn't, so a renamed helper never breaks the screen.

st_num <- function(x, default = 0) {
  if (is.null(x) || !length(x) || !is.numeric(x) || is.na(x[1])) default else x[1]
}

st_xp_needed <- function(level) {
  f <- st_get("xp_needed", mode = "function")
  if (is.null(f)) round(50 * level^1.5) else f(level)
}

st_train_need <- function(stat) {
  f <- st_get("train_need", mode = "function")
  if (is.null(f)) ceiling(10 * (stat / 50)^2) else f(stat)
}

st_ovr <- function(cr) {
  f <- st_get("ovr", mode = "function")
  if (is.null(f)) round(mean(c(st_num(cr$shooting), st_num(cr$speed), st_num(cr$defense))))
  else f(cr)
}

# Starting stats for a creature's species (NULL if unknown)
st_base <- function(name) {
  sp <- st_get("species")
  if (is.list(sp) && !is.null(name) && name %in% names(sp)) sp[[name]] else NULL
}

# What the coach's gear and badges add to the active creature
st_bonus <- function(p) {
  f <- st_get("coach_bonus", mode = "function")
  out <- tryCatch(if (is.null(f)) NULL else f(p), error = function(e) NULL)
  out %||% list(shooting = 0, speed = 0, defense = 0, max_stamina = 0)
}

st_gear_names <- function(p) {
  shop <- st_get("SHOP")
  g <- p$gear %||% character(0)
  if (!length(g)) return(character(0))
  vapply(g, function(x) {
    if (is.list(shop) && !is.null(shop[[x]]$name)) shop[[x]]$name else as.character(x)
  }, character(1), USE.NAMES = FALSE)
}

st_all_badges <- function() {
  tr <- st_get("TRAINERS")
  if (!is.list(tr)) return(character(0))
  unique(unlist(lapply(tr, function(t) t$badge)))
}

st_trainer_total <- function() {
  tr <- st_get("TRAINERS")
  if (is.list(tr)) length(tr) else NA
}

st_bar <- function(frac, color, height = 10, marker = NULL) {
  pct <- round(100 * max(0, min(1, frac)))
  div(class = "cls-bar", style = sprintf("height:%dpx;", height),
      div(class = "cls-fill", style = sprintf("width:%d%%; background:%s;", pct, color)),
      if (!is.null(marker))
        div(class = "cls-mark", style = sprintf("left:%d%%;", round(100 * max(0, min(1, marker))))))
}

st_chips <- function(items, empty) {
  if (!length(items)) return(div(class = "cls-muted", empty))
  div(class = "cls-chips", lapply(items, function(x) span(class = "cls-chip", x)))
}

# ---- Sections -------------------------------------------------------------

st_header <- function(p) {
  lvl  <- st_num(p$level, 1)
  need <- st_xp_needed(lvl)
  xp   <- st_num(p$xp)
  w <- st_num(p$wins); l <- st_num(p$losses); g <- w + l
  winpct <- if (g > 0) sprintf("%d%%", round(100 * w / g)) else "No games"
  div(class = "cls-card cls-head",
      div(class = "cls-kicker", "Player stats"),
      div(class = "cls-name", p$name %||% "Your creature"),
      div(class = "cls-tiles",
          div(class = "cls-tile", div(class = "cls-big", lvl),  div(class = "cls-lab", "Level")),
          div(class = "cls-tile", div(class = "cls-big", st_ovr(p)), div(class = "cls-lab", "OVR")),
          div(class = "cls-tile", div(class = "cls-big", sprintf("%d-%d", w, l)),
              div(class = "cls-lab", sprintf("Record (%s)", winpct))),
          div(class = "cls-tile", div(class = "cls-big cls-gold", st_num(p$coins)),
              div(class = "cls-lab", "Coins"))),
      div(class = "cls-row", span("XP to level ", lvl + 1), strong(sprintf("%d / %d", xp, need))),
      st_bar(xp / need, "#ffd166", height = 12))
}

ST_ATTRS <- list(
  list(key = "shooting",    label = "Shooting",    base = "shooting", train = "shooting", color = "#f28c28"),
  list(key = "speed",       label = "Speed",       base = "speed",    train = "speed",    color = "#4dabf7"),
  list(key = "defense",     label = "Defense",     base = "defense",  train = "defense",  color = "#7f77dd"),
  list(key = "max_stamina", label = "Max stamina", base = "stamina",  train = "stamina",  color = "#3fb950")
)

st_attributes <- function(p) {
  base  <- p$base %||% st_base(p$species %||% p$name)
  bonus <- st_bonus(p)
  vals  <- vapply(ST_ATTRS, function(a)
    st_num(if (is.function(a$get)) tryCatch(a$get(p), error = function(e) NA) else p[[a$key]]), numeric(1))
  # One shared scale, so the bars compare fairly with each other
  # (weight is in lbs, so it keeps its own scale)
  shared <- !vapply(ST_ATTRS, function(a) !is.null(a$scale), TRUE)
  top   <- max(100, ceiling(max(vals[shared]) / 10) * 10 + 10)
  rows <- lapply(seq_along(ST_ATTRS), function(i) {
    a   <- ST_ATTRS[[i]]
    v   <- vals[i]
    b0  <- if (!is.null(base) && !is.null(a$base)) st_num(base[[a$base]], NA) else NA
    grow <- if (!is.na(b0)) v - b0 else NA
    gear <- st_num(bonus[[a$key]])
    # Stamina practice is measured against half of max stamina, like the game does
    need <- st_train_need(if (a$key == "max_stamina") v / 2 else v)
    prac <- st_num(p$train[[a$train]])
    sub <- c(
      if (!is.na(grow)) sprintf("%+d since you started", round(grow)),
      if (gear != 0) sprintf("%+d from gear and badges", round(gear)),
      if (isTRUE(a$no_train)) "Bulk up or slim down in the coach lab weight room"
      else sprintf("practice %d / %d to next +%d", round(prac), need, if (a$key == "max_stamina") 2 else 1))
    scale <- a$scale %||% top
    div(class = "cls-attr",
        div(class = "cls-row", span(a$label), strong(round(v))),
        st_bar(v / scale, a$color, marker = if (!is.na(b0)) b0 / scale),
        div(class = "cls-sub", paste(sub, collapse = "  |  ")))
  })
  div(class = "cls-card",
      div(class = "cls-kicker", "Attributes"),
      rows,
      if (!is.null(base)) div(class = "cls-note", "The white tick marks where each stat started."))
}

st_progress <- function(p) {
  all_b  <- st_all_badges()
  have_b <- p$badges %||% character(0)
  badge_items <- if (length(all_b)) {
    lapply(all_b, function(b)
      span(class = paste("cls-chip", if (b %in% have_b) "cls-on" else "cls-off"), b))
  } else NULL
  n_beat <- length(unique(p$beaten %||% character(0)))
  n_tr   <- st_trainer_total()

  sig <- st_get("sig_moves")[[p$species %||% p$name %||% ""]]
  sig_lvl <- st_get("SIG_LEVEL", ifnotfound = NA)
  sig_line <- if (!is.null(sig)) {
    unlocked <- is.na(sig_lvl) || st_num(p$level, 1) >= sig_lvl
    div(class = "cls-sig",
        strong(sig$name), span(" | ", sig$desc %||% ""),
        if (unlocked) span(class = "cls-ok", " (unlocked)")
        else span(class = "cls-muted", sprintf(" (unlocks at Lv %d)", sig_lvl)))
  }

  div(class = "cls-card",
      div(class = "cls-kicker", "Progress"),
      div(class = "cls-row",
          span("Badges"),
          strong(if (length(all_b)) sprintf("%d / %d", sum(all_b %in% have_b), length(all_b))
                 else length(have_b))),
      if (!is.null(badge_items)) div(class = "cls-chips", badge_items)
      else st_chips(have_b, "No badges yet"),
      div(class = "cls-row",
          span("Trainers beaten"),
          strong(if (is.na(n_tr)) n_beat else sprintf("%d / %d", n_beat, n_tr))),
      if (!is.na(n_tr) && n_tr > 0) st_bar(n_beat / n_tr, "#ff9f43", height = 8),
      div(class = "cls-row", span("Gear"), strong(length(p$gear %||% character(0)))),
      st_chips(st_gear_names(p), "No gear yet. The gear shop sells it."),
      div(class = "cls-row", span("Gatorades"), strong(st_num(p$drinks))),
      sig_line)
}

st_squad <- function(p) {
  bench <- p$bench %||% list()
  bench <- Filter(function(cr) is.list(cr) && !is.null(cr$name), bench)
  sq_max <- st_get("SQUAD_MAX", ifnotfound = NA)
  title <- if (is.na(sq_max)) sprintf("Squad (%d)", length(bench) + 1)
           else sprintf("Squad (%d / %d)", length(bench) + 1, sq_max)
  row <- function(cr, active = FALSE) {
    div(class = paste("cls-mate", if (active) "cls-active"),
        div(class = "cls-row",
            span(strong(cr$name), if (active) span(class = "cls-tag", "Active")),
            span(sprintf("Lv %d | OVR %d", st_num(cr$level, 1), st_ovr(cr)))),
        div(class = "cls-sub", sprintf("SHT %d  |  SPD %d  |  DEF %d  |  STA %d",
                                       round(st_num(cr$shooting)), round(st_num(cr$speed)),
                                       round(st_num(cr$defense)), round(st_num(cr$max_stamina)))))
  }
  div(class = "cls-card",
      div(class = "cls-kicker", title),
      row(p, active = TRUE),
      lapply(bench, row),
      if (!length(bench)) div(class = "cls-muted", "Beat a wild creature and ask it to join to grow your squad."))
}

# Rivals: only shown when the save has them. Reads common field names and
# shows whichever ones are there, so it works with different rival setups.
st_rivals <- function(p) {
  rv <- p$rivals %||% p$rival %||% p$nemesis
  if (is.null(rv) || !length(rv)) return(NULL)
  if (is.data.frame(rv)) rv <- lapply(seq_len(nrow(rv)), function(i) as.list(rv[i, , drop = FALSE]))
  else if (is.list(rv) && !is.null(rv$name)) rv <- list(rv)   # a single rival
  if (!is.list(rv)) return(NULL)
  nm <- names(rv)
  rows <- lapply(seq_along(rv), function(i) {
    r <- rv[[i]]
    if (!is.list(r)) return(NULL)
    name <- as.character(r$name %||% (if (!is.null(nm) && nzchar(nm[i])) nm[i] else sprintf("Rival %d", i)))[1]
    rw <- r$wins_vs_you %||% r$their_wins %||% r$wins
    rl <- r$losses_vs_you %||% r$their_losses %||% r$losses
    you_w <- r$your_wins %||% r$you_won %||% rl
    you_l <- r$your_losses %||% r$you_lost %||% rw
    facts <- c(
      if (!is.null(r$level)) sprintf("Lv %d", round(st_num(r$level, 1))),
      if (!is.null(r$creature) || !is.null(r$kind)) as.character(r$creature %||% r$kind)[1],
      if (!is.null(you_w) && !is.null(you_l))
        sprintf("You're %d-%d vs them", round(st_num(you_w)), round(st_num(you_l))),
      if (!is.null(r$mood) || !is.null(r$status) || !is.null(r$attitude))
        as.character(r$mood %||% r$status %||% r$attitude)[1],
      if (!is.null(r$last_score)) paste("Last game", as.character(r$last_score)[1]))
    div(class = "cls-mate",
        div(class = "cls-row", strong(name)),
        if (length(facts)) div(class = "cls-sub", paste(facts, collapse = "  |  ")))
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) return(NULL)
  div(class = "cls-card",
      div(class = "cls-kicker", sprintf("Rivals (%d)", length(rows))),
      rows)
}

stats_panel <- function(p) {
  if (is.null(p)) {
    return(div(class = "cls-card",
               div(class = "cls-kicker", "Player stats"),
               div(class = "cls-muted", "Pick your first creature in the coach lab to see your stats.")))
  }
  tagList(st_header(p), st_attributes(p), st_progress(p), st_squad(p), st_rivals(p))
}

# ---- Look -----------------------------------------------------------------
stats_css <- "
.modal-content:has(#cl_stats) { background: #14161c; color: #e8e8e8; border: 2px solid #f28c28; border-radius: 12px; }
.modal-content:has(#cl_stats) .modal-body { padding: 12px; }
.modal-content:has(#cl_stats) .modal-footer { border-top: 1px solid #2d333d; }
@media (max-width: 600px) { .modal-dialog:has(#cl_stats) { margin: 8px auto; width: auto; } }
#cl_stats { font-family: 'Segoe UI', sans-serif; max-width: 560px; margin: 0 auto; }
#cl_stats .cls-card { background: #1f232b; border: 1px solid #2d333d; border-radius: 12px;
                      padding: 12px 14px; margin-bottom: 12px; }
#cl_stats .cls-head { border: 2px solid #f28c28; }
#cl_stats .cls-kicker { color: #f28c28; font-weight: 700; text-transform: uppercase; font-size: 12px; letter-spacing: .04em; }
#cl_stats .cls-name { font-size: 24px; font-weight: 800; margin: 2px 0 10px 0; }
#cl_stats .cls-tiles { display: grid; grid-template-columns: repeat(4, 1fr); gap: 8px; margin-bottom: 10px; }
@media (max-width: 480px) { #cl_stats .cls-tiles { grid-template-columns: repeat(2, 1fr); } }
#cl_stats .cls-tile { background: #14161c; border-radius: 10px; padding: 8px 6px; text-align: center; }
#cl_stats .cls-big { font-size: 22px; font-weight: 800; line-height: 1.1; }
#cl_stats .cls-gold { color: #ffd166; }
#cl_stats .cls-lab { color: #9aa4b2; font-size: 11px; margin-top: 2px; }
#cl_stats .cls-row { display: flex; justify-content: space-between; align-items: baseline; gap: 8px;
                     font-size: 15px; margin-top: 8px; }
#cl_stats .cls-bar { position: relative; background: #2d333d; border-radius: 6px; overflow: hidden; margin-top: 4px; }
#cl_stats .cls-fill { height: 100%; }
#cl_stats .cls-mark { position: absolute; top: 0; bottom: 0; width: 2px; background: #ffffff; opacity: .85; }
#cl_stats .cls-sub { color: #9aa4b2; font-size: 12px; margin-top: 3px; }
#cl_stats .cls-note { color: #9aa4b2; font-size: 11px; margin-top: 10px; }
#cl_stats .cls-attr { margin-bottom: 6px; }
#cl_stats .cls-chips { display: flex; flex-wrap: wrap; gap: 6px; margin-top: 6px; }
#cl_stats .cls-chip { background: #2d333d; border-radius: 999px; padding: 3px 10px; font-size: 12px; }
#cl_stats .cls-on { background: #ff9f43; color: #14161c; font-weight: 700; }
#cl_stats .cls-off { color: #6b7280; }
#cl_stats .cls-muted { color: #9aa4b2; font-size: 13px; margin-top: 6px; }
#cl_stats .cls-sig { margin-top: 10px; font-size: 13px; color: #ffd166; }
#cl_stats .cls-ok { color: #3fb950; }
#cl_stats .cls-mate { border-top: 1px solid #2d333d; padding: 6px 0 8px 0; }
#cl_stats .cls-kicker + .cls-mate { border-top: none; }
#cl_stats .cls-row > span:last-child { white-space: nowrap; }
#cl_stats .cls-active strong { color: #f28c28; }
#cl_stats .cls-tag { background: #f28c28; color: #14161c; border-radius: 6px; font-size: 10px;
                     font-weight: 800; padding: 1px 6px; margin-left: 6px; text-transform: uppercase; }
"

# ---- Button and server ----------------------------------------------------
stats_button <- function(label = "Player Stats", class = NULL) {
  tagList(
    singleton(tags$head(tags$style(HTML(stats_css)))),
    actionButton("cl_stats_open", label, class = class))
}

# get_player: a function that returns the player save, e.g. function() rv$player
stats_server <- function(input, output, get_player) {
  .st_env$where <- parent.frame()
  output$cl_stats_body <- renderUI(stats_panel(get_player()))
  observeEvent(input$cl_stats_open, {
    showModal(modalDialog(
      div(id = "cl_stats", uiOutput("cl_stats_body")),
      title = NULL, easyClose = TRUE, size = "m",
      footer = modalButton("Close")))
  })
}

# ---- Feature modules (each in its own file) ----------------------------
# A module that fails to load is skipped, so the rest of the game still runs.
# Module files load into the same place as this file. RStudio's Run App and
# shinyapps.io run app.R in its own environment, not the global one, so a module
# loaded into the global environment couldn't see species, train_need and the rest.
load_module <- function(f) {
  if (!file.exists(f)) return(FALSE)
  tryCatch({ source(f, local = parent.env(environment())); TRUE },
           error = function(e) { message("Skipped ", f, ": ", conditionMessage(e)); FALSE })
}
LG_ON <- load_module("league.R") && exists("lg_server")   # League season and playoffs (league.R)
CC_ON <- load_module("character_creation.R") && exists("cc_ui") && exists("cc_server")
CD_ON <- load_module("coach_drills.R") && exists("cd_ui") && exists("cd_server")
DS_ON <- load_module("defense_specialists.R") && exists("ds_ui") && exists("ds_server")
LO_ON <- load_module("loadouts.R") && exists("lo_ui") && exists("lo_server")
DR_ON <- load_module("daily_rare_item.R") && exists("dr_server")   # Gear shop daily rare item (daily_rare_item.R)
GB_ON <- load_module("gameboy_battle.R") && exists("gb_screen_1v1") && exists("gb_server")
EV_ON <- load_module("evolutions.R") && exists("evo_apply") && exists("evo_server")
WR_ON <- load_module("weight_room.R") && exists("wr_strength") && exists("wr_drill_apply")   # after coach_drills.R
LW_ON <- load_module("living_world.R") && exists("lw_server")   # Living world: clock, night, gym hours, weather (living_world.R)
# Call a living_world.R helper if it loaded. If it didn't, or the helper errors,
# it's always daytime, always dry, and the gyms never close, like before.
lw_call <- function(f, default, ...) {
  if (!isTRUE(get0("LW_ON", ifnotfound = FALSE)) || !exists(f, mode = "function")) return(default)
  tryCatch(get(f, mode = "function")(...), error = function(e) default)
}
RT_ON <- load_module("roaming_trainers.R") && exists("rt_server")   # Living world stage 2: roaming trainers (roaming_trainers.R)
# Call a roaming_trainers.R helper if it loaded. If it didn't, or the helper errors, nobody roams.
rt_call <- function(f, default, ...) {
  if (!isTRUE(get0("RT_ON", ifnotfound = FALSE)) || !exists(f, mode = "function")) return(default)
  tryCatch(get(f, mode = "function")(...), error = function(e) default)
}
# Call a character_creation.R helper if it loaded. Any error just skips it.
cc_hook <- function(f, ...) {
  if (!CC_ON || !exists(f, mode = "function")) return(character(0))
  tryCatch(as.character(get(f, mode = "function")(...)), error = function(e) character(0))
}

server <- function(input, output, session) {
  credits_server(input)
  rv <- reactiveValues(
    stage   = "title",
    phase   = "offense",
    player  = NULL, cpu = NULL, opponent = NULL, opponent_id = NULL, target = 11,
    log     = character(0), winner = NULL, summary = character(0),
    map     = "town", pos = START_POS, pending_trainer = NULL,
    dialog  = "", dlg_action = NULL,
    slots   = if (IS_HOSTED) vector("list", N_SLOTS) else lapply(seq_len(N_SLOTS), load_slot_file),
    tz      = 0, import_slot = NULL
  )
  stats_server(input, output, function() rv$player)
  # keep the title screen's slot list up to date whenever the game saves
  session$userData$where <- function() list(map = isolate(rv$map), pos = as.numeric(isolate(rv$pos)))
  session$userData$on_save <- function(slot, p) { sl <- isolate(rv$slots); sl[slot] <- list(p); rv$slots <- sl }

  # Online: read this player's saves from their own browser
  observeEvent(input$ls_saves, {
    rv$tz <- as.numeric(input$ls_saves$tz %||% 0)
    if (IS_HOSTED) {
      rv$slots <- lapply(seq_len(N_SLOTS), function(i) {
        js <- input$ls_saves[[paste0("s", i)]] %||% ""
        if (nzchar(js)) decode_save_json(js) else NULL
      })
    }
    sc <- if (IS_HOSTED) input$ls_saves$sync %||% "" else local_sync_code()
    if (CLOUD_ON && valid_sync_code(sc)) cloud_connect(sc, quiet = TRUE)
  }, once = TRUE)

  # ---- Cloud sync ----
  SYNC_FILE <- "cl-sync-code.txt"
  local_sync_code <- function() if (!IS_HOSTED && file.exists(SYNC_FILE)) trimws(readLines(SYNC_FILE, warn = FALSE)[1]) else ""
  rv$sync <- ""
  rv$sync_msg <- ""
  rv$push_msg <- ""
  rv$sync_detail <- ""
  last_push <- new.env(); last_push$t <- 0; last_push$pending <- NULL

  remember_sync <- function(code) {
    if (!IS_HOSTED) { if (nzchar(code)) writeLines(code, SYNC_FILE) else if (file.exists(SYNC_FILE)) file.remove(SYNC_FILE) }
    session$sendCustomMessage("cl_sync", code)
  }

  clock <- function() format(as.POSIXct(as.numeric(Sys.time()) - isolate(rv$tz) * 60, origin = "1970-01-01", tz = "UTC"), "%I:%M %p")
  do_push <- function(slot, p) {
    err <- NULL
    ok <- tryCatch({ cloud_write(isolate(rv$sync), slot, p); TRUE },
                   error = function(e) { err <<- conditionMessage(e); message("cloud push failed: ", err); FALSE })
    last_push$t <- as.numeric(Sys.time())
    if (ok) last_push$pending <- NULL
    rv$push_msg <- if (ok) sprintf("Last upload: Slot %d at %s", slot, clock())
                   else sprintf("Upload failed (Slot %d): %s", slot, err)
    ok
  }

  session$userData$cloud_push <- function(slot, p, force = FALSE) {
    if (!CLOUD_ON || !nzchar(isolate(rv$sync))) return(invisible())
    if (force || as.numeric(Sys.time()) - last_push$t >= CLOUD_EVERY) do_push(slot, p)
    else last_push$pending <- list(slot = slot, p = p)
  }

  # a save that was held back by the 20s wait goes up as soon as the wait is over
  observe({
    invalidateLater(4000)
    pd <- last_push$pending
    if (!is.null(pd) && CLOUD_ON && nzchar(isolate(rv$sync)) &&
        as.numeric(Sys.time()) - last_push$t >= CLOUD_EVERY) do_push(pd$slot, pd$p)
  })

  # anything not uploaded yet goes up when the game closes
  session$onSessionEnded(function() {
    pd <- last_push$pending
    if (!is.null(pd) && CLOUD_ON && nzchar(isolate(rv$sync))) try(cloud_write(isolate(rv$sync), pd$slot, pd$p), silent = TRUE)
  })

  cloud_connect <- function(code, quiet = FALSE) {
    cl <- tryCatch(cloud_read(code), error = function(e) { message("cloud read failed: ", conditionMessage(e)); NULL })
    if (is.null(cl)) { rv$sync_msg <- "Couldn't reach the cloud right now. Your saves on this device still work."; return(FALSE) }
    rv$sync <- code
    m <- merge_slots(isolate(rv$slots), cl)
    pulled <- 0
    for (i in seq_len(N_SLOTS)) {
      if (!identical(m$slots[[i]], isolate(rv$slots)[[i]]) && !is.null(m$slots[[i]])) {
        pulled <- pulled + 1
        p <- m$slots[[i]]
        if (!IS_HOSTED) try(saveRDS(p, slot_file(i)), silent = TRUE)
        session$sendCustomMessage("cl_save", list(slot = i, data = as.character(jsonlite::serializeJSON(p))))
      }
    }
    stamp <- function(t) if (is.null(t) || !is.finite(t)) "-" else format(as.POSIXct(t - isolate(rv$tz) * 60, origin = "1970-01-01", tz = "UTC"), "%I:%M %p")
    rv$sync_detail <- paste(vapply(seq_len(N_SLOTS), function(i) {
      lt <- isolate(rv$slots)[[i]]$saved_at; ct <- cl[[as.character(i)]]$saved_at
      sprintf("S%d here %s / cloud %s", i, stamp(lt), stamp(ct))
    }, ""), collapse = " | ")
    rv$slots <- m$slots
    for (i in m$push) try(cloud_write(code, i, m$slots[[i]]), silent = TRUE)
    last_push$t <- as.numeric(Sys.time())
    rv$sync_msg <- if (pulled) sprintf("Synced! Pulled %d newer save%s from the cloud.", pulled, if (pulled > 1) "s" else "")
                   else "Cloud sync is on. Everything's up to date."
    TRUE
  }

  output$cloud_box <- renderUI({
    if (!CLOUD_ON) return(NULL)
    if (!nzchar(rv$sync)) {
      return(div(class = "card", style = "border-color:#7f77dd",
        div(class = "who", style = "color:#9d97ea", "Cloud sync"),
        div(class = "stats", "Use the same sync code on your laptop and phone, and your saves follow you automatically. Treat it like a password."),
        textInput("sync_code", NULL, placeholder = "Pick a sync code (4+ letters or numbers)"),
        actionButton("sync_on", "Turn on cloud sync", class = "btn-def"),
        if (nzchar(rv$sync_msg)) div(class = "stats", style = "margin-top:6px", rv$sync_msg)))
    }
    div(class = "card", style = "border-color:#3fb950",
      div(class = "who", style = "color:#3fb950", "Cloud sync on"),
      div(class = "stats", rv$sync_msg),
      if (nzchar(rv$sync_detail)) div(class = "stats", style = "opacity:.7;font-size:12px", rv$sync_detail),
      if (nzchar(rv$push_msg)) div(class = "stats", style = "opacity:.7;font-size:12px", rv$push_msg),
      actionButton("sync_now", "Sync now", class = "btn-quiet"),
      actionButton("sync_off", "Turn off on this device", class = "btn-quiet"))
  })

  observeEvent(input$sync_on, {
    code <- trimws(input$sync_code %||% "")
    if (!valid_sync_code(code)) { rv$sync_msg <- "Sync codes are 4 to 40 letters, numbers, dashes or underscores."; return() }
    if (cloud_connect(code)) remember_sync(code)
  })
  observeEvent(input$sync_now, { if (nzchar(rv$sync)) cloud_connect(rv$sync) })
  observeEvent(input$sync_off, { rv$sync <- ""; rv$sync_msg <- ""; remember_sync("") })

  saved_label <- function(p) {
    t <- p$saved_at
    if (is.null(t) || !is.numeric(t)) return("")
    when <- as.POSIXct(t - rv$tz * 60, origin = "1970-01-01", tz = "UTC")
    paste0("Saved ", format(when, "%b %d, %I:%M %p"))
  }

  slot_card <- function(i, p) {
    if (is.null(p)) {
      return(div(class = "shop-item",
        div(div(class = "name", sprintf("Slot %d", i)), div(class = "desc", "Empty")),
        div(actionButton(paste0("slot_new_", i), "New game"),
            actionButton(paste0("slot_imp_", i), "Import code", class = "btn-quiet"))))
    }
    div(class = "shop-item",
      div(div(class = "name", sprintf("Slot %d:  %s  Lv %d", i, p$name, p$level)),
          div(class = "desc", sprintf("Squad %d  |  Badges %d  |  Record %d-%d  |  %d coins",
                                      length(p$bench) + 1, length(p$badges), p$wins, p$losses, p$coins)),
          div(class = "desc", saved_label(p))),
      div(actionButton(paste0("slot_go_", i), "Continue"),
          actionButton(paste0("slot_imp_", i), "Import code", class = "btn-quiet")))
  }

  output$title_slots <- renderUI({
    tagList(lapply(seq_len(N_SLOTS), function(i) slot_card(i, rv$slots[[i]])))
  })

  enter_world <- function(i, p) {
    session$userData$slot <- i
    rv$player <- p
    rv$map <- "town"; rv$pos <- START_POS; rv$stage <- "town"
    # put you back where you left off, if that spot is still valid
    w <- p$where
    if (!is.null(w) && is.character(w$map) && w$map %in% names(MAPS) && length(w$pos) == 2) {
      M <- MAPS[[w$map]]$m
      if (tile_at(w$pos, M) %in% c(".", "#", "c", "k", "w", "g", "=")) { rv$map <- w$map; rv$pos <- w$pos }
    }
    if (is.null(p)) say("Welcome to Rookie Town! Head to the coach lab (bottom left) to pick your first creature. Use the arrow keys or WASD to walk.")
    else {
      away <- rt_call("rt_enter", NULL, rv)   # the roaming trainers kept playing while you were gone (roaming_trainers.R)
      say(paste(c(sprintf("Welcome back, coach! %s (Lv %d) is ready in %s.", p$name, p$level, MAPS[[rv$map]]$name), away), collapse = " "))
    }
  }

  lapply(seq_len(N_SLOTS), function(i) {
    observeEvent(input[[paste0("slot_go_", i)]], { if (!is.null(rv$slots[[i]])) enter_world(i, rv$slots[[i]]) })
    observeEvent(input[[paste0("slot_new_", i)]], { if (is.null(rv$slots[[i]])) enter_world(i, NULL) })
    observeEvent(input[[paste0("slot_imp_", i)]], {
      rv$import_slot <- i
      showModal(modalDialog(
        title = sprintf("Import a save into slot %d", i),
        p("Paste a save code from your other device (it starts with CL1-).",
          if (!is.null(rv$slots[[i]])) strong(" This replaces what's in this slot now.")),
        textAreaInput("import_text", NULL, width = "100%", rows = 5),
        uiOutput("import_msg"),
        footer = tagList(modalButton("Cancel"), actionButton("do_import", "Load save")),
        easyClose = TRUE))
    })
  })

  observeEvent(input$do_import, {
    i <- rv$import_slot %||% 1
    p <- import_code(input$import_text)
    if (is.null(p)) {
      output$import_msg <- renderUI(div(style = "color:#ff6b6b; margin-top:6px",
        "That code didn't work. Make sure you copied the whole thing."))
      return()
    }
    removeModal()
    session$userData$slot <- i
    save_game(p, i)
    enter_world(i, p)
    say(sprintf("Save imported! %s (Lv %d) is ready.", p$name, p$level))
  })

  observeEvent(input$export_save, {
    p <- rv$player
    if (is.null(p)) return()
    code <- export_code(p)
    showModal(modalDialog(
      title = "Your save code",
      p("Copy this whole code, then open Court Legends on your other device and choose Import code on any slot."),
      tags$textarea(id = "export_text", readonly = NA, rows = 6,
                    style = "width:100%; font-family:Consolas,monospace; font-size:11px; color:#14161c;", code),
      tags$button(id = "export_text_btn", class = "btn", onclick = "clCopy('export_text')", "Copy code"),
      footer = modalButton("Done"), easyClose = TRUE))
  })

  observeEvent(input$to_title, {
    if (!is.null(rv$player)) {
      p <- save_game(rv$player)   # also refreshes the slot list and its time
      if (CLOUD_ON && nzchar(rv$sync)) session$userData$cloud_push(cur_slot(), p, force = TRUE)
    }
    rv$stage <- "title"
  })

  say <- function(text, action = NULL) {
    rv$dialog <- text
    rv$dlg_action <- action
  }
  cur_m <- function() MAPS[[rv$map]]$m

  # ---- Screens (re-drawn only when the stage changes) ----
  output$screen <- renderUI({
    if (rv$stage == "title") {
      return(div(class = "card",
        div(class = "who", "Save slots"),
        h3("Choose a save"),
        uiOutput("title_slots"),
        div(class = "stats", style = "margin-top:8px",
            "Playing on another device? Open the Coach Center there, tap Export save, then use Import code here."),
        br(), uiOutput("cloud_box")))
    }
    if (rv$stage == "pick") {
      choices <- setNames(STARTERS, sapply(STARTERS, function(n) {
        s <- species[[n]]
        sprintf("%s  (SHT %d | SPD %d | DEF %d | STA %d)",
                n, s$shooting, s$speed, s$defense, s$stamina)
      }))
      if (CC_ON) choices <- c(choices, "Create your own (name it and pick its stats)" = "custom")
      div(class = "card",
          h3("Choose your creature"),
          radioButtons("pick", NULL, choices = choices),
          actionButton("start", "Let's go"))

    } else if (rv$stage == "town") {
      tagList(
        uiOutput("town_status"),
        if (LW_ON) uiOutput("lw_bar"),   # living_world.R
        uiOutput("map"),
        uiOutput("dialog"),
        div(class = "pad-wrap",
            div(class = "pad-grid",
                div(), pad_btn("up", "\u25B2\uFE0E"), div(),
                pad_btn("left", "\u25C0\uFE0E"), pad_btn("down", "\u25BC\uFE0E"), pad_btn("right", "\u25B6\uFE0E")),
            tags$button(class = "btn pad pad-a", `data-k` = "a", "A"),
            div(class = "help", "Arrow keys / WASD to walk", br(), "Space or A to talk"))
      )

    } else if (rv$stage == "hub") {
      tagList(
        uiOutput("hub"),
        uiOutput("squad"),
        if (EV_ON) uiOutput("evo_hub"),
        if (RT_ON) uiOutput("rt_card"),   # roaming trainers and world news (roaming_trainers.R)
        actionButton("find", "Quick battle"),
        stats_button(),
        if (CC_ON && cc_squad_has_room(isolate(rv$player))) actionButton("cc_open", "Create a creature", class = "btn-sig"),
        if (CD_ON) actionButton("cd_open", "Coach lab drills", class = "btn-sig"),
        if (DS_ON) actionButton("ds_open", "Defense specialties", class = "btn-sig"),
        if (LO_ON) actionButton("lo_open", "Loadout", class = "btn-sig"),
        uiOutput("duo_button"),
        if (GB_ON) actionButton("gb_look", gb_look_label(rv), class = "btn-sig"),
        actionButton("to_town", "Back to the map"),
        actionButton("export_save", "Export save (move to another device)", class = "btn-sig"),
        actionButton("to_title", "Switch save slot", class = "btn-quiet"),
        actionButton("reset", "Erase this slot", class = "btn-quiet")
      )

    } else if (rv$stage == "drills") {
      tagList(cd_ui("cd"),
              if (DS_ON) actionButton("ds_open_lab", "Defense specialties", class = "btn-sig"))

    } else if (rv$stage == "specialists") {
      ds_ui("ds")

    } else if (rv$stage == "evolve") {
      if (EV_ON) uiOutput("evo_scene") else NULL

    } else if (rv$stage == "league") {
      if (LG_ON) lg_ui() else NULL   # league.R

    } else if (rv$stage == "loadout") {
      lo_ui("lo")

    } else if (rv$stage == "create") {
      cc_ui("cc", starter = is.null(isolate(rv$player)), init = cc_init(isolate(rv$player), isolate(rv$cc_respec)))

    } else if (rv$stage == "duo") {
      if (GB_ON && gb_on(rv)) return(gb_screen_2v2())
      tagList(
        uiOutput("duo_banner"),
        uiOutput("duo_cards"),
        uiOutput("duo_controls"),
        div(class = "log", uiOutput("log")),
        if (GB_ON) actionButton("gb_look", "Switch to the Game Boy look", class = "btn-quiet")
      )

    } else if (rv$stage == "shop") {
      tagList(
        if (DR_ON) uiOutput("dr_shop"),   # quick-buy Gatorade + today's rare item (daily_rare_item.R)
        div(class = "card",
            div(class = "who", "Gear shop"),
            h3("Gear up, coach"),
            uiOutput("shop_list")),
        actionButton("leave_shop", "Leave the shop")
      )

    } else {
      if (GB_ON && gb_on(rv)) return(gb_screen_1v1(isolate(rv$player)))
      tagList(
        uiOutput("boss_banner"),
        uiOutput("cards"),
        uiOutput("phase_css"),
        uiOutput("phase_label"),
        div(class = "off-group",
            lapply(lo_call("lo_off_buttons", setdiff(names(moves), "Rest"), isolate(rv$player)), function(m)
              actionButton(paste0("mv_", m), if (m %in% names(moves)) move_label(m) else lo_call("lo_label", m, m))),
            if (lo_call("lo_carries_sig", TRUE, isolate(rv$player))) sig_button(isolate(rv$player)),
            actionButton("mv_Rest", move_label("Rest")),
            actionButton("mv_Drink", "Gatorade (+40 stamina)", class = "btn-drink")),
        div(class = "def-group",
            lapply(names(def_moves), function(d)
              actionButton(paste0("df_", d), def_moves[[d]]$label, class = "btn-def")),
            ds_call("ds_button", NULL, isolate(rv$player))),
        uiOutput("result"),
        div(class = "log", uiOutput("log")),
        if (GB_ON) actionButton("gb_look", "Switch to the Game Boy look", class = "btn-quiet")
      )
    }
  })

  # ---- Overworld ----
  output$town_status <- renderUI({
    p <- rv$player
    if (is.null(p)) return(div(class = "town-status", "No creature yet  |  ", MAPS[[rv$map]]$name))
    div(class = "town-status", tags$b(sprintf("%s Lv %d", p$name, p$level)),
        sprintf("  |  OVR %d  |  Record %d-%d  |  %d coins  |  Badges: %d  |  %s",
                ovr(p), p$wins, p$losses, p$coins, length(p$badges), MAPS[[rv$map]]$name))
  })

  output$map <- renderUI({
    svg <- render_map(rv$map, rv$pos)
    svg <- rt_call("rt_map_svg", svg, svg, rv$map, rv)          # roaming trainers (roaming_trainers.R)
    HTML(lw_call("lw_map_svg", svg, svg, rv$map, rv$pos, rv))   # night and rain (living_world.R)
  })
  if (LW_ON) lw_server(input, output, rv)   # living_world.R
  if (RT_ON) rt_server(input, output, rv)   # roaming_trainers.R
  if (DR_ON) dr_server(input, output, rv)   # daily_rare_item.R

  output$dialog <- renderUI({
    if (!nzchar(rv$dialog)) return(div(class = "dialog", style = "color:#9aa4b2", "..."))
    btns <- NULL
    if (!is.null(rv$dlg_action)) {
      yes <- switch(rv$dlg_action, lab = "Pick my creature", center = "Open my squad",
                    duo = "Run the 2v2", duo_rematch = "Run it back",
                    shop = "Let's shop", rae = "Let's run it", trainer = "Let's run it", roam = "Let's run it", drills = "Run drills", "Yes")
      btns <- div(actionButton("choice_yes", yes), actionButton("choice_no", "Not now", class = "btn-quiet"))
    }
    div(class = "dialog", rv$dialog, btns)
  })

  is_beaten <- function(t) t %in% rv$player$beaten

  talk_rae <- function() {
    if (is.null(rv$player)) {
      say("Rookie Rae: You don't even have a creature yet! Go see Professor Hoops in the coach lab.")
    } else {
      say("Rookie Rae: Yo coach! Wanna run it? First to 11.", "rae")
    }
  }

  talk_trainer <- function(t) {
    tr <- TRAINERS[[t]]
    shut <- lw_call("lw_trainer_closed", NULL, rv, t)   # gym closed for the night (living_world.R)
    if (!is.null(shut)) { say(shut); return() }
    if (is_beaten(t)) {
      say(if (isTRUE(tr$leader)) tr$after else sprintf("%s: %s", tr$name, tr$win))
    } else if (!is.null(tr$requires) && !all(tr$requires %in% rv$player$beaten)) {
      say(tr$not_ready)
    } else {
      rv$pending_trainer <- t
      say(if (isTRUE(tr$leader)) tr$intro else sprintf("%s: %s", tr$name, tr$intro), "trainer")
    }
  }

  talk_to <- function(ch) {
    if (ch == "N") { talk_rae(); return(TRUE) }
    if (ch == "P") { say("A golden plaque: \"COURT LEGENDS - created by Qumonie 'Q' Knox.\""); show_credits(); return(TRUE) }
    if (ch %in% names(TRAINERS)) { talk_trainer(ch); return(TRUE) }
    if (ch %in% names(NPCS)) {
      if (isTRUE(NPCS[[ch]]$duo) && !is.null(rv$player) && length(rv$player$bench) >= 1) {
        if ("D" %in% rv$player$beaten) {
          say("The Bash Brothers: Good run earlier! We're out here every day if you want another 2v2.", "duo_rematch")
        } else {
          say("The Bash Brothers: You and your partner want a 2v2? First to 21. Let's go!", "duo")
        }
      } else say(NPCS[[ch]]$text)
      return(TRUE)
    }
    FALSE
  }

  # Trainers who see you walk into their line of sight call you out
  check_trainers <- function() {
    M <- cur_m()
    for (t in names(TRAINERS)) {
      if (is.null(TRAINERS[[t]]$dir)) next
      tp <- which(M == t, arr.ind = TRUE)
      if (!nrow(tp) || is_beaten(t)) next
      cell <- c(tp[1, 1], tp[1, 2])
      for (k in 1:5) {
        cell <- cell + TRAINERS[[t]]$dir
        if (!(tile_at(cell, M) %in% WALKABLE)) break
        if (all(cell == rv$pos)) { talk_trainer(t); return(invisible(TRUE)) }
      }
    }
    invisible(FALSE)
  }

  # What happens when you step on a special tile
  step_event <- function(ch, pos, prev) {
    has <- !is.null(rv$player)

    ex <- MAPS[[rv$map]]$exits[[ch]]
    if (!is.null(ex)) {
      if (!is.null(ex$blocked)) {
        rv$pos <- prev
        say(ex$blocked)
      } else if (!is.null(ex$need_badge) && !(ex$need_badge %in% rv$player$badges)) {
        rv$pos <- prev
        say(sprintf("The doors won't open. You need the %s from Blacktop Gym first.", ex$need_badge))
      } else if (!is.null(shut <- lw_call("lw_closed_line", NULL, rv, ex$to %||% ""))) {
        rv$pos <- prev                                     # gym hours (living_world.R)
        say(shut)
      } else if (isTRUE(ex$need) && !has) {
        rv$pos <- prev
        say("Professor Hoops: Wait! It's not safe out there without a creature. Come see me in the coach lab.")
      } else {
        rv$map <- ex$to
        rv$pos <- c(ex$row, ex$col %||% pos[2])
        say(ex$msg %||% "")
      }
      return(invisible())
    }

    switch(ch,
      e = if (LG_ON) say(lg_door_line(rv$player), if (!is.null(rv$player)) "league"),   # League Office (league.R)
      h = say("Home sweet home. Mom: \"Go get 'em, coach!\""),
      p = if (!has) say("Coach Center: You don't have a creature yet. Visit the coach lab first!")
          else say("Coach Center: Your squad is rested and ready. Want to check your creature or swap who's active?", "center"),
      s = if (!has) say("Gear shop: Come back once you have a creature, coach.")
          else say(sprintf("Gear shop: Welcome in! You've got %d coins. Want to take a look?", rv$player$coins), "shop"),
      l = if (!has) say("Professor Hoops: Welcome, coach! Ready to pick your first creature?", "lab")
          else if (CD_ON) say(paste(hoops_line(rv$player), "Want to run some drills?"), "drills")
          else say(hoops_line(rv$player)),
      g = if (isTRUE(rv$player$rival$active) && runif(1) < 1 / RIVAL_EVERY) start_battle(rv$player$rival$name, rival = TRUE)
          else if (runif(1) < 0.15) start_battle(NULL)
          else { ln <- lw_call("lw_grass_line", NULL, rv); if (!is.null(ln)) say(ln) }   # sleeping creatures (living_world.R)
    )
  }

  dirs <- list(up = c(-1, 0), down = c(1, 0), left = c(0, -1), right = c(0, 1))

  observeEvent(input$key, {
    if (rv$stage != "town") return()
    k <- input$key
    if (!is.null(rv$dlg_action)) return()          # answer the question first

    if (k == "a") {
      if (nzchar(rv$dialog)) { say(""); return() }  # close the text box
      for (d in dirs) if (rt_call("rt_talk_at", FALSE, rv, rv$pos + d, say)) return()   # roaming trainers (roaming_trainers.R)
      for (d in dirs) if (talk_to(tile_at(rv$pos + d, cur_m()))) return()
      return()
    }

    say("")
    np <- rv$pos + dirs[[k]]
    if (rt_call("rt_talk_at", FALSE, rv, np, say)) return()   # bumped into a roaming trainer (roaming_trainers.R)
    ch <- tile_at(np, cur_m())
    if (talk_to(ch)) return()
    if (!(ch %in% WALKABLE)) return()
    prev <- rv$pos
    rv$pos <- np
    old_map <- rv$map
    step_event(ch, np, prev)
    if (!is.null(rv$player) && rv$stage == "town") {
      n <- (session$userData$steps %||% 0) + 1
      session$userData$steps <- n
      if (rv$map != old_map || n %% 8 == 0) save_game(rv$player)
    }
    if (rv$stage == "town" && is.null(rv$dlg_action)) check_trainers()
    if (rv$stage == "town" && is.null(rv$dlg_action)) rt_call("rt_spot", FALSE, rv, say)   # roaming trainers call you out (roaming_trainers.R)
  })

  observeEvent(input$choice_yes, {
    act <- rv$dlg_action
    say("")
    if (is.null(act)) return()
    if (act == "lab")    rv$stage <- "pick"
    if (act == "center") rv$stage <- "hub"
    if (act == "league") rv$stage <- "league"   # league.R
    if (act == "drills") { rv$cd_from <- "town"; rv$stage <- "drills" }
    if (act == "shop")   rv$stage <- "shop"
    if (act == "rae")    start_battle("Rookie Rae")
    if (act == "roam")   rt_call("rt_go", NULL, rv, start_battle)   # roaming_trainers.R
    if (act %in% c("duo", "duo_rematch")) start_duo("The Bash Brothers", id = "D")
    if (act == "trainer" && !is.null(rv$pending_trainer)) {
      t <- rv$pending_trainer
      rv$pending_trainer <- NULL
      start_battle(TRAINERS[[t]]$name, id = t)
    }
  })
  observeEvent(input$choice_no, { rv$pending_trainer <- NULL; rt_call("rt_not_now", NULL, rv); say("") })   # rt: roaming_trainers.R

  # ---- Gear shop ----
  output$shop_list <- renderUI({
    p <- rv$player
    req(p)
    tagList(
      div(class = "coins", sprintf("%d coins", p$coins)),
      div(class = "stats", "Win battles to earn coins: wild 20, trainers 50, gym leaders 200."),
      lapply(names(SHOP), function(k) {
        it <- SHOP[[k]]
        owned <- k %in% p$gear
        btn <- if (owned) {
          b <- actionButton(paste0("buy_", k), "Owned", class = "btn-quiet"); b$attribs$disabled <- "disabled"; b
        } else {
          b <- actionButton(paste0("buy_", k), "Buy")
          if (p$coins < it$price) b$attribs$disabled <- "disabled"
          b
        }
        div(class = "shop-item",
            div(div(class = "name", it$name,
                    if (k == "drink") span(class = "desc", sprintf("  (you have %d)", p$drinks))),
                div(class = "desc", it$desc)),
            div(span(class = "price", sprintf("%d coins", it$price)), btn))
      })
    )
  })

  lapply(names(SHOP), function(k) {
    observeEvent(input[[paste0("buy_", k)]], {
      p <- rv$player
      it <- SHOP[[k]]
      if (is.null(p) || p$coins < it$price || k %in% p$gear) return()
      p$coins <- p$coins - it$price
      if (k == "drink") {
        p$drinks <- p$drinks + 1
      } else {
        p[[it$stat]] <- p[[it$stat]] + it$amt
        p$gear <- c(p$gear, k)
      }
      rv$player <- p
      save_game(p)
    })
  })
  observeEvent(input$leave_shop, {
    rv$stage <- "town"
    say("Gear shop: Come back anytime!")
  })

  # ---- Hub ----
  output$hub <- renderUI({ req(rv$player); tagList(hub_card(rv$player), rival_card(rv$player),
                                                   if (DS_ON) div(class = "stats", ds_call("ds_hub_line", NULL, rv$player)),
                                                   if (LO_ON) div(class = "stats", lo_call("lo_hub_line", NULL, rv$player))) })

  output$squad <- renderUI({
    p <- rv$player
    req(p)
    n <- length(p$bench)
    div(class = "card",
        div(class = "who", sprintf("Your squad  |  %d / %d", n + 1, SQUAD_MAX)),
        if (n == 0) div(class = "stats", "No one on the bench yet. Beat wild creatures in the tall grass, then try to recruit them.")
        else lapply(seq_len(n), function(i) {
          cr <- p$bench[[i]]
          div(class = "shop-item",
              div(div(class = "name", sprintf("%s  Lv %d", cr$name, cr$level), ev_call("evo_badge", NULL, cr)),
                  div(class = "desc", sprintf("SHT %d | SPD %d | DEF %d | STA %d  |  Signature: %s",
                                              cr$shooting, cr$speed, cr$defense, cr$max_stamina,
                                              sig_moves[[kind_of(cr)]]$name))),
              div(if (i == 1) span(class = "stats", "2v2 partner  ")
                  else tags$button(class = "btn btn-quiet", "Make 2v2 partner",
                                   onclick = sprintf("Shiny.setInputValue('partner', %d, {priority:'event'})", i)),
                  tags$button(class = "btn", "Make active",
                              onclick = sprintf("Shiny.setInputValue('swap', %d, {priority:'event'})", i))))
        }),
        div(class = "stats", style = "margin-top:8px",
            "Gear and badge bonuses go with whoever is active. Your 2v2 partner is the first creature on the bench. Bench creatures only earn XP when they play 2v2."))
  })

  output$duo_button <- renderUI({
    p <- rv$player
    if (is.null(p) || length(p$bench) < 1) return(NULL)
    actionButton("find_duo", sprintf("2v2 pickup game (with %s)", p$bench[[1]]$name), class = "btn-def")
  })
  observeEvent(input$find_duo, start_duo(NULL))

  observeEvent(input$partner, {
    p <- rv$player
    i <- as.integer(input$partner)
    if (is.null(p) || is.na(i) || i < 2 || i > length(p$bench)) return()
    p$bench <- c(p$bench[i], p$bench[-i])
    rv$player <- p
    save_game(p)
  })

  observeEvent(input$swap, {
    p <- rv$player
    i <- as.integer(input$swap)
    if (is.null(p) || is.na(i) || i < 1 || i > length(p$bench)) return()
    p <- swap_active(p, i)
    rv$player <- p
    save_game(p)
  })

  # ---- New game (from the coach lab) ----
  observeEvent(input$start, {
    if (identical(input$pick, "custom")) { open_create(); return() }
    rv$player <- new_creature(input$pick)
    save_game(rv$player)
    rv$stage <- "town"
    say(sprintf("Professor Hoops: Great pick! %s is all yours. Rookie Rae is on the court looking for a game.",
                input$pick))
  })

  # ---- Character creation (character_creation.R) ----
  rv$cc_open <- 0
  rv$cc_respec <- NULL
  open_create <- function(respec = NULL) { rv$cc_respec <- respec; rv$cc_open <- rv$cc_open + 1; rv$stage <- "create" }
  if (CC_ON) {
    cc_save <- function(p) { rv$player <- p; save_game(p) }
    observeEvent(input$cc_open, if (cc_squad_has_room(rv$player)) open_create())
    cc_server("cc",
      player  = reactive(rv$player),
      starter = reactive(is.null(rv$player)),
      opened  = reactive(rv$cc_open),
      respec  = reactive(rv$cc_respec),
      set_player = cc_save,
      done = function(cr) {
        cr <- ds_call("ds_on_new", cr, cr)   # Frostbite starts with Super Steals
        if (is.null(rv$player)) {
          rv$player <- cr
          save_game(cr)
          rv$stage <- "town"
          say(sprintf("Professor Hoops: %s, huh? Never seen one like it. It's all yours, coach. Rookie Rae is on the court looking for a game.", cr$name))
        } else {
          p <- cc_add_to_squad(rv$player, cr)
          rv$player <- p
          save_game(p)
          rv$stage <- "hub"
        }
      },
      cancel = function() {
        back <- if (is.null(rv$player)) "pick" else if (!is.null(rv$cc_respec)) "drills" else "hub"
        rv$cc_respec <- NULL; rv$stage <- back
      })
  }

  # ---- Coach lab drills (coach_drills.R) ----
  rv$cd_from <- "town"
  if (CD_ON) {
    observeEvent(input$cd_open, { rv$cd_from <- "hub"; rv$stage <- "drills" })
    cd_server("cd", player = reactive(rv$player),
      set_player = function(p) { rv$player <- p; save_game(p) },
      back = function() rv$stage <- rv$cd_from,
      open_respec = if (CC_ON) function(i) open_create(i) else NULL)
  }

  # ---- Defense specialties (defense_specialists.R) ----
  rv$ds_from <- "hub"
  if (DS_ON) {
    observeEvent(input$ds_open, { rv$ds_from <- "hub"; rv$stage <- "specialists" })
    observeEvent(input$ds_open_lab, { rv$ds_from <- "drills"; rv$stage <- "specialists" })
    ds_server("ds", player = reactive(rv$player),
      set_player = function(p) { rv$player <- p; save_game(p) },
      back = function() rv$stage <- rv$ds_from)
  }
  if (LO_ON) {
    observeEvent(input$lo_open, rv$stage <- "loadout")
    lo_server("lo", player = reactive(rv$player),
      set_player = function(p) { rv$player <- p; save_game(p) },
      back = function() rv$stage <- "hub")
  }

  # ---- Battles ----
  start_battle <- function(trainer = NULL, id = NULL, rival = FALSE) {
    p <- rv$player
    p$points  <- 0
    p$stamina <- p$max_stamina
    p$sig_used <- FALSE
    p <- ds_call("ds_fresh", p, p)
    rv$player <- p
    tr <- if (!is.null(id)) TRAINERS[[id]] else NULL
    rv$is_rival <- rival
    if (rival) {
      rv$cpu <- make_rival_cpu(p)
    } else if (is.null(tr)) {
      lvl <- if (is.null(trainer)) p$level + (MAPS[[rv$map]]$wild_bonus %||% 0) + sample(c(-1, 0, 0, 1), 1) else p$level
      rv$cpu <- make_cpu(lvl, kind = lw_call("lw_wild_kind", NULL, rv))   # creatures keep real-life hours (living_world.R)
    } else {
      rv$cpu <- make_cpu(p$level + (tr$bonus %||% 1), kind = tr$kind, style = tr$style,
                         boost = tr$boost %||% 0, boost_stat = tr$boost_stat %||% "shooting")
    }
    if (is.null(tr) && !is.null(trainer)) rv$cpu <- rt_call("rt_cpu", rv$cpu, rv, rv$cpu, trainer)   # a roaming trainer's creature (roaming_trainers.R)
    rv$cpu <- ds_call("ds_cpu_setup", rv$cpu, rv$cpu, id)   # gym leaders have a specialty
    rv$cpu <- lo_call("lo_cpu", rv$cpu, rv$cpu)               # same 4-move limit as you
    rv$target   <- tr$target %||% 11
    rv$opponent <- trainer
    rv$opponent_id <- id
    rv$winner <- NULL
    rv$recruit <- NULL
    rv$summary <- character(0)
    rv$phase  <- "offense"
    rv$log <- if (rival) {
      c(rival_trash(p), sprintf("YOUR RIVAL %s steps out of the grass with %s (Lv %d)!", toupper(trainer), rv$cpu$name, rv$cpu$level))
    } else if (is.null(trainer)) {
      sprintf("A wild %s (Lv %d) jumps out!", rv$cpu$name, rv$cpu$level)
    } else {
      sprintf("%s sends out %s (Lv %d)!", trainer, rv$cpu$name, rv$cpu$level)
    }
    rv$log <- c(persona_line(rv$cpu), rv$log)
    rv$log <- c(cc_hook("cc_home_line", p, rv$map), rv$log)
    rv$log <- c(rv$log, lw_call("lw_battle_lines", character(0), rv, id, trainer))   # rain moves it indoors (living_world.R)
    rv$read_off <- list(); rv$read_def <- list()
    rv$stage <- "battle"
  }
  observeEvent(input$find, start_battle())
  # League season and playoffs (league.R): it starts league games with start_battle()
  if (LG_ON) lg_server(input, output, rv, start_battle, save_game)

  output$boss_banner <- renderUI({
    if (rv$stage == "battle" && LG_ON && lg_active(rv)) return(lg_banner(rv))   # league.R
    if (rv$stage != "battle" || is.null(rv$opponent_id)) return(NULL)
    if (!isTRUE(TRAINERS[[rv$opponent_id]]$leader)) return(NULL)
    div(class = "boss", sprintf("GYM LEADER BATTLE: %s  |  First to %d", rv$opponent, rv$target))
  })

  output$phase_css <- renderUI({
    hide <- if (!is.null(rv$winner)) ".off-group, .def-group"
            else if (rv$phase == "offense") ".def-group" else ".off-group"
    if (isTRUE(rv$player$sig_used)) hide <- paste0(hide, ", #mv_Sig")
    if ((rv$player$drinks %||% 0) < 1) hide <- paste0(hide, ", #mv_Drink")
    if (is.null(ds_call("ds_ready", NULL, rv$player))) hide <- paste0(hide, ", #df_Spec")
    tags$style(HTML(paste(hide, "{ display: none; }")))
  })

  output$phase_label <- renderUI({
    if (!is.null(rv$winner)) return(NULL)
    if (rv$phase == "offense") {
      tagList(last_play(rv$log), div(class = "phase phase-off", "\U0001F3C0 Your ball: pick a shot"))
    } else {
      tagList(last_play(rv$log), div(class = "phase phase-def",
          sprintf("\U0001F6E1 %s has the ball: pick your defense", rv$cpu$name)),
          div(class = "stats", ds_call("ds_status_line", NULL, rv$player)))
    }
  })

  output$cards <- renderUI({
    req(rv$player, rv$cpu)
    fluidRow(class = "cards-row",
             column(6, battle_card(rv$player, "You", rv$target, show_items = TRUE, ball = rv$phase == "offense")),
             column(6, battle_card(rv$cpu, rv$opponent %||% "Wild", rv$target, ball = rv$phase == "defense")))
  })

  output$result <- renderUI({
    if (is.null(rv$winner)) return(NULL)
    head <- if (rv$winner == "player") {
      div(class = "result win", sprintf("YOU WIN! %d-%d", rv$player$points, rv$cpu$points))
    } else {
      div(class = "result lose", sprintf("You lost %d-%d", rv$player$points, rv$cpu$points))
    }
    tagList(
      head,
      div(class = "summary", lapply(rv$summary, function(l)
        div(class = if (grepl("^LEVEL UP", l)) "lvl" else if (grepl("BADGE", l)) "badge-line" else NULL, l))),
      uiOutput("recruit_box"),
      if (EV_ON) uiOutput("evo_offer"),
      actionButton("to_town_after", if (LG_ON && lg_active(rv)) "Back to the League Office" else "Back to the map")
    )
  })

  output$recruit_box <- renderUI({
    if (!identical(rv$winner, "player") || !is.null(rv$opponent)) return(NULL)
    st <- rv$recruit
    if (identical(st, "yes")) return(div(class = "summary", div(class = "badge-line",
      sprintf("%s joined your squad! Swap it in at any Coach Center.", rv$cpu$name))))
    if (identical(st, "no")) return(div(class = "summary", div(class = "lose",
      sprintf("%s shook its head and ran back into the grass.", rv$cpu$name))))
    if (length(rv$player$bench) + 1 >= SQUAD_MAX) return(div(class = "stats",
      sprintf("Your squad is full (%d). You can't recruit more right now.", SQUAD_MAX)))
    actionButton("try_recruit",
                 sprintf("Try to recruit %s (Lv %d)  |  %.0f%% chance", rv$cpu$name, rv$cpu$level,
                         100 * recruit_chance(rv$player, rv$cpu)), class = "btn-sig")
  })

  observeEvent(input$try_recruit, {
    if (!identical(rv$winner, "player") || !is.null(rv$opponent) || !is.null(rv$recruit)) return()
    p <- rv$player
    if (length(p$bench) + 1 >= SQUAD_MAX) return()
    if (runif(1) < recruit_chance(p, rv$cpu)) {
      p$bench[[length(p$bench) + 1]] <- to_recruit(rv$cpu)
      rv$player <- p
      save_game(p)
      rv$recruit <- "yes"
    } else {
      rv$recruit <- "no"
    }
  })

  output$log <- renderUI(lapply(rv$log, div))

  end_battle <- function(p, cpu, winner) {
    won  <- winner == "player"
    done <- finish_battle(p, cpu, won = won)
    lines <- c(done$lines, lo_call("lo_level_line", character(0), p, done$player))
    p <- done$player
    tr <- if (!is.null(rv$opponent_id)) TRAINERS[[rv$opponent_id]] else NULL
    # A league game: record it, play out the rest of the week (league.R)
    lg_lines <- character(0)
    if (LG_ON && lg_active(rv)) {
      lr <- lg_after_battle(p, rv$lg_game, cpu, won)
      p <- lr$p; lg_lines <- lr$lines; rv$lg_msg <- lr$lines
    }

    coins <- if (!won) COIN_REWARD$loss
             else if (isTRUE(tr$leader)) COIN_REWARD$leader
             else if (!is.null(rv$opponent)) COIN_REWARD$trainer
             else COIN_REWARD$wild
    p$coins <- p$coins + coins
    lines <- c(lines, sprintf("+%d coins (you have %d)", coins, p$coins))
    if (won) lines <- c(lines, cc_hook("cc_celebrate_line", p))

    if (won && !is.null(rv$opponent_id)) {
      p$beaten <- unique(c(p$beaten, rv$opponent_id))
      if (!is.null(tr$badge) && !(tr$badge %in% p$badges)) {
        p$badges <- c(p$badges, tr$badge)
        bs <- tr$badge_stat %||% "shooting"
        p[[bs]] <- p[[bs]] + 2
        lines <- c(sprintf("You earned the %s! (+2 %s)", toupper(tr$badge), bs), lines)
      }
    }
    if (isTRUE(rv$is_rival) && !is.null(p$rival)) {
      rr <- rival_result(p, cpu, won); p <- rr$p; lines <- c(rr$lines, lines)
    } else {
      had <- !is.null(p$rival) && isTRUE(p$rival$active)
      p <- maybe_rival(p, rv$opponent, cpu, won)
      if (!had && isTRUE(p$rival$active))
        lines <- c(sprintf("%s: \"I won't forget this.\" %s is now your RIVAL. Watch the tall grass.", rv$opponent, rv$opponent), lines)
    }
    ra <- rt_call("rt_after", list(p = p, lines = character(0)), rv, p, won)   # a roaming trainer's game (roaming_trainers.R)
    p <- ra$p; lines <- c(ra$lines, lines)
    rv$summary <- c(lg_lines, lines)
    save_game(p)
    p
  }

  # Your ball: offense buttons
  lapply(c(names(moves), "Sig", lo_call("lo_new_names", character(0))), function(m) {
    observeEvent(input[[paste0("mv_", m)]], {
      if (rv$stage != "battle" || !is.null(rv$winner) || rv$phase != "offense") return()
      if (m == "Sig" && !sig_ready(rv$player)) return()
      if (!lo_call("lo_can_use", m %in% c(names(moves), "Sig"), rv$player, m)) return()   # not in the loadout
      rk <- lo_call("lo_like", m, m)   # a learned move reads like the move it's based on

      dm  <- cpu_def_pick(rv$cpu, list(my = rv$cpu$points, opp = rv$player$points, target = rv$target, read = rv$read_off))
      dm  <- ds_call("ds_cpu_def", dm, rv$cpu, dm)
      rv$read_off[[rk]] <- (rv$read_off[[rk]] %||% 0) + 1
      r   <- resolve_possession(rv$player, rv$cpu, m, dm)
      if (!is.null(attr(dm, "think"))) r$msg <- paste(attr(dm, "think"), r$msg)
      p   <- r$att
      cpu <- ds_call("ds_tick", r$def, r$def, !is.null(r$spec))
      if (m == "Sig") p$sig_used <- TRUE
      if (rk %in% names(COUNTER)) p$moves_used[[rk]] <- (p$moves_used[[rk]] %||% 0) + 1

      p$train$stamina <- p$train$stamina + 1
      if (m == "Rest") p$train$stamina <- p$train$stamina + 1
      mt <- if (m == "Sig") list(stat = sig_moves[[kind_of(p)]]$stat, try = 3, make = 2)
            else move_train[[m]] %||% lo_call("lo_train", NULL, m)
      if (!is.null(mt) && !is.na(r$made)) {
        p$train[[mt$stat]] <- p$train[[mt$stat]] + mt$try + (if (r$made) mt$make else 0)
      }
      if (r$oreb) p$train$defense <- p$train$defense + 2   # crashing the glass
      p <- wr_call("wr_play", p, p, r, "off")             # strength practice from contact (weight_room.R)

      rv$log <- c(r$msg, rv$log)
      if (p$points >= rv$target) {
        p <- end_battle(p, cpu, "player")
        rv$winner <- "player"
      } else if (!r$oreb) {
        rv$phase <- "defense"
      }
      rv$player <- p
      rv$cpu    <- cpu
    })
  })

  # Gatorade: +40 stamina, uses your possession
  observeEvent(input$mv_Drink, {
    if (rv$stage != "battle" || !is.null(rv$winner) || rv$phase != "offense") return()
    p <- rv$player
    if ((p$drinks %||% 0) < 1) return()
    p$drinks  <- p$drinks - 1
    p$stamina <- min(p$max_stamina, p$stamina + 40)
    rv$log <- c(sprintf("%s drinks a Gatorade. +40 stamina! (%d left)", p$name, p$drinks), rv$log)
    rv$player <- p
    rv$phase  <- "defense"
  })

  # Their ball: defense buttons ("Spec" is your defense specialty)
  lapply(c(names(def_moves), "Spec"), function(d0) {
    observeEvent(input[[paste0("df_", d0)]], {
      if (rv$stage != "battle" || !is.null(rv$winner) || rv$phase != "defense") return()
      d <- if (d0 == "Spec") ds_call("ds_ready", NULL, rv$player) else d0
      if (is.null(d)) return()

      cm  <- cpu_pick(rv$cpu, rv$player, list(my = rv$cpu$points, opp = rv$player$points, target = rv$target, read = rv$read_def))
      rk  <- ds_call("ds_spec", NULL, d)$base %||% d   # the AI reads a specialty as its base move
      rv$read_def[[rk]] <- (rv$read_def[[rk]] %||% 0) + 1
      r   <- resolve_possession(rv$cpu, rv$player, cm, d)
      if (!is.null(attr(cm, "think"))) r$msg <- paste(attr(cm, "think"), r$msg)
      cpu <- r$att
      p   <- ds_call("ds_tick", r$def, r$def, !is.null(r$spec))
      if (cm == "Sig") cpu$sig_used <- TRUE

      p$train$stamina <- p$train$stamina + 1
      if (r$def_move %in% c("Contest", "Block", "Steal")) {
        p$train$defense <- p$train$defense + 1
      }
      if (r$stolen) {
        p$train$defense <- p$train$defense + 3
        p$train$speed   <- p$train$speed + 2
      } else if (!is.na(r$made) && !r$made && !r$oreb) {
        p$train$defense <- p$train$defense + (if (r$def_move == "Block") 4 else 3)
      }
      p <- wr_call("wr_play", p, p, r, "def")   # boxing out for the board (weight_room.R)

      rv$log <- c(r$msg, rv$log)
      if (cpu$points >= rv$target) {
        p <- end_battle(p, cpu, "cpu")
        rv$winner <- "cpu"
      } else if (!r$oreb) {
        rv$phase <- "offense"
      }
      rv$player <- p
      rv$cpu    <- cpu
    })
  })

  observeEvent(input$to_town, { rv$stage <- "town"; say("") })

  # ============================================================
  # ---- 2v2 ----------------------------------------------------
  # Your active creature + your 2v2 partner (first on the bench)
  # vs two opponents. Each player guards the opponent in the same
  # slot. Team score is the sum; first to DUO_TARGET wins.
  # Every possession you pick who has the ball (or who defends).
  # Passing to your partner first gives them an open look (+8%).
  # ============================================================
  DUO_TARGET <- 21

  team_pts <- function(tm) sum(sapply(tm, function(x) x$points))

  # Game Boy battle look (gameboy_battle.R)
  if (GB_ON) gb_server(input, output, rv, team_pts, DUO_TARGET)
  # Evolutions (evolutions.R)
  if (EV_ON) evo_server(input, output, rv, save_game)

  start_duo <- function(trainer = NULL, id = NULL) {
    p <- rv$player
    if (is.null(p) || length(p$bench) < 1) return()
    a <- p; a$points <- 0; a$stamina <- a$max_stamina; a$sig_used <- FALSE
    b <- p$bench[[1]]; b$points <- 0; b$stamina <- b$max_stamina; b$sig_used <- FALSE
    a <- ds_call("ds_fresh", a, a); b <- ds_call("ds_fresh", b, b)
    lvl <- max(a$level, b$level)
    bonus <- if (is.null(id)) 0 else 1
    rv$team  <- list(a, b)
    wk <- function() if (is.null(id)) lw_call("lw_wild_kind", NULL, rv)   # a wild duo keeps real-life hours (living_world.R)
    rv$cpus  <- list(make_cpu(lvl + bonus + sample(c(-1, 0), 1), kind = wk()), make_cpu(lvl + bonus + sample(c(-1, 0), 1), kind = wk()))
    for (q in 1:2) rv$cpus[[q]] <- ds_call("ds_cpu_setup", rv$cpus[[q]], rv$cpus[[q]], id, q)
    for (q in 1:2) rv$cpus[[q]] <- lo_call("lo_cpu", rv$cpus[[q]], rv$cpus[[q]])
    rv$duo_sel <- 1
    rv$duo_assist <- FALSE
    rv$opponent <- trainer
    rv$opponent_id <- id
    rv$winner <- NULL
    rv$recruit <- NULL
    rv$summary <- character(0)
    rv$phase <- "offense"
    rv$duo_cpu_shooter <- sample(1:2, 1)
    who <- trainer %||% "A pickup duo"
    rv$log <- sprintf("%s steps up: %s (Lv %d) and %s (Lv %d). First to %d!",
                      who, rv$cpus[[1]]$name, rv$cpus[[1]]$level,
                      rv$cpus[[2]]$name, rv$cpus[[2]]$level, DUO_TARGET)
    rv$log <- c(persona_line(rv$cpus[[2]]), persona_line(rv$cpus[[1]]), rv$log)
    rv$log <- c(cc_hook("cc_home_line", rv$player, rv$map), rv$log)
    rv$read_off <- list(); rv$read_def <- list()
    rv$stage <- "duo"
  }

  output$duo_banner <- renderUI({
    div(class = "boss", style = "color:#9d97ea",
        sprintf("2v2  |  %s  |  First to %d", rv$opponent %||% "Pickup game", DUO_TARGET))
  })

  output$duo_cards <- renderUI({
    req(rv$team, rv$cpus)
    tm <- rv$team; cp <- rv$cpus
    tagList(
      div(class = "row-label", strong(sprintf("Your team  %d  -  %d  Them", team_pts(tm), team_pts(cp)))),
      bar(team_pts(tm) / DUO_TARGET, "#f28c28"), bar(team_pts(cp) / DUO_TARGET, "#9d97ea"),
      br(),
      fluidRow(class = "cards-row",
        column(6, battle_card(tm[[1]], if (rv$duo_sel == 1 && rv$phase == "offense") "You \U0001F3C0" else "You", DUO_TARGET, show_items = TRUE,
                              ball = rv$duo_sel == 1 && rv$phase == "offense"),
                  battle_card(tm[[2]], if (rv$duo_sel == 2 && rv$phase == "offense") "Partner \U0001F3C0" else "Partner", DUO_TARGET,
                              ball = rv$duo_sel == 2 && rv$phase == "offense")),
        column(6, battle_card(cp[[1]], if (rv$phase == "defense" && rv$duo_cpu_shooter == 1) "Them \U0001F3C0" else "Them", DUO_TARGET,
                              ball = rv$phase == "defense" && rv$duo_cpu_shooter == 1),
                  battle_card(cp[[2]], if (rv$phase == "defense" && rv$duo_cpu_shooter == 2) "Them \U0001F3C0" else "Them", DUO_TARGET,
                              ball = rv$phase == "defense" && rv$duo_cpu_shooter == 2)))
    )
  })

  act_btn <- function(code, label, cls = "btn") {
    tags$button(class = cls, label,
                onclick = sprintf("Shiny.setInputValue('duo_act', '%s', {priority:'event'})", code))
  }

  output$duo_controls <- renderUI({
    req(rv$team)
    if (!is.null(rv$winner)) {
      head <- if (rv$winner == "player") div(class = "result win", sprintf("YOUR TEAM WINS! %d-%d", team_pts(rv$team), team_pts(rv$cpus)))
              else div(class = "result lose", sprintf("Your team lost %d-%d", team_pts(rv$team), team_pts(rv$cpus)))
      return(tagList(head,
        div(class = "summary", lapply(rv$summary, function(l)
          div(class = if (grepl("LEVEL UP", l)) "lvl" else NULL, l))),
        if (EV_ON) uiOutput("evo_offer"),
        actionButton("to_town_after", "Back to the map")))
    }
    tm <- rv$team
    if (rv$phase == "offense") {
      sh <- tm[[rv$duo_sel]]; other <- 3 - rv$duo_sel
      s <- sig_moves[[kind_of(sh)]]
      tagList(
        last_play(rv$log),
        div(class = "phase phase-off",
            sprintf("\U0001F3C0 Your ball: %s (%s) has it%s", sh$name, if (rv$duo_sel == 1) "you" else "your partner",
                    if (rv$duo_assist) ". Open look, +8%: shoot now!" else ". Shoot, or Pass to set up your partner.")),
        div(lapply(lo_call("lo_off_buttons", setdiff(names(moves), "Rest"), sh), function(m)
              act_btn(paste0("mv:", m), if (m %in% names(moves)) move_label(m) else lo_call("lo_label", m, m))),
            if (sig_ready(sh) && lo_call("lo_carries_sig", TRUE, sh)) act_btn("mv:Sig", sprintf("%s (%d pts, -%d stamina)", s$name, s$pts, s$cost), "btn btn-sig"),
            if (!rv$duo_assist) act_btn("pass", sprintf("Pass to %s (+8%% on their shot)", tm[[other]]$name), "btn btn-quiet"),
            if (rv$duo_sel == 2) act_btn("auto", sprintf("\U0001F916 Let %s make the call", sh$name), "btn btn-quiet"),
            act_btn("mv:Rest", "Rest (+30 stamina)"),
            if ((tm[[1]]$drinks %||% 0) > 0) act_btn("drink", sprintf("Gatorade for %s (+40)", sh$name), "btn btn-drink"))
      )
    } else {
      sh <- rv$cpus[[rv$duo_cpu_shooter]]
      guard <- tm[[rv$duo_cpu_shooter]]
      helper <- tm[[3 - rv$duo_cpu_shooter]]
      tagList(
        last_play(rv$log),
        div(class = "phase phase-def",
            sprintf("\U0001F6E1 Their %s has the ball. Your %s (%s) is guarding.", sh$name, guard$name,
                    if (rv$duo_cpu_shooter == 1) "you" else "partner")),
        div(class = "stats", ds_call("ds_status_line", NULL, guard)),
        div(lapply(names(def_moves), function(d) act_btn(paste0("df:", d), def_moves[[d]]$label, "btn btn-def")),
            if (!is.null(ds_call("ds_ready", NULL, guard)))
              act_btn("df:Spec", ds_call("ds_label", "Specialty", ds_call("ds_active", NULL, guard)), "btn btn-def btn-spec"),
            act_btn("df:Double", sprintf("Double team with %s (-15%%, both -10 stamina, open pass risk)", helper$name), "btn btn-def"),
            if (rv$duo_cpu_shooter == 2) act_btn("df:auto", sprintf("\U0001F916 Let %s pick the defense", guard$name), "btn btn-quiet"))
      )
    }
  })

  # The CPU team picks who shoots: the fresher one, usually
  cpu_shooter <- function(cp) {
    s <- sapply(cp, function(x) x$stamina)
    if (abs(s[1] - s[2]) < 15) sample(1:2, 1) else which.max(s)
  }

  duo_finish <- function(won) {
    tm <- rv$team; cp <- rv$cpus
    strongest <- if (cp[[1]]$level >= cp[[2]]$level) cp[[1]] else cp[[2]]
    lines <- character(0)
    # active creature (carries the coach stuff)
    d1 <- finish_battle(tm[[1]], strongest, won)
    a <- d1$player
    lines <- c(lines, paste0(a$name, ": ", d1$lines), lo_call("lo_level_line", character(0), tm[[1]], a))
    # partner: give it temporary records so finish_battle works, then strip them
    b <- tm[[2]]; b$wins <- 0; b$losses <- 0
    d2 <- finish_battle(b, strongest, won)
    b <- d2$player; b$wins <- NULL; b$losses <- NULL
    lines <- c(lines, paste0(b$name, ": ", d2$lines), lo_call("lo_level_line", character(0), tm[[2]], b))
    coins <- if (!won) COIN_REWARD$loss else if (!is.null(rv$opponent_id)) 80 else 30
    a$coins <- a$coins + coins
    if (won && !is.null(rv$opponent_id)) a$beaten <- unique(c(a$beaten, rv$opponent_id))
    a$bench[[1]] <- b
    lines <- c(lines, sprintf("+%d coins (you have %d)", coins, a$coins))
    if (won) lines <- c(lines, cc_hook("cc_celebrate_line", a))
    rv$summary <- lines
    rv$player <- a
    save_game(a)
  }

  duo_check_end <- function() {
    if (team_pts(rv$team) >= DUO_TARGET) { rv$winner <- "player"; duo_finish(TRUE); return(TRUE) }
    if (team_pts(rv$cpus) >= DUO_TARGET) { rv$winner <- "cpu"; duo_finish(FALSE); return(TRUE) }
    FALSE
  }

  to_defense <- function() {
    rv$phase <- "defense"
    rv$duo_cpu_shooter <- cpu_shooter(rv$cpus)
    rv$duo_assist <- FALSE
  }

  observeEvent(input$duo_act, {
    if (rv$stage != "duo" || !is.null(rv$winner)) return()
    a <- input$duo_act
    tm <- rv$team; cp <- rv$cpus

    if (rv$phase == "offense") {
      i <- rv$duo_sel
      if (a == "pass") {
        if (rv$duo_assist) return()
        rv$log <- c(sprintf("%s swings it to %s.", tm[[i]]$name, tm[[3 - i]]$name), rv$log)
        rv$duo_sel <- 3 - i
        rv$duo_assist <- TRUE
        return()
      }
      if (a == "drink") {
        if ((tm[[1]]$drinks %||% 0) < 1) return()
        tm[[1]]$drinks <- tm[[1]]$drinks - 1
        tm[[i]]$stamina <- min(tm[[i]]$max_stamina, tm[[i]]$stamina + 40)
        rv$log <- c(sprintf("%s drinks a Gatorade. +40 stamina!", tm[[i]]$name), rv$log)
        rv$team <- tm
        to_defense()
        return()
      }
      if (a == "auto") {
        if (i != 2) return()
        pc <- cpu_pick(tm[[i]], cp[[i]], list(my = team_pts(tm), opp = team_pts(cp), target = DUO_TARGET))
        pc <- lo_call("lo_fit", pc, tm[[i]], pc)   # only moves in the partner's loadout
        rv$log <- c(sprintf("Partner's call: %s goes with %s.", tm[[i]]$name, if (pc == "Sig") sig_moves[[kind_of(tm[[i]])]]$name else pc), rv$log)
        a <- paste0("mv:", pc)
      }
      m <- sub("^mv:", "", a)
      if (!(m %in% c(names(moves), "Sig", lo_call("lo_new_names", character(0))))) return()
      if (m == "Sig" && !sig_ready(tm[[i]])) return()
      if (!lo_call("lo_can_use", m %in% c(names(moves), "Sig"), tm[[i]], m)) return()   # not in the loadout
      rk <- lo_call("lo_like", m, m)
      shooter <- tm[[i]]
      # an assisted shot: a temporary boost to the shooting stat, removed after
      boost_stat <- if (m == "Sig") sig_moves[[kind_of(shooter)]]$stat else (moves[[m]] %||% lo_call("lo_move", NULL, m))$stat
      if (rv$duo_assist && !is.na(boost_stat %||% NA)) shooter[[boost_stat]] <- shooter[[boost_stat]] + 16
      dm <- cpu_def_pick(cp[[i]], list(my = team_pts(cp), opp = team_pts(tm), target = DUO_TARGET, read = rv$read_off))
      dm <- ds_call("ds_cpu_def", dm, cp[[i]], dm)
      rv$read_off[[rk]] <- (rv$read_off[[rk]] %||% 0) + 1
      r <- resolve_possession(shooter, cp[[i]], m, dm)
      if (!is.null(attr(dm, "think"))) r$msg <- paste(attr(dm, "think"), r$msg)
      shooter <- r$att
      if (rv$duo_assist && !is.na(boost_stat %||% NA)) shooter[[boost_stat]] <- shooter[[boost_stat]] - 16
      if (m == "Sig") shooter$sig_used <- TRUE
      shooter$train$stamina <- shooter$train$stamina + 1
      mt <- if (m == "Sig") list(stat = sig_moves[[kind_of(shooter)]]$stat, try = 3, make = 2)
            else move_train[[m]] %||% lo_call("lo_train", NULL, m)
      if (!is.null(mt) && !is.na(r$made)) shooter$train[[mt$stat]] <- shooter$train[[mt$stat]] + mt$try + (if (r$made) mt$make else 0)
      shooter <- wr_call("wr_play", shooter, shooter, r, "off")   # weight_room.R
      tm[[i]] <- shooter; cp[[i]] <- r$def
      for (q in 1:2) cp[[q]] <- ds_call("ds_tick", cp[[q]], cp[[q]], q == i && !is.null(r$spec))
      rv$team <- tm; rv$cpus <- cp
      rv$log <- c(r$msg, rv$log)
      if (duo_check_end()) return()
      rv$duo_assist <- FALSE
      if (!r$oreb) to_defense()
      return()
    }

    # defense
    d <- sub("^df:", "", a)
    j <- rv$duo_cpu_shooter
    if (d == "auto") {
      if (j != 2) return()
      d <- as.character(cpu_def_pick(tm[[j]], list(my = team_pts(tm), opp = team_pts(cp), target = DUO_TARGET)))
      d <- as.character(ds_call("ds_cpu_def", d, tm[[j]], d))
      rv$log <- c(sprintf("Partner's call: %s plays %s.", tm[[j]]$name, ds_call("ds_spec", NULL, d)$name %||% d), rv$log)
    }
    if (d == "Spec") d <- ds_call("ds_ready", NULL, tm[[j]]) %||% ""
    is_spec <- !is.null(ds_call("ds_spec", NULL, d)) && identical(ds_call("ds_ready", NULL, tm[[j]]), d)
    if (!(d %in% c(names(def_moves), "Double")) && !is_spec) return()
    shooter <- cp[[j]]
    guard <- tm[[j]]; helper <- tm[[3 - j]]
    cm <- cpu_pick(shooter, guard, list(my = team_pts(cp), opp = team_pts(tm), target = DUO_TARGET, read = rv$read_def))
    rk <- ds_call("ds_spec", NULL, d)$base %||% d
    rv$read_def[[rk]] <- (rv$read_def[[rk]] %||% 0) + 1
    if (d == "Double") {
      # double team: both defenders spend stamina; the CPU may find the open teammate
      tm[[1]]$stamina <- max(0, tm[[1]]$stamina - 10); tm[[2]]$stamina <- max(0, tm[[2]]$stamina - 10)
      guard <- tm[[j]]; helper <- tm[[3 - j]]
      if (runif(1) < 0.35) {
        k <- 3 - j
        open <- cp[[k]]; open$shooting <- open$shooting + 16
        r <- resolve_possession(open, helper, cpu_pick(open, helper), "Rest")
        open <- r$att; open$shooting <- open$shooting - 16
        open$stamina <- open$stamina   # keep
        cp[[k]] <- open
        tm[[3 - j]] <- r$def
        msg <- paste(sprintf("Double team on %s, but they kick it out to %s!", shooter$name, open$name), r$msg)
      } else {
        g2 <- guard; g2$defense <- g2$defense + 30   # two defenders in the way
        r <- resolve_possession(shooter, g2, cm, "Contest")
        cp[[j]] <- r$att
        g <- r$def; g$defense <- g$defense - 30
        tm[[j]] <- g
        msg <- paste(sprintf("Double team on %s!", shooter$name), r$msg)
      }
      for (q in 1:2) tm[[q]]$train$defense <- tm[[q]]$train$defense + 1
    } else {
      r <- resolve_possession(shooter, guard, cm, d)
      if (!is.null(attr(cm, "think"))) r$msg <- paste(attr(cm, "think"), r$msg)
      cp[[j]] <- r$att; tm[[j]] <- r$def
      g <- tm[[j]]
      if (r$def_move %in% c("Contest", "Block", "Steal")) g$train$defense <- g$train$defense + 1
      if (r$stolen) { g$train$defense <- g$train$defense + 3; g$train$speed <- g$train$speed + 2 }
      else if (!is.na(r$made) && !r$made && !r$oreb) g$train$defense <- g$train$defense + 3
      g <- wr_call("wr_play", g, g, r, "def")   # weight_room.R
      tm[[j]] <- g
      msg <- r$msg
    }
    tm[[j]]$train$stamina <- tm[[j]]$train$stamina + 1
    for (q in 1:2) tm[[q]] <- ds_call("ds_tick", tm[[q]], tm[[q]], q == j && isTRUE(is_spec) && !is.null(r$spec))
    if (cm == "Sig") cp[[j]]$sig_used <- TRUE
    rv$team <- tm; rv$cpus <- cp
    rv$log <- c(msg, rv$log)
    if (duo_check_end()) return()
    if (!r$oreb) { rv$phase <- "offense"; rv$duo_assist <- FALSE }
    else rv$duo_cpu_shooter <- j
  })

  observeEvent(input$to_town_after, {
    if (LG_ON && lg_active(rv)) { say(""); lg_back(rv); return() }   # league.R
    won <- identical(rv$winner, "player")
    tr  <- if (!is.null(rv$opponent_id)) TRAINERS[[rv$opponent_id]] else NULL
    if (!is.null(tr)) {
      txt <- if (won) tr$win else tr$lose
      say(if (isTRUE(tr$leader)) txt else sprintf("%s: %s", tr$name, txt))
    } else if (!is.null(rv$opponent)) {
      say(if (won) sprintf("%s: Good game, coach! Run it back anytime.", rv$opponent)
          else sprintf("%s: Too easy! Come back when you've trained some more.", rv$opponent))
    } else {
      say("")
    }
    rv$stage <- "town"
  })

  # Start over (with confirm)
  observeEvent(input$reset, {
    showModal(modalDialog(
      "Erase this save slot? Its creatures, levels, coins, gear and badges will be gone. Your other slots stay safe.",
      footer = tagList(modalButton("Cancel"),
                       actionButton("confirm_reset", "Erase and start over")),
      easyClose = TRUE))
  })
  observeEvent(input$confirm_reset, {
    removeModal()
    clear_slot()
    sl <- rv$slots; sl[cur_slot()] <- list(NULL); rv$slots <- sl
    rv$player <- NULL
    rv$pos    <- START_POS
    rv$map    <- "town"
    rv$stage  <- "town"
    say("New game! Head to the coach lab (bottom left) to pick your first creature.")
  })
}

shinyApp(ui, server)
