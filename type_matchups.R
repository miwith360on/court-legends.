# ============================================================
# Court Legends  -  Type matchups (its own module)
#
# Every creature has a type, and types go around a wheel. Each type beats the
# next one on the wheel:
#
#   Fire > Ice > Water > Earth > Volt > Wind > Fire
#   (fire melts ice, ice freezes water, water washes out earth, earth grounds
#    volt, volt cuts through wind, wind blows out fire)
#
#   Blazehoop  Fire        Glasshog   Ice         Rimrattler  Water
#   Dunkadon   Earth       Zoomander  Volt        Swishtail   Wind
#
# A shot against a type you beat is 6% more likely to go in. A shot against
# the type that beats you is 6% less likely. Every other matchup is even.
# Evolved forms keep their base type, and created creatures take the type of
# the species they were built from.
#
# Same rule for everyone: the CPU gets the same edge (and the same weakness),
# and its shot picking sees the same numbers you do. Nothing stacks: it's one
# flat edge per shot.
#
# Where you see it: your type and your bench's types in the Coach Center, the
# type on each battle card, a scouting line at tip-off, and a note on every
# shot that had an edge.
#
# How it plugs in: this file wraps make_chance(), resolve_possession(),
# persona_line(), battle_card() and hub_card() from app.R. Take this file away
# and every matchup is even again.
# ============================================================

TM_WHEEL <- c("Fire", "Ice", "Water", "Earth", "Volt", "Wind")   # each beats the next; Wind beats Fire
TM_TYPES <- c(Blazehoop = "Fire", Glasshog = "Ice", Rimrattler = "Water",
              Dunkadon = "Earth", Zoomander = "Volt", Swishtail = "Wind")
TM_EDGE  <- 0.06

tm_beats  <- function(a, b) {
  i <- match(a, TM_WHEEL)
  !is.na(i) && identical(TM_WHEEL[[i %% length(TM_WHEEL) + 1]], b)
}
tm_beats_what <- function(t) { i <- match(t, TM_WHEEL); if (is.na(i)) NA else TM_WHEEL[[i %% length(TM_WHEEL) + 1]] }
tm_weak_to    <- function(t) { i <- match(t, TM_WHEEL); if (is.na(i)) NA else TM_WHEEL[[(i - 2) %% length(TM_WHEEL) + 1]] }

tm_type <- function(cr) {
  if (is.null(cr)) return(NA)
  if (!is.null(cr$type) && cr$type %in% TM_WHEEL) return(cr$type)
  k <- kind_of(cr)
  if (is.null(k) || !(k %in% names(TM_TYPES))) k <- ev_call("evo_base_of", k, k)   # an evolved form (evolutions.R)
  if (is.null(k) || !(k %in% names(TM_TYPES))) return(NA)
  unname(TM_TYPES[[k]])
}

# +6% against a type you beat, -6% against the type that beats you
tm_edge <- function(att, def) {
  a <- tm_type(att); d <- tm_type(def)
  if (is.na(a) || is.na(d)) return(0)
  if (tm_beats(a, d)) TM_EDGE else if (tm_beats(d, a)) -TM_EDGE else 0
}

tm_blurb <- function(t) {
  if (is.na(t)) return("")
  sprintf("%s type (beats %s, weak to %s)", t, tm_beats_what(t), tm_weak_to(t))
}

# ---- Wraps (each only once) ------------------------------------------------
if (!isTRUE(attr(make_chance, "tm_wrapped"))) {
  tm_base_chance <- make_chance
  make_chance <- function(attacker, defender, move) {
    tm_base_chance(attacker, defender, move) + tryCatch(tm_edge(attacker, defender), error = function(e) 0)
  }
  attr(make_chance, "tm_wrapped") <- TRUE
}

# A note on any shot that had an edge, like the strength note
if (!isTRUE(attr(resolve_possession, "tm_wrapped"))) {
  tm_base_possession <- resolve_possession
  resolve_possession <- function(att, def, off_move, def_move) {
    r <- tm_base_possession(att, def, off_move, def_move)
    tryCatch({
      e <- tm_edge(att, def)
      if (!is.na(r$made %||% NA) && e != 0)
        r$msg <- paste(r$msg, sprintf("(Type %s: %s vs %s %+.0f%%)", if (e > 0) "edge" else "gap",
                                      tm_type(att), tm_type(def), e * 100))
      r
    }, error = function(e) r)
  }
  attr(resolve_possession, "tm_wrapped") <- TRUE
}

# At tip-off: what type they are
if (!isTRUE(attr(persona_line, "tm_wrapped"))) {
  tm_base_persona <- persona_line
  persona_line <- function(cr) {
    out <- tm_base_persona(cr)
    t <- tryCatch(tm_type(cr), error = function(e) NA)
    if (is.na(t)) return(out)
    c(out, sprintf("%s is a %s.", cr$name, tm_blurb(t)))
  }
  attr(persona_line, "tm_wrapped") <- TRUE
}

# The type on each battle card
if (!isTRUE(attr(battle_card, "tm_wrapped"))) {
  tm_base_battle_card <- battle_card
  battle_card <- function(cr, ...) {
    card <- tm_base_battle_card(cr, ...)
    t <- tryCatch(tm_type(cr), error = function(e) NA)
    if (is.na(t)) return(card)
    tagAppendChild(card, div(class = "stats", sprintf("Type: %s", t)))
  }
  attr(battle_card, "tm_wrapped") <- TRUE
}

# Your type, your bench's types and the wheel, in the Coach Center
if (!isTRUE(attr(hub_card, "tm_wrapped"))) {
  tm_base_hub_card <- hub_card
  hub_card <- function(p) {
    card <- tm_base_hub_card(p)
    t <- tryCatch(tm_type(p), error = function(e) NA)
    if (is.na(t)) return(card)
    bench <- vapply(p$bench %||% list(), function(b) {
      bt <- tryCatch(tm_type(b), error = function(e) NA)
      if (is.na(bt)) b$name else sprintf("%s (%s)", b$name, bt)
    }, "")
    tagAppendChild(card, tagList(
      div(class = "stats", sprintf("Type: %s", tm_blurb(t))),
      if (length(bench)) div(class = "stats", sprintf("Bench types: %s", paste(bench, collapse = ", "))),
      div(class = "stats", "Type wheel: Fire > Ice > Water > Earth > Volt > Wind > Fire (+6% on shots against the type you beat)")))
  }
  attr(hub_card, "tm_wrapped") <- TRUE
}
