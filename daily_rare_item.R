# ============================================================
# Court Legends  -  Gear shop upgrade: daily rare item (its own module)
#
# The Gear shop stays the same, plus two things at the top:
#   1. Quick buy: Gatorade x1 or x5 in one tap.
#   2. One rare item a day. You can buy one rare item per day.
#
# The rare items (one shows up each day):
#   Extra stamina     +10 max stamina for the active creature, for good.
#   Move scroll       one move lesson for the active creature (loadouts.R).
#                     Learn the move on the Loadout screen.
#   Lucky headband    the active creature WEARS it. The first miss of every
#                     game rolls in anyway. One per creature.
#   Hot hand charm    the active creature wears it. It catches fire after
#                     2 threes in a row instead of 3 (on_fire.R). One per creature.
#   Scouting report   yours for good: at tip-off you see the other side's
#                     moves, signature move and defense specialty.
#
# A new item shows up every morning at 8 AM your time, not at midnight, so if
# the shop ever closes at night you never miss a day's item. The Move scroll
# only shows up when loadouts.R is loaded, and the Hot hand charm only when
# on_fire.R is loaded.
#
# The CPU never buys items, same as gear: they're coach rewards for coins you
# earned. The Lucky headband only saves one miss a game, so it can't stack.
#
# How it plugs in: dr_server() adds the shop box and its buttons, and this file
# wraps resolve_possession() (the headband), persona_line() (the scouting
# report), hub_card() and battle_card() (showing what a creature wears).
# ============================================================

DR_RESET_HOUR <- 8   # the day's item changes at 8 AM local time

DR_ITEMS <- list(
  stamina  = list(name = "Extra stamina",   price = 250,
                  desc = "+10 max stamina for your active creature, for good"),
  scroll   = list(name = "Move scroll",     price = 300,
                  desc = "One new move lesson for your active creature. Learn it on the Loadout screen."),
  headband = list(name = "Lucky headband",  price = 200,
                  desc = "Your active creature wears it: the first miss of every game rolls in anyway"),
  charm    = list(name = "Hot hand charm",  price = 250,
                  desc = "Your active creature wears it: on fire after 2 threes in a row instead of 3"),
  scout    = list(name = "Scouting report", price = 300,
                  desc = "Yours for good: see the other side's moves before tip-off")
)
DR_STAMINA <- 10
DR_QUICK   <- c(1, 5)   # quick-buy Gatorade amounts

# Saved with the coach, so they stay put when you swap creatures
COACH_FIELDS <- unique(c(COACH_FIELDS, "dr_day", "dr_scout"))

# ---- The day -----------------------------------------------------------------
# The player's local time (living_world.R if it loaded, else the browser's offset)
dr_local <- function(rv) {
  t <- lw_call("lw_now", NULL, rv)
  if (!is.null(t)) return(as.POSIXct(t))
  tz <- suppressWarnings(as.numeric(rv$tz %||% 0))
  if (!length(tz) || !is.finite(tz)) tz <- 0
  as.POSIXct(as.numeric(Sys.time()) - tz * 60, origin = "1970-01-01", tz = "UTC")
}
# The shop day: before 8 AM it's still yesterday's item
dr_day <- function(rv) format(dr_local(rv) - DR_RESET_HOUR * 3600, "%Y-%m-%d", tz = "UTC")

dr_pool <- function() {
  k <- names(DR_ITEMS)
  if (!isTRUE(get0("LO_ON", ifnotfound = FALSE))) k <- setdiff(k, "scroll")
  if (!exists("of_need", mode = "function")) k <- setdiff(k, "charm")
  k
}
# Same item for everyone on a given day, mixed up so it isn't a plain rotation
dr_item_of <- function(day) {
  pool <- dr_pool()
  d <- as.numeric(as.Date(day))
  pool[[((d * 7919 + 104729) %% 9973) %% length(pool) + 1]]
}

# Why the active creature can't take this item right now, or NULL if it can
dr_blocker <- function(p, k, rv) {
  if (identical(p$dr_day, dr_day(rv))) return("You bought today's rare item. A new one comes at 8 AM.")
  it <- DR_ITEMS[[k]]
  if ((p$coins %||% 0) < it$price) return(sprintf("You need %d coins.", it$price))
  if (k == "headband" && isTRUE(p$dr_headband)) return(sprintf("%s already wears a Lucky headband.", p$name))
  if (k == "charm" && isTRUE(p$hot_hand)) return(sprintf("%s already wears a Hot hand charm.", p$name))
  if (k == "scout" && isTRUE(p$dr_scout)) return("You already have the Scouting report.")
  if (k == "scroll" && !length(lo_call("lo_learnable", character(0), p)))
    return(sprintf("%s already knows every move.", p$name))
  NULL
}

dr_buy <- function(p, k, rv) {
  it <- DR_ITEMS[[k]]
  p$coins <- p$coins - it$price
  p$dr_day <- dr_day(rv)
  msg <- switch(k,
    stamina  = { p$max_stamina <- p$max_stamina + DR_STAMINA; p$stamina <- p$max_stamina
                 sprintf("%s drinks the Extra stamina. Max stamina +%d (now %d).", p$name, DR_STAMINA, p$max_stamina) },
    scroll   = { p$lo_bought <- (p$lo_bought %||% 0) + 1
                 sprintf("%s reads the Move scroll. A new move lesson is ready on the Loadout screen.", p$name) },
    headband = { p$dr_headband <- TRUE
                 sprintf("%s puts on the Lucky headband.", p$name) },
    charm    = { p$hot_hand <- TRUE
                 sprintf("%s puts on the Hot hand charm. Two threes in a row now sets it on fire.", p$name) },
    scout    = { p$dr_scout <- TRUE
                 "The Scouting report is yours. You'll see their moves at every tip-off." })
  list(p = p, msg = msg)
}

# What a creature wears, as text
dr_worn <- function(cr) {
  w <- c(if (isTRUE(cr$dr_headband)) "Lucky headband", if (isTRUE(cr$hot_hand)) "Hot hand charm")
  if (length(w)) paste("Wearing:", paste(w, collapse = ", ")) else NULL
}

# ---- Lucky headband: the first miss of each game rolls in ---------------------
dr_shot_pts <- function(cr, off_move) {
  if (identical(off_move, "Sig")) return(sig_moves[[kind_of(cr)]]$pts %||% 0)
  lm <- lo_call("lo_move", NULL, off_move)
  if (!is.null(lm)) return(lm$pts %||% 0)
  moves[[off_move]]$pts %||% 0
}
dr_lucky <- function(before, r, off_move) {
  a <- r$att
  if (is.null(a) || !isTRUE(a$dr_headband)) return(r)
  used <- isTRUE(a$dr_lucky_used)
  if ((before$points %||% 0) < (a$dr_mark %||% 0)) used <- FALSE   # a new game
  if (!used && identical(r$made, FALSE) && !isTRUE(r$stolen)) {
    pts <- dr_shot_pts(before, off_move)
    a$points <- (a$points %||% 0) + pts
    r$made <- TRUE
    r$oreb <- FALSE
    used <- TRUE
    r$msg <- paste(r$msg, sprintf("But %s's Lucky headband! The miss rolls around and drops in. +%d", a$name, pts))
  }
  a$dr_lucky_used <- used
  a$dr_mark <- a$points %||% 0
  r$att <- a
  r
}

if (!isTRUE(attr(resolve_possession, "dr_wrapped"))) {
  dr_base_possession <- resolve_possession
  resolve_possession <- function(att, def, off_move, def_move) {
    r <- dr_base_possession(att, def, off_move, def_move)
    tryCatch(dr_lucky(att, r, off_move), error = function(e) r)
  }
  attr(resolve_possession, "dr_wrapped") <- TRUE
}

# ---- Scouting report: their moves at tip-off ----------------------------------
dr_scout_line <- function(cr) {
  mv <- lo_call("lo_carry", c("Jumper", "Three", "Drive", "Sig"), cr)
  sg <- sig_moves[[kind_of(cr)]]
  names_ <- vapply(mv, function(m) if (identical(m, "Sig")) sprintf("%s (signature: %s)", sg$name, sg$desc) else m, "")
  out <- sprintf("Scouting report: %s's moves are %s.", cr$name, paste(names_, collapse = ", "))
  k <- ds_call("ds_active", NULL, cr)   # defense_specialists.R
  if (!is.null(k)) out <- paste0(out, sprintf(" Defense specialty: %s.", get0("DS_SPECIALISTS", ifnotfound = list())[[k]]$name %||% k))
  out
}
dr_player_now <- function() {
  s <- shiny::getDefaultReactiveDomain()
  f <- if (!is.null(s)) s$userData$dr_player else NULL
  if (is.function(f)) shiny::isolate(f()) else NULL
}
if (!isTRUE(attr(persona_line, "dr_wrapped"))) {
  dr_base_persona <- persona_line
  persona_line <- function(cr) {
    out <- dr_base_persona(cr)
    p <- tryCatch(dr_player_now(), error = function(e) NULL)
    if (!isTRUE(p$dr_scout)) return(out)
    c(out, tryCatch(dr_scout_line(cr), error = function(e) NULL))
  }
  attr(persona_line, "dr_wrapped") <- TRUE
}

# ---- Show what a creature wears -----------------------------------------------
if (!isTRUE(attr(battle_card, "dr_wrapped"))) {
  dr_base_battle_card <- battle_card
  battle_card <- function(cr, ...) {
    card <- dr_base_battle_card(cr, ...)
    w <- dr_worn(cr)
    if (is.null(w)) card else tagAppendChild(card, div(class = "stats", w))
  }
  attr(battle_card, "dr_wrapped") <- TRUE
}
if (!isTRUE(attr(hub_card, "dr_wrapped"))) {
  dr_base_hub_card <- hub_card
  hub_card <- function(p) {
    card <- dr_base_hub_card(p)
    w <- c(dr_worn(p), if (isTRUE(p$dr_scout)) "Scouting report: on")
    if (!length(w)) card else tagAppendChild(card, div(class = "stats", paste(w, collapse = "  |  ")))
  }
  attr(hub_card, "dr_wrapped") <- TRUE
}

# ---- The shop box --------------------------------------------------------------
dr_server <- function(input, output, rv) {
  session <- shiny::getDefaultReactiveDomain()
  if (!is.null(session)) session$userData$dr_player <- function() rv$player
  rv$dr_msg <- NULL
  observeEvent(rv$stage, rv$dr_msg <- NULL)   # a fresh shop visit starts with no old message

  output$dr_shop <- renderUI({
    p <- rv$player
    req(p)
    rv$tz                                   # redraw if the clock's offset arrives
    invalidateLater(60 * 1000)              # and once a minute, for the 8 AM change
    day <- dr_day(rv)
    k   <- dr_item_of(day)
    it  <- DR_ITEMS[[k]]
    why <- dr_blocker(p, k, rv)
    buy <- actionButton("dr_buy", sprintf("Buy (%d coins)", it$price), class = "btn-sig")
    if (!is.null(why)) buy$attribs$disabled <- "disabled"
    quick <- lapply(DR_QUICK, function(n) {
      b <- actionButton(paste0("dr_quick_", n), sprintf("Gatorade x%d (%d coins)", n, n * SHOP$drink$price))
      if ((p$coins %||% 0) < n * SHOP$drink$price) b$attribs$disabled <- "disabled"
      b
    })
    div(class = "card",
        div(class = "who", "Quick buy"),
        div(quick, span(class = "stats", sprintf("  You have %d Gatorades.", p$drinks %||% 0))),
        div(class = "who", style = "margin-top:10px", "Today's rare item"),
        div(class = "shop-item",
            div(div(class = "name", it$name), div(class = "desc", it$desc)),
            div(buy)),
        if (!is.null(why)) div(class = "stats", why),
        if (!is.null(rv$dr_msg)) div(class = "stats", rv$dr_msg),
        div(class = "stats", "One rare item a day. A new one shows up at 8 AM."))
  })

  observeEvent(input$dr_buy, {
    p <- rv$player
    if (is.null(p)) return()
    k <- dr_item_of(dr_day(rv))
    if (!is.null(dr_blocker(p, k, rv))) return()
    b <- dr_buy(p, k, rv)
    rv$player <- b$p
    rv$dr_msg <- b$msg
    save_game(b$p)
  })

  lapply(DR_QUICK, function(n) {
    observeEvent(input[[paste0("dr_quick_", n)]], {
      p <- rv$player
      cost <- n * SHOP$drink$price
      if (is.null(p) || (p$coins %||% 0) < cost) return()
      p$coins  <- p$coins - cost
      p$drinks <- (p$drinks %||% 0) + n
      rv$player <- p
      rv$dr_msg <- sprintf("Bought %d Gatorade%s.", n, if (n == 1) "" else "s")
      save_game(p)
    })
  })
}
