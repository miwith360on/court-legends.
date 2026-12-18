# ============================================================
# Court Legends  -  Hall of Fame (its own module)
#
# After a big career, retire a legend's jersey. Its banner hangs in the Coach
# Center for good, with its record, best games and trophies.
#
#   Who can retire:  a bench creature at Lv 25 or higher, or with 100 career
#                    wins. Your active creature carries your coins and gear, so
#                    make someone else active first.
#   What it costs:   the creature leaves your squad for good (that frees a squad
#                    spot). You confirm before it happens.
#   The banner:      jersey number (its level when it retired), its stats, its
#                    career record, its 3 best wins and its trophies (league
#                    titles, full evolution, 100 wins).
#
# Career stats are kept per creature from the day this file is added, in every
# game it plays (1v1, 2v2 and league). Older games before that weren't kept per
# creature, so a banner says when its stats start.
#
# How it plugs in: this file wraps finish_battle() from app.R (and
# lg_after_battle() from league.R, for titles), and hf_server() draws the Hall
# of Fame card in the Coach Center. Take this file away and the banners stay in
# the save, just out of sight.
# ============================================================

HF_LEVEL <- 25    # retire at this level or higher...
HF_WINS  <- 100   # ...or after this many career wins
HF_BEST  <- 3     # best games kept per creature

# The Hall of Fame belongs to the coach, so it stays put when you swap creatures
COACH_FIELDS <- unique(c(COACH_FIELDS, "hof"))

hf_today <- function() format(Sys.Date(), "%b %d, %Y")

hf_career <- function(cr) {
  c <- cr$hf_career
  if (!is.list(c)) c <- list(games = 0, wins = 0, losses = 0, points = 0, best = list(), titles = 0, since = hf_today())
  c
}

# One finished game, for the creature that played it
hf_record_game <- function(p, cpu, won) {
  c <- hf_career(p)
  c$games  <- c$games + 1
  if (won) c$wins <- c$wins + 1 else c$losses <- c$losses + 1
  c$points <- c$points + (p$points %||% 0)
  if (won) {
    g <- list(pts = p$points %||% 0, opp_pts = cpu$points %||% 0, opp = cpu$name %||% "?",
              lv = cpu$level %||% 1, margin = (p$points %||% 0) - (cpu$points %||% 0), day = hf_today())
    best <- c(c$best %||% list(), list(g))
    o <- order(-vapply(best, function(x) x$margin, 0), -vapply(best, function(x) x$lv, 0))
    c$best <- best[head(o, HF_BEST)]
  }
  p$hf_career <- c
  p
}

hf_trophies <- function(cr) {
  c <- hf_career(cr)
  t <- character(0)
  if ((c$titles %||% 0) > 0) t <- c(t, sprintf("League champion x%d", c$titles))
  if (ev_call("evo_stage", 0L, cr) >= 2) t <- c(t, "Fully evolved")
  if ((c$wins %||% 0) >= HF_WINS) t <- c(t, sprintf("%d career wins", HF_WINS))
  t
}

hf_can_retire <- function(cr) (cr$level %||% 1) >= HF_LEVEL || (hf_career(cr)$wins %||% 0) >= HF_WINS

# The banner that hangs in the Coach Center
hf_banner_of <- function(cr, taken) {
  no <- cr$level %||% 1
  while (no %in% taken) no <- no + 1
  list(no = no, name = cr$name, species = kind_of(cr), level = cr$level,
       shooting = cr$shooting, speed = cr$speed, defense = cr$defense, stamina = cr$max_stamina,
       career = hf_career(cr), trophies = hf_trophies(cr), retired = hf_today())
}

hf_retire <- function(p, i) {
  if (i < 1 || i > length(p$bench)) return(p)
  cr <- p$bench[[i]]
  taken <- vapply(p$hof %||% list(), function(b) as.numeric(b$no %||% 0), 0)
  p$hof <- c(p$hof %||% list(), list(hf_banner_of(cr, taken)))
  p$bench <- p$bench[-i]
  p
}

# ---- Wraps (each only once) ----------------------------------------------------
if (!isTRUE(attr(finish_battle, "hf_wrapped"))) {
  hf_base_finish <- finish_battle
  finish_battle <- function(p, cpu, won) {
    p <- tryCatch(hf_record_game(p, cpu, won), error = function(e) p)
    hf_base_finish(p, cpu, won)
  }
  attr(finish_battle, "hf_wrapped") <- TRUE
}

# A league title goes on the career of the creature that won the Final
if (exists("lg_after_battle", mode = "function") && !isTRUE(attr(lg_after_battle, "hf_wrapped"))) {
  hf_base_lg_after <- lg_after_battle
  lg_after_battle <- function(p, game, cpu, won) {
    before <- p$league$titles %||% 0
    out <- hf_base_lg_after(p, game, cpu, won)
    tryCatch({
      if ((out$p$league$titles %||% 0) > before) {
        c <- hf_career(out$p); c$titles <- (c$titles %||% 0) + 1; out$p$hf_career <- c
      }
      out
    }, error = function(e) out)
  }
  attr(lg_after_battle, "hf_wrapped") <- TRUE
}

# ---- The Coach Center card -------------------------------------------------------
hf_banner_ui <- function(b) {
  c <- b$career
  best <- vapply(c$best %||% list(), function(g)
    sprintf("%d-%d over %s (Lv %d), %s", g$pts, g$opp_pts, g$opp, g$lv, g$day), "")
  div(class = "shop-item", style = "border-left:4px solid #f2c14e; padding-left:10px",
      div(div(class = "name", sprintf("No. %d  %s", b$no, toupper(b$name))),
          div(class = "desc", sprintf("%s  |  Retired at Lv %d on %s  |  SHT %d | SPD %d | DEF %d | STA %d",
                                      b$species, b$level, b$retired, b$shooting, b$speed, b$defense, b$stamina)),
          div(class = "desc", sprintf("Career: %d-%d in %d games, %d points (since %s)",
                                      c$wins, c$losses, c$games, c$points, c$since)),
          if (length(best)) div(class = "desc", paste("Best games:", paste(best, collapse = "; "))),
          div(class = "desc", sprintf("Trophies: %s", if (length(b$trophies)) paste(b$trophies, collapse = ", ") else "none"))))
}

hf_server <- function(input, output, rv) {
  rv$hf_pick <- NULL

  output$hf_card <- renderUI({
    p <- rv$player
    req(p)
    banners <- p$hof %||% list()
    ready <- which(vapply(p$bench %||% list(), hf_can_retire, TRUE))
    pick <- rv$hf_pick
    confirm <- if (!is.null(pick) && pick$i <= length(p$bench) && identical(p$bench[[pick$i]]$name, pick$name)) {
      cr <- p$bench[[pick$i]]
      div(class = "card", style = "border-color:#f2c14e",
          div(class = "stats", sprintf("Retire %s's jersey? %s leaves your squad for good and its banner goes up here.",
                                       cr$name, cr$name)),
          actionButton("hf_yes", sprintf("Retire %s", cr$name), class = "btn-sig"),
          actionButton("hf_no", "Keep playing", class = "btn-quiet"))
    }
    div(class = "card", style = "border-color:#f2c14e",
        div(class = "who", style = "color:#f2c14e", sprintf("Hall of Fame  |  %d banner%s", length(banners),
                                                           if (length(banners) == 1) "" else "s")),
        if (!length(banners)) div(class = "stats", "No retired jerseys yet.")
        else lapply(rev(banners), hf_banner_ui),
        if (length(ready)) lapply(ready, function(i) {
          cr <- p$bench[[i]]; c <- hf_career(cr)
          div(class = "shop-item",
              div(div(class = "name", sprintf("%s  Lv %d", cr$name, cr$level)),
                  div(class = "desc", sprintf("Ready for the Hall of Fame. Career %d-%d (since %s)", c$wins, c$losses, c$since))),
              tags$button(class = "btn btn-quiet", "Retire jersey",
                          onclick = sprintf("Shiny.setInputValue('hf_pick', %d, {priority:'event'})", i)))
        }),
        confirm,
        div(class = "stats", sprintf("A bench creature can retire at Lv %d or after %d career wins.", HF_LEVEL, HF_WINS)))
  })

  observeEvent(input$hf_pick, {
    p <- rv$player
    i <- suppressWarnings(as.integer(input$hf_pick))
    if (is.null(p) || is.na(i) || i < 1 || i > length(p$bench) || !hf_can_retire(p$bench[[i]])) return()
    rv$hf_pick <- list(i = i, name = p$bench[[i]]$name)
  })
  observeEvent(input$hf_no, rv$hf_pick <- NULL)
  observeEvent(input$hf_yes, {
    p <- rv$player; pick <- rv$hf_pick
    rv$hf_pick <- NULL
    if (is.null(p) || is.null(pick) || pick$i > length(p$bench)) return()
    if (!identical(p$bench[[pick$i]]$name, pick$name) || !hf_can_retire(p$bench[[pick$i]])) return()
    p <- hf_retire(p, pick$i)
    rv$player <- p
    save_game(p)
  })
}
