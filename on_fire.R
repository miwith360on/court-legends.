# ============================================================
# Court Legends  -  On fire (its own module)
#
# Hit 3 threes in a row and you're ON FIRE: you get the ball twice. Right after
# the third three you keep the ball for one bonus possession, then the streak
# starts over. It's still one move per turn, so the turn style stays the same.
#
#   What counts:   any made shot worth 3 or more: Three, Step-Back Three,
#                  Bank Shot and Deep Three.
#   What doesn't:  dunks, layups, drives and jumpers. Any shot that isn't a
#                  made three resets the streak, and so does a steal or a
#                  turnover. Resting doesn't reset it.
#   Who:           you and the CPU, by the same rule, in every mode
#                  (1v1, 2v2, the Game Boy look, league and roaming games).
#   No stacking:   catching fire resets the streak to 0, so the bonus trip
#                  can only start a new streak, never chain into another one.
#   Hot hand charm (a daily rare item, daily_rare_item.R): the creature
#                  wearing it needs only 2 threes in a row.
#
# How it plugs in: this file wraps resolve_possession() from app.R. The bonus
# trip uses the same "keep the ball" flag as an offensive rebound (r$oreb), so
# every game mode already knows what to do with it. Take this file away and
# the game plays exactly as before.
# ============================================================

OF_NEED       <- 3   # threes in a row to catch fire
OF_CHARM_NEED <- 2   # with the Hot hand charm

of_need <- function(cr) if (isTRUE(cr$hot_hand)) OF_CHARM_NEED else OF_NEED

# Points the shot was worth (0 for Rest or an unknown move)
of_shot_pts <- function(cr, off_move) {
  if (identical(off_move, "Sig")) return(sig_moves[[kind_of(cr)]]$pts %||% 0)
  lm <- lo_call("lo_move", NULL, off_move)   # a learned move (loadouts.R)
  if (!is.null(lm)) return(lm$pts %||% 0)
  moves[[off_move]]$pts %||% 0
}

# Update the shooter's streak after one possession and, on the third three,
# hand them the ball again.
of_after <- function(before, r, off_move) {
  a <- r$att
  if (is.null(a)) return(r)
  streak <- a$of_streak %||% 0
  # A new game: the score went back down, so last game's streak is gone
  if ((before$points %||% 0) < (a$of_mark %||% 0)) streak <- 0
  if (!identical(off_move, "Rest")) {
    hit_three <- isTRUE(r$made) && of_shot_pts(before, off_move) >= 3
    streak <- if (hit_three) streak + 1 else 0
    need <- of_need(a)
    if (hit_three && streak >= need) {
      streak <- 0
      r$oreb <- TRUE   # keep the ball for one more trip
      r$fire <- TRUE
      r$msg <- paste(r$msg, sprintf("%s is ON FIRE! %d threes in a row, so %s gets the ball again.",
                                    a$name, need, a$name))
    } else if (hit_three && streak == need - 1) {
      r$msg <- paste(r$msg, sprintf("(%s is heating up: one more three to catch fire.)", a$name))
    }
  }
  a$of_streak <- streak
  a$of_mark   <- a$points %||% 0
  r$att <- a
  r
}

# Wrap resolve_possession() once
if (!isTRUE(attr(resolve_possession, "of_wrapped"))) {
  of_base_possession <- resolve_possession
  resolve_possession <- function(att, def, off_move, def_move) {
    r <- of_base_possession(att, def, off_move, def_move)
    tryCatch(of_after(att, r, off_move), error = function(e) r)
  }
  attr(resolve_possession, "of_wrapped") <- TRUE
}
