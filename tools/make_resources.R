# Generates the three downloadable PDFs for the MindSpark website.
# Run:   Rscript tools/make_resources.R   (from the mindspark-website folder)
# Output goes to resources/
#
# Canvas: x = 0..10, y = 0..14 (A4 portrait, 1 unit ~ 0.83 cm)

dir.create("resources", showWarnings = FALSE)

NAVY   <- "#12263f"   # club navy, used for white pieces
MAROON <- "#7b1e26"   # dark red, used for black pieces
LIGHT  <- "#f0d9b5"   # light board squares
DARK   <- "#b58863"   # dark board squares

FILES <- c("a", "b", "c", "d", "e", "f", "g", "h")

new_page <- function() {
  plot.new()
  plot.window(xlim = c(0, 10), ylim = c(0, 14))
  par(xpd = NA)
}

# Draw one chess board with its bottom-left corner at (x0, y0).
# `pieces`: named vector, names = squares like "g1", values = piece letters.
# UPPERCASE = white piece, lowercase = black piece. s = square size.
draw_board <- function(pieces, title, caption, x0, y0, s = 0.55) {

  for (f in 1:8) {
    for (r in 1:8) {
      fill <- if ((f + r) %% 2 == 0) DARK else LIGHT
      rect(x0 + (f - 1) * s, y0 + (r - 1) * s,
           x0 + f * s,       y0 + r * s,
           col = fill, border = "#8a6a4b", lwd = 0.5)
    }
  }

  # coordinates
  for (f in 1:8) {
    text(x0 + (f - 0.5) * s, y0 - 0.28, FILES[f], cex = 0.5, col = "#555555")
    text(x0 - 0.28, y0 + (f - 0.5) * s, as.character(f), cex = 0.5, col = "#555555")
  }

  # pieces: white = navy CAPITALS, black = maroon lower-case
  for (sq in names(pieces)) {
    f <- match(substr(sq, 1, 1), FILES)
    r <- as.integer(substr(sq, 2, 2))
    pc <- pieces[[sq]]
    is_white <- pc == toupper(pc)
    text(x0 + (f - 0.5) * s, y0 + (r - 0.48) * s, pc,
         cex = 0.95, font = 2,
         col = if (is_white) NAVY else MAROON)
  }

  # title above, caption below
  text(x0 + 4 * s, y0 + 8 * s + 0.4, title, cex = 0.8, font = 2, col = NAVY)
  if (!missing(caption) && nzchar(caption)) {
    text(x0 + 4 * s, y0 - 0.6, caption, cex = 0.55, col = "#555555")
  }
}

# Board positions: named vector = square -> piece letter.
# All solutions were checked by hand (see the answer key at the bottom).

p1 <- c(g1 = "K", e1 = "R", a2 = "P", b2 = "P", f2 = "P", g2 = "P", h2 = "P",
        g8 = "k", f7 = "p", g7 = "p", h7 = "p")                # 1.Re8#
p2 <- c(g1 = "K", d1 = "Q", a2 = "P", b2 = "P", c2 = "P", f2 = "P", g2 = "P", h2 = "P",
        g8 = "k", f7 = "p", g7 = "p", h7 = "p")                # 1.Qd8#
p3 <- c(f6 = "K", a1 = "R", f8 = "k")                          # 1.Ra8#
p4 <- c(g1 = "K", d1 = "Q", e1 = "R", a2 = "P", b2 = "P", f2 = "P", g2 = "P", h2 = "P",
        g8 = "k", d8 = "q", f7 = "p", g7 = "p", h7 = "p")      # 1.Qxd8#
p5 <- c(g1 = "K", a5 = "R", b1 = "R", d8 = "k")                # 1.Ra7! 2.Rb8#
p6 <- c(g1 = "K", a1 = "R", b2 = "R", d8 = "k")                # 1.Rb7! 2.Ra8#

S <- 0.55  # square size: each board is 8*S = 4.4 units wide/tall

# ============================================================
# PDF 1 - Beginner chess puzzles (2 pages)
# ============================================================
pdf("resources/mindspark-chess-puzzles.pdf", width = 8.27, height = 11.69, onefile = TRUE)
par(mar = c(0, 0, 0, 0))

new_page()
text(5, 13.7, "MindSpark Chess & Scrabble Club", cex = 0.85, font = 2, col = NAVY)
text(5, 13.2, "Beginner chess puzzles: mate in one and mate in two", cex = 1.15, font = 2, col = NAVY)
text(5, 12.75, "Find the move that wins the game! White moves first in every puzzle.", cex = 0.7, col = "#333333")
text(5, 12.5, "White pieces are navy CAPITALS, black pieces are dark-red lower-case.", cex = 0.6, col = "#555555")

draw_board(p1, "Puzzle 1 - Mate in one", "A rook check on the back rank. Why can't the king escape?", 0.7, 7.6, S)
draw_board(p2, "Puzzle 2 - Mate in one", "The queen has a square where the king cannot catch her.", 5.3, 7.6, S)
draw_board(p3, "Puzzle 3 - Mate in one", "Your king is opposite theirs - the rook finishes the job.", 0.7, 2.0, S)
draw_board(p4, "Puzzle 4 - Mate in one", "Black's best piece can be captured - with check!", 5.3, 2.0, S)
text(5, 0.4, "MindSpark Chess & Scrabble Club - mindsparkchessacademy@gmail.com", cex = 0.6, col = "#777777")

new_page()
text(5, 13.7, "Mate in two: the ladder", cex = 1.15, font = 2, col = NAVY)
text(5, 13.25, "One rook takes away a whole rank, the other delivers mate. Learn this pattern!", cex = 0.7, col = "#333333")

draw_board(p5, "Puzzle 5 - Mate in two", "First cut the king off from the 7th rank...", 0.7, 7.6, S)
draw_board(p6, "Puzzle 6 - Mate in two", "The same ladder from the other side.", 5.3, 7.6, S)

text(0.7, 6.4, "Solutions", cex = 1.0, font = 2, col = NAVY, adj = 0)
solutions <- c(
  "1. 1.Re8# - the back-rank mate. Black's own pawns block every escape square.",
  "2. 1.Qd8# - the same idea, delivered by the queen.",
  "3. 1.Ra8# - kings 'in opposition': your king covers the escape squares.",
  "4. 1.Qxd8# - take the queen with check; nothing recaptures.",
  "5. 1.Ra7! (any king move) 2.Rb8#. The rook on the 7th rank and the rook on",
  "    the 8th take turns - this 'ladder' wins every two-rook endgame.",
  "6. 1.Rb7! (any king move) 2.Ra8#. The ladder again, from the other side."
)
for (i in seq_along(solutions)) {
  text(0.7, 5.9 - (i - 1) * 0.45, solutions[i], cex = 0.7, col = "#333333", adj = 0)
}
text(5, 0.4, "MindSpark Chess & Scrabble Club - mindsparkchessacademy@gmail.com", cex = 0.6, col = "#777777")

dev.off()

# ============================================================
# PDF 2 - Scrabble two-letter word list (Collins / CSW - the
# international word list used in Kenya)
# ============================================================
groups <- list(
  A = c("AA","AB","AD","AE","AG","AH","AI","AL","AM","AN","AR","AS","AT","AW","AX","AY"),
  B = c("BA","BE","BI","BO","BY"),
  C = "CH",
  D = c("DA","DE","DI","DO"),
  E = c("EA","ED","EE","EF","EH","EL","EM","EN","ER","ES","ET","EW","EX"),
  F = c("FA","FE","FY"),
  G = c("GI","GO","GU"),
  H = c("HA","HE","HI","HM","HO"),
  I = c("ID","IF","IN","IO","IS","IT"),
  J = c("JA","JO"),
  K = c("KA","KI","KO","KY"),
  L = c("LA","LI","LO"),
  M = c("MA","ME","MI","MM","MO","MU","MY"),
  N = c("NA","NE","NO","NU","NY"),
  O = c("OB","OD","OE","OF","OH","OI","OK","OM","ON","OO","OP","OR","OS","OU","OW","OX","OY"),
  P = c("PA","PE","PI","PO"),
  Q = "QI",
  R = "RE",
  S = c("SH","SI","SO","ST"),
  T = c("TA","TE","TI","TO"),
  U = c("UG","UH","UM","UN","UP","UR","US","UT"),
  W = c("WE","WO"),
  X = c("XI","XU"),
  Y = c("YA","YE","YO","YU"),
  Z = c("ZA","ZE","ZO")
)
stopifnot(sum(lengths(groups)) == 127)  # sanity check: Collins CSW has 127

pdf("resources/mindspark-scrabble-two-letter-words.pdf", width = 8.27, height = 11.69, onefile = TRUE)
par(mar = c(0, 0, 0, 0))
new_page()

text(5, 13.7, "MindSpark Chess & Scrabble Club", cex = 0.85, font = 2, col = MAROON)
text(5, 13.2, "The 127 two-letter Scrabble words", cex = 1.15, font = 2, col = MAROON)
text(5, 12.8, "Collins Official Scrabble Words - the word list used in Kenya and international play.", cex = 0.65, col = "#333333")
text(5, 12.55, "Learn these and your scores jump - two-letter words let you hook plays onto the board.", cex = 0.65, col = "#333333")

y <- 12.1
for (L in names(groups)) {
  words <- groups[[L]]
  text(0.8, y, paste0(L, " (" , length(words), ")"), cex = 0.72, font = 2, col = NAVY, adj = 0)
  text(2.4, y, paste(words, collapse = "  "), cex = 0.72, col = "#222222", adj = 0)
  y <- y - 0.40
}

tips <- c(
  "Study tips:  learn five letters a day and the whole list takes a month.",
  "Watch the odd ones: CH is the only word containing a C, and no word contains a V.",
  "Quiz each other at Saturday training - last one standing wins the rack."
)
y <- y - 0.5
for (t in tips) {
  text(0.8, y, t, cex = 0.68, col = "#333333", adj = 0)
  y <- y - 0.4
}
text(5, 0.4, "MindSpark Chess & Scrabble Club - mindsparkchessacademy@gmail.com", cex = 0.6, col = "#777777")
dev.off()

# ============================================================
# PDF 3 - Parent's guide to club sessions (2 pages)
# ============================================================
sections <- list(
  "Welcome!" = c(
    "Thank you for supporting your child in chess and Scrabble. This guide explains what",
    "a typical MindSpark session looks like, what to bring, and how you can help at home -",
    "even if you have never played either game yourself."
  ),
  "What a session looks like" = c(
    "- Arrival and register (10 min) - learners sign in; please collect them on time.",
    "- Group coaching (30 min) - a short lesson: openings, tactics, endgames or word lists.",
    "- Games (40 min) - learners play rated practice games; coaches walk the room.",
    "- Wrap-up (10 min) - puzzles of the day, homework, and prize-giving for the best game."
  ),
  "What to bring" = c(
    "- A labelled bottle of drinking water and a small snack.",
    "- A notebook and pencil - every learner keeps a game record and puzzle book.",
    "- Warm clothing for morning sessions - halls can be cold early.",
    "- Everything else (boards, clocks, tiles) is provided by the club."
  ),
  "How to support a young player at home" = c(
    "- Ask them to teach YOU one thing they learned. Teaching is the best revision.",
    "- Play casual games at home - losing to a parent is a safe way to learn to lose.",
    "- Five minutes of chess puzzles or Scrabble words a day beats one long session.",
    "- Praise effort and good decisions, not only wins. Rating points will follow.",
    "- Keep the Saturday session sacred - regular attendance matters more than talent."
  ),
  "Safeguarding" = c(
    "Every coach and volunteer is vetted, and a designated Safeguarding Lead attends all",
    "sessions. If you ever have a concern, contact us directly - by phone, email or in",
    "person. Concerns are taken seriously and handled confidentially."
  ),
  "Stay in touch" = c(
    "Email: mindsparkchessacademy@gmail.com",
    "X (Twitter): @Mindspark_chess",
    "We send term calendars and event updates through the club WhatsApp groups."
  )
)

page1 <- sections[c("Welcome!", "What a session looks like", "What to bring")]
page2 <- sections[c("How to support a young player at home", "Safeguarding", "Stay in touch")]

draw_guide_page <- function(content, start_y) {
  y <- start_y
  for (title in names(content)) {
    text(0.8, y, title, cex = 0.95, font = 2, col = MAROON, adj = 0)
    y <- y - 0.6
    for (line in content[[title]]) {
      text(1.1, y, line, cex = 0.72, col = "#333333", adj = 0)
      y <- y - 0.45
    }
    y <- y - 0.4
  }
}

pdf("resources/mindspark-parents-guide.pdf", width = 8.27, height = 11.69, onefile = TRUE)
par(mar = c(0, 0, 0, 0))

new_page()
text(5, 13.7, "MindSpark Chess & Scrabble Club", cex = 0.85, font = 2, col = NAVY)
text(5, 13.2, "A parent's guide to club sessions", cex = 1.15, font = 2, col = NAVY)
text(5, 12.75, "Page 1 of 2", cex = 0.55, col = "#999999")
draw_guide_page(page1, 12.0)
text(5, 0.5, "MindSpark Chess & Scrabble Club - mindsparkchessacademy@gmail.com", cex = 0.6, col = "#777777")

new_page()
text(5, 13.7, "A parent's guide to club sessions", cex = 1.15, font = 2, col = NAVY)
text(5, 13.25, "Page 2 of 2", cex = 0.55, col = "#999999")
draw_guide_page(page2, 12.7)
text(5, 1.2, "Asante for supporting your young player - we love seeing them grow!", cex = 0.8, font = 2, col = NAVY)
text(5, 0.5, "MindSpark Chess & Scrabble Club - mindsparkchessacademy@gmail.com", cex = 0.6, col = "#777777")

dev.off()

cat("Done. Files written:\n")
print(list.files("resources", full.names = TRUE))
