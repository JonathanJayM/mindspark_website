# Generates the three downloadable PDFs for the MindSpark website.
# Run:   Rscript tools/make_resources.R   (from the mindspark-website folder)
# Output goes to resources/
#
# Chess workbook puzzle positions were verified with python-chess
# (tools/verify_puzzles.py): every mate-in-one has exactly one mating move,
# every mate-in-two forces mate, and every tactic's first move wins material.
#
# Canvas: x = 0..10, y = 0..14 (A4 portrait, 1 unit ~ 0.83 cm)

dir.create("resources", showWarnings = FALSE)

NAVY   <- "#12263f"   # club navy, used for white pieces
MAROON <- "#7b1e26"   # dark red, used for black pieces
LIGHT  <- "#f0d9b5"   # light board squares
DARK   <- "#b58863"   # dark board squares
DOTCOL <- "#1a7f37"   # green dots for "this piece can move here"

FILES <- c("a", "b", "c", "d", "e", "f", "g", "h")

new_page <- function() {
  plot.new()
  plot.window(xlim = c(0, 10), ylim = c(0, 14))
  par(xpd = NA)
}

footer <- function(col = "#777777") {
  text(5, 0.35, "MindSpark Chess & Scrabble Club - mindsparkchessacademy@gmail.com",
       cex = 0.6, col = col)
}

# Page heading: club name small on top, big title, optional subtitle.
header <- function(title, sub = NULL, col = NAVY) {
  text(5, 13.7, "MindSpark Chess & Scrabble Club", cex = 0.85, font = 2, col = col)
  text(5, 13.2, title, cex = 1.15, font = 2, col = col)
  if (!is.null(sub)) text(5, 12.8, sub, cex = 0.68, col = "#333333")
}

# Draw one chess board with its bottom-left corner at (x0, y0).
# `pieces`: named vector, names = squares like "g1", values = piece letters.
# UPPERCASE = white piece, lowercase = black piece. s = square size.
# `marks`: squares to mark with a dot (e.g. where a piece may move).
draw_board <- function(pieces, title = NULL, caption = NULL, x0, y0, s = 0.55,
                       marks = NULL) {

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
    text(x0 + (f - 0.5) * s, y0 - 0.2, FILES[f], cex = 0.42 * s / 0.55, col = "#555555")
    text(x0 - 0.2, y0 + (f - 0.5) * s, as.character(f), cex = 0.42 * s / 0.55, col = "#555555")
  }

  # destination squares
  for (sq in marks) {
    f <- match(substr(sq, 1, 1), FILES)
    r <- as.integer(substr(sq, 2, 2))
    points(x0 + (f - 0.5) * s, y0 + (r - 0.5) * s,
           pch = 16, cex = 0.5 * s / 0.55, col = DOTCOL)
  }

  # pieces: white = navy CAPITALS, black = maroon lower-case
  for (sq in names(pieces)) {
    f <- match(substr(sq, 1, 1), FILES)
    r <- as.integer(substr(sq, 2, 2))
    pc <- pieces[[sq]]
    is_white <- pc == toupper(pc)
    text(x0 + (f - 0.5) * s, y0 + (r - 0.48) * s, pc,
         cex = 0.95 * s / 0.55, font = 2,
         col = if (is_white) NAVY else MAROON)
  }

  # title above, caption lines below
  if (!is.null(title)) {
    text(x0 + 4 * s, y0 + 8 * s + 0.3, title, cex = 0.72 * s / 0.55, font = 2, col = NAVY)
  }
  if (!is.null(caption)) {
    yy <- y0 - 0.36
    for (line in caption) {
      text(x0 + 4 * s, yy, line, cex = 0.5 * s / 0.55, col = "#555555")
      yy <- yy - 0.3
    }
  }
}

# A block of text lines, left-aligned, drawn downward from (x, y).
block <- function(x, y, lines, cex = 0.7, col = "#333333", dy = 0.45) {
  yy <- y
  for (line in lines) {
    text(x, yy, line, cex = cex, col = col, adj = 0)
    yy <- yy - dy
  }
  invisible(yy)
}

# ============================================================
# PDF 1 - The chess workbook (13 pages)
# ============================================================
pdf("resources/mindspark-chess-workbook.pdf", width = 8.27, height = 11.69, onefile = TRUE)
par(mar = c(0, 0, 0, 0))

# ---------- page 1: cover ----------
new_page()
text(5, 12.6, "MindSpark Chess & Scrabble Club", cex = 0.9, font = 2, col = NAVY)
text(5, 11.7, "The Chess Workbook", cex = 1.9, font = 2, col = NAVY)
text(5, 11.1, "From your first move to forcing checkmate", cex = 0.85, col = "#333333")
draw_board(c(e1 = "K", f1 = "Q", e8 = "k", d8 = "r", d1 = "B", e7 = "P"),
           x0 = 2.9, y0 = 5.4, s = 0.55)
block(2.4, 4.6, c(
  "Inside this workbook:",
  "1.  How the pieces move (pages 2-3)",
  "2.  Opening principles (page 4)",
  "3.  Checkmate patterns (pages 5-6)",
  "4.  Tricks to win material (pages 7-8)",
  "5.  13 puzzles, beginner to advanced (pages 9-11)",
  "6.  Endgame essentials (page 12)",
  "7.  Full answer key (page 13)"
), cex = 0.75, dy = 0.48)
block(2.4, 0.7, c(
  "White pieces are navy CAPITALS, black pieces are dark-red lower-case. Bring this to Saturday training!"
), cex = 0.62, col = "#555555")
footer()

# ---------- page 2: rook, bishop, queen ----------
new_page()
header("How the pieces move: part 1",
       "The green dots show every square the piece can reach in one move.")
draw_board(c(d4 = "R"), NULL, NULL, 1.0, 8.5, 0.45,
           marks = c("d1","d2","d3","d5","d6","d7","d8","a4","b4","c4","e4","f4","g4","h4"))
block(5.6, 11.9, c(
  "THE ROOK",
  "The rook slides in straight lines:",
  "any distance along a rank (across)",
  "or a file (up and down).",
  "It cannot jump over pieces.",
  "Worth 5 pawns."
), cex = 0.66, dy = 0.5)
draw_board(c(d4 = "B"), NULL, NULL, 1.0, 4.6, 0.45,
           marks = c("c5","b6","a7","e5","f6","g7","h8","c3","b2","a1","e3","f2","g1"))
block(5.6, 8.0, c(
  "THE BISHOP",
  "The bishop slides diagonally,",
  "any distance - but only on the",
  "colour it was born on.",
  "You start with one on each colour.",
  "Worth 3 pawns."
), cex = 0.66, dy = 0.5)
draw_board(c(d4 = "Q"), NULL, NULL, 1.0, 0.7, 0.45,
           marks = c("d1","d2","d3","d5","d6","d7","d8","a4","b4","c4","e4","f4","g4","h4",
                     "c5","b6","a7","e5","f6","g7","h8","c3","b2","a1","e3","f2","g1"))
block(5.6, 4.1, c(
  "THE QUEEN",
  "The queen = rook + bishop:",
  "straight lines AND diagonals.",
  "The strongest piece - keep her",
  "safe in the opening!",
  "Worth 9 pawns."
), cex = 0.66, dy = 0.5)
footer()

# ---------- page 3: knight, king, pawn ----------
new_page()
header("How the pieces move: part 2",
       "The knight is the only piece that can jump - and the pawn has tricks of its own.")
draw_board(c(d4 = "N"), NULL, NULL, 1.0, 8.5, 0.45,
           marks = c("b3","b5","c2","c6","e2","e6","f3","f5"))
block(5.6, 11.9, c(
  "THE KNIGHT",
  "The knight moves in an L: two",
  "squares one way, then one square",
  "sideways. It JUMPS over anything",
  "in the way. Worth 3 pawns - and",
  "great at sneaky forks (page 7)!"
), cex = 0.66, dy = 0.5)
draw_board(c(d4 = "K"), NULL, NULL, 1.0, 4.6, 0.45,
           marks = c("c3","c4","c5","d3","d5","e3","e4","e5"))
block(5.6, 8.0, c(
  "THE KING",
  "The king moves ONE square in any",
  "direction - but never into check",
  "(a square under fire).",
  "Lose your king and the game is",
  "over. Worth: the whole game!"
), cex = 0.66, dy = 0.5)
draw_board(c(d4 = "P"), NULL, NULL, 1.0, 0.7, 0.45,
           marks = c("d5", "c5", "e5"))
block(5.6, 4.1, c(
  "THE PAWN",
  "Pawns march FORWARD one square",
  "(two on their first move), and",
  "capture one square DIAGONALLY.",
  "They never go backwards. Reach the",
  "last rank and a pawn promotes into",
  "any piece - almost always a queen!"
), cex = 0.66, dy = 0.5)
footer()

# ---------- page 4: special moves + model opening ----------
new_page()
header("Special moves, and how to start every game")
block(0.8, 12.4, c(
  "CASTLING - two of your pieces move at once.",
  "     The king slides two squares towards a rook and the rook hops around him.",
  "     Allowed only if: neither piece has moved, nothing stands between them,",
  "     the king is not in check, and he passes through no attacked square.",
  "     Castle early - a safe king wins games.",
  "",
  "EN PASSANT - the 'in passing' capture.",
  "     An enemy pawn steps two squares and lands right beside yours?",
  "     Capture it as if it had stepped only one square - next move only!",
  "",
  "PROMOTION - the pawn's reward.",
  "     A pawn reaching the last rank becomes a queen (or another piece).",
  "     Yes, two queens are allowed - and yes, they are terrifying."
), cex = 0.66, dy = 0.45)
text(5, 6.1, "A model opening: the Italian Game", cex = 0.95, font = 2, col = NAVY)
draw_board(c(
  a1 = "R", b1 = "N", c1 = "B", d1 = "Q", e1 = "K", h1 = "R", c4 = "B", f3 = "N",
  a2 = "P", b2 = "P", c2 = "P", d2 = "P", e4 = "P", f2 = "P", g2 = "P", h2 = "P",
  a8 = "r", b8 = "n", c8 = "b", d8 = "q", e8 = "k", f8 = "b", h8 = "r", c6 = "n",
  a7 = "p", b7 = "p", c7 = "p", d7 = "p", e5 = "p", f7 = "p", g7 = "p", h7 = "p"
), NULL, "1.e4 e5  2.Nf3 Nc6  3.Bc4 - after three moves each", 0.8, 1.1, 0.58)
block(5.9, 5.9, c(
  "Opening rules of thumb:",
  "1.  Grab the centre.",
  "2.  Develop knights and bishops -",
  "     all four out early.",
  "3.  Castle by about move six.",
  "4.  Do not move the same piece",
  "     twice without a reason.",
  "5.  Do not bring the queen out",
  "     early - she gets chased.",
  "6.  Connect your rooks.",
  "",
  "The Italian Game does all six!"
), cex = 0.64, dy = 0.4)
footer()

# ---------- page 5: checkmate patterns 1 ----------
new_page()
header("Checkmate patterns 1: the back rank and the ladder",
       "Learn these shapes and you will spot them in your own games.")
draw_board(c(
  g1 = "K", e8 = "R", a2 = "P", b2 = "P", f2 = "P", g2 = "P", h2 = "P",
  g8 = "k", f7 = "p", g7 = "p", h7 = "p"
), "The BACK-RANK mate", c("The rook checks along the last rank.", "Black's own pawns block every escape!"),
  0.7, 7.2, 0.55)
draw_board(c(
  g1 = "K", a7 = "R", b8 = "R", h8 = "k"
), "The LADDER mate", c("One rook locks the 7th rank, the other", "mates on the 8th. The rooks take turns."),
  5.4, 7.2, 0.55)
block(0.8, 6.1, c(
  "The three questions of every mate:",
  "1.  Is the enemy king actually in check?",
  "2.  Is EVERY escape square covered or blocked?",
  "3.  Can nothing capture the checker, and nothing block the check?",
  "If all three answers are yes - it is mate. Use this checklist on every puzzle!"
), cex = 0.66, dy = 0.45)
draw_board(c(
  g1 = "K", a1 = "R", b2 = "R", d8 = "k"
), "Ladder: about to start", "1.Rb7! cuts rank 7 - then 2.Ra8# mates.",
  5.4, 1.2, 0.55)
block(0.8, 2.6, c(
  "The ladder wins EVERY king-and-two-rooks endgame:",
  "park one rook on the rank beside the enemy king, bring the other rook to the",
  "rank beyond, and walk the king to the edge one rank at a time."
), cex = 0.66, dy = 0.45)
footer()

# ---------- page 6: checkmate patterns 2 ----------
new_page()
header("Checkmate patterns 2: the supported queen and the Scholar's Mate")
draw_board(c(
  g1 = "K", g7 = "Q", b2 = "B", a2 = "P", h2 = "P",
  g8 = "k", f7 = "p", h7 = "p"
), "The SUPPORTED queen mate", c("The queen touches the king and the bishop", "guards her. Nothing can capture her."),
  0.7, 7.2, 0.55)
draw_board(c(
  e1 = "K", f7 = "Q", c4 = "B",
  a2 = "P", b2 = "P", c2 = "P", d2 = "P", e4 = "P", f2 = "P", g2 = "P", h2 = "P",
  e8 = "k", d8 = "q", a8 = "r", h8 = "r", c8 = "b", f8 = "b", c6 = "n", f6 = "n",
  a7 = "p", b7 = "p", c7 = "p", d7 = "p", e5 = "p", g7 = "p", h7 = "p"
), "The SCHOLAR'S Mate", c("1.e4 e5  2.Bc4 Nc6  3.Qh5 Nf6??  4.Qxf7#.", "The bishop on c4 guards the queen."),
  5.4, 7.2, 0.5)
block(0.8, 5.6, c(
  "The supported queen mate is how most games really end:",
  "walk your king up beside the enemy king, park your queen on a square your",
  "own pieces defend, and it is mate."
), cex = 0.66, dy = 0.45)
block(0.8, 3.9, c(
  "Warning - do not try the Scholar's Mate against good players!",
  "After 3...g6 the queen is chased away and you have wasted time.",
  "BUT you must know how to DEFEND it: 3...g6 or 3...Qe7, guarding f7.",
  "Guarding f7 early is the first defence every young player should memorise."
), cex = 0.66, dy = 0.45)
footer()

# ---------- page 7: tactics 1 ----------
new_page()
header("Tricks to win material 1: the fork and the pin",
       "A fork is a double attack - two targets at once, and only one can be saved.")
draw_board(c(
  g1 = "K", c7 = "N", a2 = "P", h2 = "P",
  e8 = "k", a8 = "r", b7 = "p"
), "The FORK", c("1.Nc7+! checks the king AND attacks the",
                "rook in the corner. The king must move -",
                "then Nxa8 wins the rook. Knights fork best."),
  0.7, 7.8, 0.5)
draw_board(c(
  g1 = "K", b5 = "B", a2 = "P", h2 = "P",
  e8 = "k", d8 = "q", c6 = "n", a7 = "p", b7 = "p", d7 = "p"
), "The PIN", c("The bishop pins the knight to the king:",
                "the knight may not move. Attack it again",
                "with a pawn and it is simply lost."),
  5.4, 7.8, 0.5)
draw_board(c(
  g1 = "K", d4 = "Q", a2 = "P", h2 = "P",
  g7 = "k", a7 = "r", h7 = "p"
), "The DOUBLE ATTACK", c("The queen checks the king on the long",
                          "diagonal and hits the rook on the other.",
                          "The king moves - then Qxa7 wins the rook."),
  3.05, 2.0, 0.5)
footer()

# ---------- page 8: tactics 2 ----------
new_page()
header("Tricks to win material 2: skewer, discovered attack, removing the defender")
draw_board(c(
  g1 = "K", e4 = "Q", a2 = "P", h2 = "P",
  e7 = "k", e8 = "r"
), "The SKEWER", c("A pin in reverse: the BIG piece in front.",
                    "The queen checks; the king steps aside;",
                    "the rook behind him falls."),
  0.7, 7.8, 0.5)
draw_board(c(
  g1 = "K", b2 = "B", d4 = "N", a2 = "P", f2 = "P", h2 = "P",
  g7 = "k", f8 = "r", h7 = "p"
), "The DISCOVERED ATTACK", c("The knight stands in front of the bishop.",
                               "The moment it moves - check from the",
                               "bishop! Move it with a capture: double hit."),
  5.4, 7.8, 0.5)
draw_board(c(
  g1 = "K", h4 = "Q", d1 = "R",
  a2 = "P", b2 = "P", c2 = "P", f2 = "P", g2 = "P", h2 = "P",
  g8 = "k", d8 = "r", c7 = "b", f7 = "p", g7 = "p", h7 = "p"
), "REMOVING the defender", c("The bishop guards the rook. Trade rooks",
                               "first: 1.Rxd8+! Bxd8, THEN 2.Qxd8# -",
                               "taking with the queen first loses her!"),
  3.05, 2.0, 0.5)
footer()

# ---------- page 9: puzzles, mate in one ----------
new_page()
header("Puzzles 1: mate in one", "White to move. Find THE move - each puzzle has exactly one answer.")
S <- 0.42
draw_board(c(g1 = "K", e1 = "R", a2 = "P", b2 = "P", f2 = "P", g2 = "P", h2 = "P",
             g8 = "k", f7 = "p", g7 = "p", h7 = "p"),
           "Puzzle 1", NULL, 0.7, 8.8, S)
draw_board(c(g1 = "K", d1 = "Q", a2 = "P", b2 = "P", f2 = "P", g2 = "P", h2 = "P",
             g8 = "k", f7 = "p", g7 = "p", h7 = "p"),
           "Puzzle 2", NULL, 5.4, 8.8, S)
draw_board(c(f6 = "K", a1 = "R", f8 = "k"),
           "Puzzle 3", NULL, 0.7, 4.9, S)
draw_board(c(g1 = "K", d1 = "Q", e1 = "R", a2 = "P", b2 = "P", f2 = "P", g2 = "P", h2 = "P",
             g8 = "k", d8 = "q", f7 = "p", g7 = "p", h7 = "p"),
           "Puzzle 4", NULL, 5.4, 4.9, S)
draw_board(c(g1 = "K", d5 = "Q", f1 = "R", f6 = "P", g2 = "P", h2 = "P",
             g8 = "k", b7 = "p", f7 = "p", h7 = "p"),
           "Puzzle 5", NULL, 0.7, 1.0, S)
draw_board(c(e1 = "K", h5 = "Q", c4 = "B", a2 = "P", b2 = "P", c2 = "P", d2 = "P",
             e4 = "P", f2 = "P", g2 = "P", h2 = "P",
             e8 = "k", d8 = "q", a8 = "r", h8 = "r", c8 = "b", f8 = "b", c6 = "n", f6 = "n",
             a7 = "p", b7 = "p", c7 = "p", d7 = "p", e5 = "p", g7 = "p", h7 = "p"),
           "Puzzle 6", NULL, 5.4, 1.0, S)
footer()

# ---------- page 10: puzzles, mate in two ----------
new_page()
header("Puzzles 2: mate in two",
       "White to move. The first move sets a threat Black cannot stop; the second move mates.")
S2 <- 0.5
draw_board(c(h1 = "K", a1 = "R", h4 = "R", d8 = "k"),
           "Puzzle 7", "Hint: cut the king off, then mate.", 0.7, 8.0, S2)
draw_board(c(h1 = "K", a1 = "R", b2 = "R", h8 = "k", h7 = "p"),
           "Puzzle 8", "Hint: the ladder again - which rank first?", 5.4, 8.0, S2)
draw_board(c(g2 = "K", b2 = "B", e1 = "R", a2 = "P",
             h7 = "k", h8 = "r", f7 = "p", g6 = "p"),
           "Puzzle 9", "Hint: one check forces everything.", 3.0, 3.0, S2)
block(0.8, 2.1, c(
  "In mate-in-two puzzles, play candidate moves in your head:",
  "does my move threaten mate? Can Black stop it in EVERY way?",
  "If one defence survives, try another idea."
), cex = 0.64, dy = 0.45)
footer()

# ---------- page 11: puzzles, win material ----------
new_page()
header("Puzzles 3: win material", "White to move. Find the trick that wins material - in puzzle 12, the queen!")
draw_board(c(g1 = "K", a1 = "R", g3 = "N", f2 = "P", g2 = "P", h2 = "P",
             g7 = "k", h7 = "p", d6 = "q", h8 = "r"),
           "Puzzle 10", NULL, 0.7, 7.6, S2)
draw_board(c(g1 = "K", d2 = "Q", a2 = "P", h2 = "P",
             g8 = "k", a8 = "r", c7 = "p", g7 = "p", h7 = "p"),
           "Puzzle 11", NULL, 5.4, 7.6, S2)
draw_board(c(g1 = "K", a1 = "R", d1 = "Q", d4 = "N", b2 = "B",
             a2 = "P", c2 = "P", e2 = "P", f2 = "P", g2 = "P", h2 = "P",
             g7 = "k", h7 = "p", d8 = "r", c6 = "q"),
           "Puzzle 12", NULL, 0.7, 2.0, S2)
draw_board(c(g1 = "K", d6 = "B", a2 = "P", b4 = "P", h2 = "P",
             d4 = "k", b6 = "r", a7 = "p"),
           "Puzzle 13", NULL, 5.4, 2.0, S2)
footer()

# ---------- page 12: endgame essentials ----------
new_page()
header("Endgame essentials",
       "Endgames decide close games. These three skills win more points than any opening trap.")
draw_board(c(g6 = "K", a1 = "Q", h8 = "k"),
           "Queen vs lone king", c("Keep a knight's-move distance, walk your",
                                    "king up, mate at the edge - never rush,",
                                    "stalemate is a DRAW!"),
  0.7, 8.0, 0.5)
draw_board(c(e6 = "K", e5 = "P", e8 = "k"),
           "King leads the pawn", c("With his king in FRONT of the pawn White",
                                     "wins; with the king BEHIND the pawn,",
                                     "the defender usually draws."),
  5.4, 8.0, 0.5)
block(0.8, 6.6, c(
  "The two-rook ladder (page 5) wins every two-rook endgame - learn it cold.",
  "King activity beats material in endgames: bring your king to the centre EARLY.",
  "Opposition: when the kings face each other with one square between, whoever",
  "must MOVE has to give ground. Winning pawn endgames is mostly winning the",
  "opposition at the right moment.",
  "The square rule: count the square from a passed pawn to its promotion square.",
  "If the enemy king can step inside that square, he catches the pawn."
), cex = 0.66, dy = 0.5)
footer()

# ---------- page 13: training tips + answer key ----------
new_page()
header("How to get better - and every answer")
block(0.8, 12.4, c(
  "Five habits of improving players:",
  "1.  Do puzzles every day - five minutes beats one long session.",
  "2.  Write your moves down, and review your losses: that is where the lessons are.",
  "3.  Before every move, check what your opponent THREATENS.",
  "4.  When you see a good move, look for a better one.",
  "5.  Play longer games. Slow thinking builds strong thinking."
), cex = 0.68, dy = 0.5)
text(0.8, 9.3, "ANSWER KEY", cex = 1.0, font = 2, col = NAVY, adj = 0)
block(0.8, 8.7, c(
  "1.   1.Re8#!  Back-rank mate - Black's own pawns cage his king.",
  "2.   1.Qd8#!  The same back rank, delivered by the queen.",
  "3.   1.Ra8#!  Kings face each other: your king guards every escape square.",
  "4.   1.Qxd8#!  Take the queen WITH CHECK - nothing recaptures.",
  "5.   1.Qd8#!  The pawn on f6 guards g7; the queen covers the rest of the rank.",
  "6.   1.Qxf7#!  The Scholar's Mate - the c4 bishop guards the queen.",
  "7.   1.Rh7! (or 1.Ra7! - the rooks take turns), then 2.Ra8#. The ladder!",
  "8.   1.Rb7! (or 1.Ra7!) Kg8  2.Ra8#. The ladder again, along the edge.",
  "9.   1.Rh1+! Kg8 (forced) 2.Rxh8# - a skewer: the b2 bishop guards h8.",
  "10.  1.Nf5+! forks king and queen; after any king move, 2.Nxd6 wins the queen.",
  "11.  1.Qd5+! double attack: check AND the rook on a8; then 2.Qxa8.",
  "12.  1.Nxc6+! takes the queen AND reveals the bishop's check. Black must",
  "       answer the check first, so the knight escapes with the loot.",
  "13.  1.Bc5+! skewer: the b4 pawn guards the bishop, so after the king moves,",
  "       2.Bxb6 wins the rook."
), cex = 0.62, dy = 0.42)
block(0.8, 2.5, c(
  "Done them all? Hide the answers and try the pages again next week - speed is the second skill.",
  "Coaches: every position verified move-by-move with a chess engine (python-chess)."
), cex = 0.6, dy = 0.45, col = "#555555")
footer()

dev.off()

# ============================================================
# PDF 2 - Scrabble toolkit: the 127 two-letter words plus
# scoring and winning tricks (4 pages)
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

# Letter values (Collins / international tiles)
values <- c(A=1,B=3,C=3,D=2,E=1,F=4,G=2,H=4,I=1,J=8,K=5,L=1,M=3,N=1,O=1,
            P=3,Q=10,R=1,S=1,T=1,U=1,V=4,W=4,X=8,Y=4,Z=10)

pdf("resources/mindspark-scrabble-two-letter-words.pdf", width = 8.27, height = 11.69, onefile = TRUE)
par(mar = c(0, 0, 0, 0))

# ---------- page 1: the word list ----------
new_page()
header("The 127 two-letter Scrabble words",
       "Collins Official Scrabble Words - the word list used in Kenya and international play.",
       col = MAROON)
text(5, 12.45, "Learn these and your scores jump: two-letter words hook new plays onto the board.",
     cex = 0.65, col = "#333333")

y <- 12.0
for (L in names(groups)) {
  words <- groups[[L]]
  text(0.8, y, paste0(L, " (" , length(words), ")"), cex = 0.7, font = 2, col = NAVY, adj = 0)
  text(2.4, y, paste(words, collapse = "  "), cex = 0.7, col = "#222222", adj = 0)
  y <- y - 0.36
}

block(0.8, y - 0.35, c(
  "Study tips:  learn five letters a day and the whole list takes a month.",
  "Watch the odd ones: CH is the only word containing a C, and NO word contains a V.",
  "Quiz each other at Saturday training - last one standing wins the rack."
), cex = 0.66, dy = 0.4)
footer()

# ---------- page 2: scoring ----------
new_page()
header("Scrabble scoring: tiles, bonuses and bingos",
       "Know what every square is worth and you will stop leaving points on the board.",
       col = MAROON)
# tile grid: 26 letters + blank, 7 per row
tiles <- c(names(values), "blank")
tvals <- c(values, 0)
tx <- 0.55; ty <- 11.9; w <- 0.95; h <- 0.6; px <- 1.28; py <- 0.85
for (i in seq_along(tiles)) {
  row <- (i - 1) %/% 7; colI <- (i - 1) %% 7
  x0 <- tx + colI * px; y0 <- ty - row * py
  rect(x0, y0 - h, x0 + w, y0, col = "#fdf6e3", border = "#8a6a4b", lwd = 0.7)
  text(x0 + 0.28, y0 - 0.22, tiles[i], cex = 0.62, font = 2, col = NAVY)
  lab <- if (tiles[i] == "blank") "0" else as.character(tvals[i])
  text(x0 + 0.75, y0 - 0.16, lab, cex = 0.5, col = MAROON)
}
block(0.8, 8.1, c(
  "Board bonuses:",
  "-  Double / Triple LETTER squares multiply one tile's value.",
  "-  Double / Triple WORD squares multiply the WHOLE word's value.",
  "-  Using all seven tiles in one turn: +50 points. That is a 'bingo' -",
  "   it wins games more than any single monster word does."
), cex = 0.68, dy = 0.5)
block(0.8, 5.3, c(
  "Worked example:",
  "You play QI with the Q landing on a triple-letter square:",
  "Q is worth 10, tripled = 30, plus I = 1. Total: 31 points from two tiles!",
  "The same word played flat is only 11 - square hunting IS the game.",
  "",
  "Count ahead: before your move, ask 'what does this open up for my opponent?'",
  "A triple-word square you hand over can cost more than your play earned."
), cex = 0.68, dy = 0.5)
footer()

# ---------- page 3: five tricks that win games ----------
new_page()
header("Five tricks that win games",
       "These separate club champions from casual players - and every one is learnable in a week.",
       col = MAROON)
block(0.8, 12.3, c(
  "1.  HOOKS: add one letter to a word already on the board and build through it.",
  "     Owning the two-letter list (page 1) means you can hook almost anything.",
  "",
  "2.  THE S: an S stuck on the front or back of an existing word makes a new",
  "     word AND your play. Do not waste it on a small score - save it for a",
  "     play that scores in two directions at once.",
  "",
  "3.  PARALLEL PLAYS: lay your word alongside another so several two-letter",
  "     words form at once. One play, five words, five scores.",
  "",
  "4.  RACK BALANCE: keep a mix of A E I N R S T. Dump awkward pairs (two U's,",
  "     no vowels) even for small scores - a bad rack ruins the next three turns.",
  "",
  "5.  BIG TILES ONTO BIG SQUARES: J, Q, X and Z belong on double and triple",
  "     letter squares. Holding them back for that square is how 40-point plays happen."
), cex = 0.66, dy = 0.48)
text(0.8, 4.3, "The high scorers - worth memorising first:", cex = 0.75, font = 2, col = NAVY, adj = 0)
block(0.8, 3.8, c(
  "QI 11    ZA 11    ZO 11        JO 9    XI 9    XU 9        CH 7    HM 7    MY 7"
), cex = 0.75, dy = 0.45)
block(0.8, 3.1, c(
  "(Values before any board multipliers. Learn these six plus the five-letter-a-day plan",
  " from page 1 and your average score will climb within a month.)"
), cex = 0.64, dy = 0.42, col = "#555555")
footer()

# ---------- page 4: quiz ----------
new_page()
header("Test yourself", "Cover the answers, try all eight, then check. Bring your score on Saturday!", col = MAROON)
block(0.8, 12.2, c(
  "1.  Which letter of the alphabet appears in NO two-letter word?",
  "2.  CH is the only two-letter word containing which letter?",
  "3.  Name all the two-letter words starting with J.",
  "4.  How many points is QI worth before any board multipliers?",
  "5.  What bonus do you get for using all seven tiles in one turn?",
  "6.  What does it mean to 'hook' a word?",
  "7.  You play JO with the J on a triple-letter square. Score?",
  "8.  Which vowel should you keep with a Q, and why?"
), cex = 0.7, dy = 0.6)
text(0.8, 7.3, "ANSWERS", cex = 0.95, font = 2, col = NAVY, adj = 0)
block(0.8, 6.7, c(
  "1.  V - learn the 127 and you already know every legal C... just not V!",
  "2.  C - CH is the only one.",
  "3.  JA and JO.",
  "4.  11 (Q = 10, I = 1).",
  "5.  50 points - the bingo.",
  "6.  Adding one letter to a word already on the board to make a new word,",
  "     then playing through it.",
  "7.  J is 8, tripled = 24, plus O = 1. Total: 25 points.",
  "8.  I - because QI is your get-out-of-jail play whenever the Q will not leave home."
), cex = 0.66, dy = 0.45)
block(0.8, 2.4, c(
  "Coaches: word list is Collins Official Scrabble Words (CSW), the list used in Kenya",
  "and at international play. Letter values are the standard international tile values."
), cex = 0.6, dy = 0.42, col = "#555555")
footer()

dev.off()

# ============================================================
# PDF 3 - Parent's guide to club sessions (4 pages)
# ============================================================
sections <- list(
  "Welcome!" = c(
    "Thank you for supporting your child in chess and Scrabble. This guide explains what",
    "a typical MindSpark session looks like, what to bring, how the ratings work, and how",
    "you can help at home - even if you have never played either game yourself."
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
  "What is a rating?" = c(
    "Every learner has a club rating - a number that goes up when they win and down when",
    "they lose, a bit like a football league table. Ratings let us pair learners of similar",
    "strength, so games are close and fun rather than crushing. A rating that wobbles is",
    "normal; a learner who keeps playing always climbs eventually."
  ),
  "Competitions at the club" = c(
    "Most Saturdays end with rated practice games, and the results feed the ratings.",
    "Each term we also run an in-club tournament: several short games in one morning,",
    "with certificates and small prizes. There are sections for every strength level, so",
    "beginners play beginners and our strongest players test each other. Selected players",
    "may also represent MindSpark at outside junior events - we always tell parents well",
    "in advance, with costs and timing, before anything is confirmed."
  ),
  "Common questions" = c(
    "My child loses every week. Should we worry?",
    "     No. Losing is how young players learn. Coaches review games and set small",
    "     goals; winning follows effort, not the other way round.",
    "Do we need to buy a chess set or Scrabble tiles?",
    "     No - everything is provided. A cheap home set helps but is not required.",
    "How much should they practise?",
    "     Ten minutes a day of puzzles or word lists beats two hours on Saturday only.",
    "Can we stay and watch?",
    "     Yes - parents are welcome to observe. Just check in with the coach on duty.",
    "What if we miss a week?",
    "     Tell the coach in the WhatsApp group and come back the next week.",
    "     Consistency matters more than perfection."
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
page2 <- sections[c("How to support a young player at home", "What is a rating?",
                    "Competitions at the club")]
page3 <- sections[c("Common questions")]
page4 <- sections[c("Safeguarding", "Stay in touch")]

draw_guide_page <- function(content, start_y) {
  y <- start_y
  for (title in names(content)) {
    text(0.8, y, title, cex = 0.95, font = 2, col = MAROON, adj = 0)
    y <- y - 0.6
    for (line in content[[title]]) {
      text(1.1, y, line, cex = 0.7, col = "#333333", adj = 0)
      y <- y - 0.42
    }
    y <- y - 0.35
  }
}

pdf("resources/mindspark-parents-guide.pdf", width = 8.27, height = 11.69, onefile = TRUE)
par(mar = c(0, 0, 0, 0))

new_page()
header("A parent's guide to club sessions", "Page 1 of 4")
draw_guide_page(page1, 12.0)
footer()

new_page()
header("A parent's guide to club sessions", "Page 2 of 4")
draw_guide_page(page2, 12.4)
footer()

new_page()
header("A parent's guide to club sessions", "Page 3 of 4")
draw_guide_page(page3, 12.4)
footer()

new_page()
header("A parent's guide to club sessions", "Page 4 of 4")
draw_guide_page(page4, 12.4)
text(5, 1.2, "Asante for supporting your young player - we love seeing them grow!",
     cex = 0.8, font = 2, col = NAVY)
footer()

dev.off()

cat("Done. Files written:\n")
print(list.files("resources", full.names = TRUE))
