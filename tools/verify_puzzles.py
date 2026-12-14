# Verify every chess puzzle for the MindSpark workbook before it goes in the PDF.
# - mate-in-1: must have EXACTLY one mating move
# - mate-in-2: list all first moves that force mate on move 2
# - tactics: 3-ply material search, intended move must be clearly best
import chess

VAL = {chess.PAWN: 1, chess.KNIGHT: 3, chess.BISHOP: 3, chess.ROOK: 5, chess.QUEEN: 9, chess.KING: 0}

def material(board):
    s = 0
    for sq, pc in board.piece_map().items():
        v = VAL[pc.piece_type]
        s += v if pc.color == chess.WHITE else -v
    return s

def mates_in_1(board):
    out = []
    for m in board.legal_moves:
        board.push(m)
        if board.is_checkmate():
            out.append(m)
        board.pop()
    return out

def mate_in_2_keys(board):
    keys = []
    for m in board.legal_moves:
        board.push(m)
        ok = True
        if board.is_checkmate():  # mate in 1 already
            board.pop(); continue
        for b in list(board.legal_moves):
            board.push(b)
            if not mates_in_1(board):
                ok = False
            board.pop()
            if not ok:
                break
        if ok and board.legal_moves.count() > 0:
            keys.append(m)
        board.pop()
    return keys

def best_eval(board, depth, alpha=-10**9, beta=10**9):
    # maximin material eval with alpha-beta pruning
    if depth == 0 or board.is_game_over():
        return material(board)
    if board.turn == chess.WHITE:
        best = -10**9
        for m in sorted(board.legal_moves, key=lambda m: board.is_capture(m), reverse=True):
            board.push(m)
            v = best_eval(board, depth - 1, alpha, beta)
            board.pop()
            best = max(best, v)
            alpha = max(alpha, v)
            if alpha >= beta:
                break
        return best
    else:
        best = 10**9
        for m in sorted(board.legal_moves, key=lambda m: board.is_capture(m), reverse=True):
            board.push(m)
            v = best_eval(board, depth - 1, alpha, beta)
            board.pop()
            best = min(best, v)
            beta = min(beta, v)
            if alpha >= beta:
                break
        return best

MATE1 = {
 "p1 back-rank rook":  "6k1/5ppp/8/8/8/8/PP3PPP/4R1K1 w - - 0 1",
 "p2 back-rank queen": "6k1/5ppp/8/8/8/8/PP3PPP/3Q2K1 w - - 0 1",
 "p3 opposition rook": "5k2/8/5K2/8/8/8/8/R7 w - - 0 1",
 "p4 capture queen":   "3q2k1/5ppp/8/8/8/8/PP3PPP/3QR1K1 w - - 0 1",
 "p5 supported queen": "6k1/1p3p1p/5P2/3Q4/8/8/6PP/5RK1 w - - 0 1",
 "p6 scholars":        "r1bqkb1r/pppp1ppp/2n2n2/4p2Q/2B1P3/8/PPPP1PPP/4K3 w - - 0 1",
}

MATE2 = {
 "ladder A (Ra1,Rh2 vs Kd8)": "3k4/8/8/8/7R/8/8/R6K w - - 0 1",
 "ladder B (Kh8,h7 pawn)":    "7k/7p/8/8/8/8/1R6/R6K w - - 0 1",
 "skewer then mate":          "7r/5p1k/6p1/8/8/8/PB4K1/4R3 w - - 0 1",
}

TACTIC = {
 "knight fork queen":  ("7r/6kp/3q4/8/8/6N1/5PPP/R5K1 w - - 0 1", "g3f5"),
 "queen double attack":("r5k1/2p3pp/8/8/8/8/3Q4/6K1 w - - 0 1", "d2d5"),
 "discovered attack":  ("3r4/6kp/2q5/8/3N4/8/PB1PPPPP/R2Q2K1 w - - 0 1", "d4c6"),
 "bishop skewer rook": ("8/p7/1r1B4/8/1P1k4/8/P6P/6K1 w - - 0 1", "d6c5"),
}

print("=== MATE IN ONE (need exactly one mating move) ===")
for name, fen in MATE1.items():
    b = chess.Board(fen)
    ok = b.is_valid()
    ms = mates_in_1(b)
    print(f"{name:28s} valid={ok} mates={[b.san(m) for m in ms]}")

print("\n=== MATE IN TWO (keys that force mate) ===")
for name, fen in MATE2.items():
    b = chess.Board(fen)
    keys = mate_in_2_keys(b)
    print(f"{name:28s} valid={b.is_valid()} keys={[b.san(m) for m in keys]}")

print("\n=== TACTICS (intended move vs best alternative, 3-ply material) ===")
for name, (fen, uci) in TACTIC.items():
    b = chess.Board(fen)
    intended = chess.Move.from_uci(uci)
    results = []
    for m in b.legal_moves:
        b.push(m)
        e = best_eval(b, 4)
        b.pop()
        results.append((e, b.san(m)))
    results.sort(reverse=True)
    intend_ev = [e for e, s in results if s == b.san(intended)]
    top = results[0][0]
    print(f"{name:22s} valid={b.is_valid()} intended={b.san(intended)} eval={intend_ev} "
          f"top={top} top3={results[:3]} clearly_best={intend_ev and intend_ev[0] >= top}")
