import numpy as np
import chess

INPUT_CHANNELS = 18
BOARD_SIZE = 8
PROMOTION_TYPES = {
    None: 0,
    chess.QUEEN: 1,
    chess.ROOK: 2,
    chess.BISHOP: 3,
    chess.KNIGHT: 4,
}
POLICY_SIZE = 64 * 64 * 5


def encode_board(board: chess.Board) -> np.ndarray:
    planes = np.zeros((INPUT_CHANNELS, BOARD_SIZE, BOARD_SIZE), dtype=np.float32)
    piece_types = [
        chess.PAWN,
        chess.KNIGHT,
        chess.BISHOP,
        chess.ROOK,
        chess.QUEEN,
        chess.KING,
    ]

    for color in (chess.WHITE, chess.BLACK):
        color_offset = 0 if color == chess.WHITE else 6
        for piece_index, piece_type in enumerate(piece_types):
            plane_index = color_offset + piece_index
            for square in board.pieces(piece_type, color):
                rank = chess.square_rank(square)
                file = chess.square_file(square)
                planes[plane_index, rank, file] = 1.0

    planes[12, :, :] = float(board.turn == chess.WHITE)
    planes[13, :, :] = float(board.has_kingside_castling_rights(chess.WHITE))
    planes[14, :, :] = float(board.has_queenside_castling_rights(chess.WHITE))
    planes[15, :, :] = float(board.has_kingside_castling_rights(chess.BLACK))
    planes[16, :, :] = float(board.has_queenside_castling_rights(chess.BLACK))

    if board.ep_square is not None:
        rank = chess.square_rank(board.ep_square)
        file = chess.square_file(board.ep_square)
        planes[17, rank, file] = 1.0

    return planes


def move_to_index(move: chess.Move) -> int:
    promotion_slot = PROMOTION_TYPES.get(move.promotion)
    if promotion_slot is None:
        raise ValueError(f"Unsupported promotion: {move.promotion}")
    return move.from_square * 320 + move.to_square * 5 + promotion_slot


def index_to_move(index: int) -> chess.Move:
    if not 0 <= index < POLICY_SIZE:
        raise ValueError("Invalid action index")

    from_square = index // 320
    remainder = index % 320
    to_square = remainder // 5
    promotion_slot = remainder % 5
    promotion_reverse = {
        0: None,
        1: chess.QUEEN,
        2: chess.ROOK,
        3: chess.BISHOP,
        4: chess.KNIGHT,
    }
    return chess.Move(
        from_square,
        to_square,
        promotion=promotion_reverse[promotion_slot],
    )


def encode_legal_moves(board: chess.Board) -> np.ndarray:
    mask = np.zeros(POLICY_SIZE, dtype=np.bool_)
    for move in board.legal_moves:
        mask[move_to_index(move)] = True
    return mask
