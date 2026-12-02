import chess
import pytest
from fastapi.testclient import TestClient

from backend.main import app


INITIAL_FEN = chess.STARTING_FEN


@pytest.fixture(scope="module")
def client():
    with TestClient(app) as test_client:
        yield test_client


def test_root(client):
    response = client.get("/")
    assert response.status_code == 200
    assert response.json()["engine"] == "Haskell"


def test_health(client):
    response = client.get("/health")
    assert response.status_code == 200
    assert response.json()["status"] == "healthy"


def test_new_game(client):
    response = client.get("/api/new-game")
    assert response.status_code == 200
    data = response.json()
    assert data["turn"] == "white"
    assert len(data["legal_moves"]) == 20


def test_legal_moves(client):
    response = client.post("/api/legal-moves", json={"fen": INITIAL_FEN})
    assert response.status_code == 200
    moves = response.json()["legal_moves"]
    expected = {move.uci() for move in chess.Board().legal_moves}
    assert set(moves) == expected


def test_apply_move(client):
    response = client.post(
        "/api/move",
        json={"fen": INITIAL_FEN, "move": "e2e4"},
    )
    assert response.status_code == 200
    data = response.json()
    assert data["turn"] == "black"
    board = chess.Board(data["fen"])
    assert board.piece_at(chess.E4) == chess.Piece(chess.PAWN, chess.WHITE)


def test_illegal_move(client):
    response = client.post(
        "/api/move",
        json={"fen": INITIAL_FEN, "move": "e2e5"},
    )
    assert response.status_code == 400
    assert response.json()["detail"] == "Illegal move"


def test_invalid_fen(client):
    response = client.post("/api/legal-moves", json={"fen": "invalid"})
    assert response.status_code == 422


def test_ai_move(client):
    response = client.post(
        "/api/ai-move",
        json={"fen": INITIAL_FEN, "simulations": 2},
    )
    assert response.status_code == 200
    data = response.json()
    board = chess.Board()
    move = chess.Move.from_uci(data["move"])
    assert move in board.legal_moves
    board.push(move)
    returned = chess.Board(data["fen"])
    assert returned.board_fen() == board.board_fen()
    assert returned.turn == board.turn
    assert returned.castling_rights == board.castling_rights
    assert returned.ep_square == board.ep_square


def test_invalid_simulations(client):
    response = client.post(
        "/api/ai-move",
        json={"fen": INITIAL_FEN, "simulations": 0},
    )
    assert response.status_code == 422


def test_checkmate_status(client):
    response = client.post(
        "/api/status",
        json={"fen": "7k/6Q1/5K2/8/8/8/8/8 b - - 0 1"},
    )
    assert response.status_code == 200
    assert response.json()["status"] == "white_wins"


def test_terminal_ai_move(client):
    response = client.post(
        "/api/ai-move",
        json={
            "fen": "7k/6Q1/5K2/8/8/8/8/8 b - - 0 1",
            "simulations": 2,
        },
    )
    assert response.status_code == 400


def test_models(client):
    response = client.get("/api/models")
    assert response.status_code == 200
    assert "models" in response.json()
