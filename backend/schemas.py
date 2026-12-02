import chess
from pydantic import BaseModel, Field, field_validator


class PositionRequest(BaseModel):
    fen: str = Field(min_length=1, max_length=200)

    @field_validator("fen")
    @classmethod
    def validate_fen(cls, value):
        try:
            board = chess.Board(value)
        except ValueError as error:
            raise ValueError("Invalid FEN format") from error
        if not board.is_valid():
            raise ValueError("Invalid chess position")
        return value


class MoveRequest(PositionRequest):
    move: str = Field(pattern=r"^[a-h][1-8][a-h][1-8][qrbn]?$")


class AIMoveRequest(PositionRequest):
    simulations: int = Field(default=25, ge=1, le=500)
