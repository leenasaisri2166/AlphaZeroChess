from contextlib import asynccontextmanager

from fastapi import FastAPI, HTTPException
from fastapi.middleware.cors import CORSMiddleware
from starlette.concurrency import run_in_threadpool

from .config import ALLOWED_ORIGINS, CHECKPOINT_DIR, MODEL_PATH
from .engine import EngineError, engine
from .schemas import AIMoveRequest, MoveRequest, PositionRequest


@asynccontextmanager
async def lifespan(app):
    try:
        await run_in_threadpool(engine.start)
        response = await run_in_threadpool(engine.request, "health")
        if not response.get("success"):
            raise RuntimeError("Engine startup failed")
        yield
    finally:
        await run_in_threadpool(engine.stop)


app = FastAPI(
    title="AlphaZero Chess API",
    description="Haskell chess engine with PyTorch neural-guided PUCT search",
    version="1.0.0",
    lifespan=lifespan,
)
app.add_middleware(
    CORSMiddleware,
    allow_origins=ALLOWED_ORIGINS,
    allow_credentials=False,
    allow_methods=["GET", "POST"],
    allow_headers=["*"],
)


def call_engine(command, **kwargs):
    try:
        response = engine.request(command, **kwargs)
    except EngineError as error:
        raise HTTPException(status_code=503, detail=str(error)) from error
    if not response.get("success"):
        raise HTTPException(
            status_code=400,
            detail=response.get("error", "Engine request failed"),
        )
    return response


@app.get("/")
def root():
    return {
        "name": "AlphaZero Chess",
        "version": "1.0.0",
        "engine": "Haskell",
        "neural_network": "PyTorch",
        "search": "Neural PUCT",
        "device": "CPU",
        "documentation": "/docs",
    }


@app.get("/health")
def health():
    response = call_engine("health")
    return {
        "status": "healthy",
        "engine": response["engine"],
        "model": MODEL_PATH.name,
    }


@app.get("/api/new-game")
def new_game():
    return call_engine("new_game")


@app.post("/api/legal-moves")
def legal_moves(request: PositionRequest):
    return call_engine("legal_moves", fen=request.fen)


@app.post("/api/move")
def apply_move(request: MoveRequest):
    return call_engine("apply_move", fen=request.fen, move=request.move)


@app.post("/api/ai-move")
def ai_move(request: AIMoveRequest):
    return call_engine(
        "ai_move",
        fen=request.fen,
        simulations=request.simulations,
    )


@app.post("/api/status")
def game_status(request: PositionRequest):
    return call_engine("status", fen=request.fen)


@app.get("/api/models")
def available_models():
    models = []
    for path in sorted(CHECKPOINT_DIR.glob("*.pt")):
        if path.name == "initial_model.pt":
            status = "baseline"
        elif path.name == "candidate_model.pt":
            status = "experimental"
        else:
            status = "unverified"
        models.append(
            {
                "name": path.name,
                "status": status,
                "active": path.resolve() == MODEL_PATH,
            }
        )
    return {"models": models}
