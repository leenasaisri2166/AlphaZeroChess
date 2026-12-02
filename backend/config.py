import os
import shutil
from pathlib import Path


PROJECT_ROOT = Path(__file__).resolve().parent.parent
NEURAL_DIR = PROJECT_ROOT / "neural_network"
CHECKPOINT_DIR = NEURAL_DIR / "checkpoints"
DEFAULT_MODEL = CHECKPOINT_DIR / "initial_model.pt"
MODEL_PATH = Path(
    os.environ.get("ALPHAZERO_MODEL", str(DEFAULT_MODEL))
).expanduser().resolve()


def _find_stack():
    configured = os.environ.get("ALPHAZERO_STACK")
    if configured:
        path = Path(configured).expanduser()
        if not path.is_file():
            raise FileNotFoundError(f"ALPHAZERO_STACK does not exist: {path}")
        return str(path)

    discovered = shutil.which("stack")
    if discovered:
        return discovered

    appdata = os.environ.get("APPDATA")
    if appdata:
        fallback = Path(appdata) / "local" / "bin" / "stack.exe"
        if fallback.is_file():
            return str(fallback)
    raise FileNotFoundError("Stack was not found on PATH")


ENGINE_COMMAND = [
    _find_stack(),
    "exec",
    "engine-server",
    "--",
    str(MODEL_PATH),
]
DEFAULT_SIMULATIONS = 25
MAX_SIMULATIONS = 500
ENGINE_TIMEOUT = 180
ALLOWED_ORIGINS = [
    "http://localhost:5173",
    "http://127.0.0.1:5173",
]
