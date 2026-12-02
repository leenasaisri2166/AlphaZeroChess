# AlphaZero Chess

An AlphaZero-inspired chess project combining a Haskell chess engine and
PUCT search, a PyTorch policy-value network, a FastAPI backend, and a React
chess interface.

This is not a reproduction of DeepMind's complete AlphaZero training system.
The model and playing strength are experimental and have not been established
through evaluation.

## Run locally

Create the Python environment once from the project root:

```powershell
py -3.11 -m venv neural_network\venv
.\neural_network\venv\Scripts\python.exe -m pip install -r neural_network\requirements.txt -r backend\requirements.txt
```

Start the backend:

```powershell
.\neural_network\venv\Scripts\Activate.ps1
python -m uvicorn backend.main:app --host 127.0.0.1 --port 8000
```

In another terminal:

```powershell
cd frontend
npm ci
npm run dev
```

The frontend's Vite development server proxies API requests to port 8000.

## Validate

From the project root:

```powershell
stack test --fast
python -m pytest backend\test_api.py -v
```

From `frontend`:

```powershell
npm run lint
npm run build
```
