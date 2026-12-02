# AlphaZero Chess frontend

## Run locally

Start the FastAPI backend from the project root:

```powershell
.\neural_network\venv\Scripts\Activate.ps1
python -m uvicorn backend.main:app --host 127.0.0.1 --port 8000
```

In another terminal, start the frontend:

```powershell
cd frontend
npm install
npm run dev
```

Vite proxies `/health` and `/api` requests to `http://127.0.0.1:8000`, so the
frontend works even if Vite selects a different port because its default port
is occupied. Set `VITE_API_URL` to override the API base URL when needed.

The board renders the backend's FEN and uses its legal UCI moves for
click-to-move, drag-and-drop, and promotion choices. Game state is held in
memory and resets when the page is refreshed.

## Checks

```powershell
npm run lint
npm run build
```
