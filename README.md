# Analytics Workspace

General-purpose Excel analytics with an R/Plumber backend and React/Vite frontend.

## Windows setup

From the repository root, run `Rscript backend/setup.R`. Then run `npm ci` in `frontend`.

## Start

Run `./start.ps1` in PowerShell, or start `Rscript backend/server.R` in one terminal and `npm run dev` from `frontend` in another. Open http://localhost:5173. API health: http://127.0.0.1:8000/health.

Supported uploads: XLSX and XLS, up to 20 MB. CSV import is not yet implemented. The legacy DTS-specific `/profile` endpoint is removed; all general Excel endpoints are retained.

Keep sensitive data, credentials, and local backups outside Git.
