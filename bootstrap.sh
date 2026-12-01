cat <<'EOF' > ~/dev/data-analysis-msc/bootstrap.sh
#!/usr/bin/env bash
set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
VENV_DIR="${VENV_DIR:-$REPO_ROOT/.venv}"

cd "$REPO_ROOT"

echo "=== 1. Setting up Python virtual environment ($VENV_DIR) ==="
if ! command -v python3 >/dev/null 2>&1; then
  echo "Error: python3 not found. Please install Python 3 first."
  exit 1
fi

if [ ! -d "$VENV_DIR" ]; then
  if ! python3 -m venv "$VENV_DIR"; then
    rm -rf "$VENV_DIR"
    echo "Error: Failed to create venv (on Debian/Ubuntu, install python3-venv):"
    echo "  sudo apt update && sudo apt install -y python3-full python3-venv"
    exit 1
  fi
fi

if [ ! -x "$VENV_DIR/bin/python" ]; then
  echo "Error: $VENV_DIR exists but $VENV_DIR/bin/python is missing."
  echo "Remove $VENV_DIR and re-run this script."
  exit 1
fi

"$VENV_DIR/bin/python" -m pip install --upgrade pip
if [ -f "$REPO_ROOT/requirements.txt" ]; then
  "$VENV_DIR/bin/python" -m pip install -r "$REPO_ROOT/requirements.txt"
fi

if ! "$VENV_DIR/bin/python" -c "import ipykernel" >/dev/null 2>&1; then
  "$VENV_DIR/bin/python" -m pip install ipykernel
fi

"$VENV_DIR/bin/python" -m ipykernel install \
  --user \
  --name=data-analysis-msc \
  --display-name="Python (data-analysis-msc)"

echo "=== Setup complete ==="
EOF
chmod +x ~/dev/data-analysis-msc/bootstrap.sh