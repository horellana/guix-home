#!/usr/bin/env python3
"""Registra (o actualiza) claude-statusline.py en ~/.claude/settings.json.

Lo invoca el servicio de activación `claude-statusline` de home-config.scm en
cada `guix home reconfigure`.  Idempotente: solo toca statusLine, y respeta uno
propio del usuario.

Uso: claude-statusline-setup.py <comando-statusline>
"""

import json
import os
import sys
from pathlib import Path

command = sys.argv[1]

settings_path = Path(os.environ["HOME"]) / ".claude" / "settings.json"
settings_path.parent.mkdir(parents=True, exist_ok=True)

try:
    settings = json.loads(settings_path.read_text(encoding="utf-8"))
    if not isinstance(settings, dict):
        settings = {}
except Exception:
    settings = {}

# La pongo si no hay ninguna, y refresco las rutas del store si ya es la nuestra.
current = settings.get("statusLine")
if not isinstance(current, dict) or "claude-statusline" in str(
    current.get("command", "")
):
    settings["statusLine"] = {"type": "command", "command": command}
    settings_path.write_text(json.dumps(settings, indent=2) + "\n", encoding="utf-8")
    print(f"claude-statusline: registrada en {settings_path}")
