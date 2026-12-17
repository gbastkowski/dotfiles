#!/usr/bin/env python3
"""Merge Home Manager's settings into OmO Native's writable configuration."""

import json
import os
from pathlib import Path
import sys
import tempfile


def merge_config(agent_dir, updates):
    pending = []
    # Validate both files before modifying either.
    for name, values in updates.items():
        path = agent_dir / name
        current = json.loads(path.read_text()) if path.exists() else {}
        if not isinstance(current, dict):
            raise ValueError(f"{path} must contain a JSON object")
        merged = {**current, **values}
        if name == "settings.json":
            # Drop only the startup models earlier Ista activations seeded, so
            # OmO's recommended-model selection decides again.
            seeded = {("openai", "gpt-6.1-sol"), ("github-copilot", "gpt-6.1-sol")}
            if (current.get("defaultProvider"), current.get("defaultModel")) in seeded:
                merged.pop("defaultProvider", None)
                merged.pop("defaultModel", None)
        elif name == "mcp.json":
            servers = current.get("mcpServers", {})
            if not isinstance(servers, dict):
                raise ValueError(f"{path}: mcpServers must be a JSON object")
            merged["mcpServers"] = {**servers, **values["mcpServers"]}
        elif name == "models.json":
            disabled = current.get("disabledProviders", [])
            if not isinstance(disabled, list):
                raise ValueError(f"{path}: disabledProviders must be a JSON array")
            merged["disabledProviders"] = list(
                dict.fromkeys([*disabled, *values["disabledProviders"]])
            )
            # OmO rejects models.json without a providers object.
            merged.setdefault("providers", {})
        elif name == "auth.json":
            # Remove only the pass command seeded by the old Ista activation.
            entry = current.get("openai")
            key = entry.get("key") if isinstance(entry, dict) else None
            if (
                isinstance(key, str)
                and key.startswith("!")
                and key.endswith("/bin/pass show ista/openai-api-key")
            ):
                del merged["openai"]
        if merged != current:
            pending.append((path, merged))

    agent_dir.mkdir(parents=True, exist_ok=True, mode=0o700)
    for path, values in pending:
        fd, temporary = tempfile.mkstemp(prefix=f".{path.name}-", dir=agent_dir)
        try:
            with os.fdopen(fd, "w") as stream:
                json.dump(values, stream, indent=2)
                stream.write("\n")
            os.replace(temporary, path)
        finally:
            if os.path.exists(temporary):
                os.unlink(temporary)


def configure(agent_dir):
    agent_dir = Path(agent_dir)
    if (agent_dir / "settings.jsonc").exists():
        raise ValueError("settings.jsonc overrides settings.json; reconcile it first")

    merge_config(
        agent_dir,
        {
            "settings.json": {},
            # Ista uses only GitHub Copilot.
            "models.json": {"disabledProviders": ["openai", "opencode"]},
            "auth.json": {},
        },
    )


if __name__ == "__main__":
    if sys.argv[1] == "mcp":
        merge_config(
            Path(sys.argv[2]), {"mcp.json": {"mcpServers": json.loads(sys.argv[3])}}
        )
    else:
        configure(*sys.argv[1:])
