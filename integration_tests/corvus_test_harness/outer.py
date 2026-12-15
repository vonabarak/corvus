"""`crv` CLI wrapper used to drive the outer Corvus daemon.

The test harness deliberately never opens a pycapnp connection to the
outer daemon: outer and inner Corvus versions may differ (the inner is
freshly compiled from this source tree; the outer is whatever the
developer has installed). Talking to the outer through its versioned
CLI insulates the tests from outer-side protocol drift.

Every method returns parsed JSON (`crv -o json …`) so callers get
Python dicts/lists, not text to scrape. On non-zero exit, the wrapped
`CrvError` carries the JSON error envelope (if any) plus stderr.
"""

from __future__ import annotations

import json
import os
import shlex
import shutil
import subprocess
from collections.abc import Sequence
from dataclasses import dataclass
from pathlib import Path
from typing import cast

from corvus_client.sizes import format_size
from pydantic import JsonValue

JsonObject = dict[str, JsonValue]


class CrvError(RuntimeError):
    """A `crv` invocation exited non-zero.

    Attributes:
      returncode:  the exit status.
      kind:        the daemon's error kind if the JSON envelope had one
                   (e.g. "vm_not_found", "connection_error"); else None.
      code:        the structured daemon error code, when available.
      message:     the daemon's error message; falls back to stderr.
      stdout:      raw stdout from the failing invocation.
      stderr:      raw stderr from the failing invocation.
      args:        the argv that was executed.
    """

    def __init__(
        self,
        args: Sequence[str],
        returncode: int,
        stdout: str,
        stderr: str,
    ) -> None:
        self.returncode = returncode
        self.stdout = stdout
        self.stderr = stderr
        self.kind: str | None = None
        self.code: str | None = None
        self.message: str | None = None
        # Try to parse a JSON error envelope from stdout (crv -o json
        # writes the envelope there even on error).
        try:
            envelope = json.loads(stdout) if stdout.strip() else None
        except json.JSONDecodeError:
            envelope = None
        if isinstance(envelope, dict) and envelope.get("status") == "error":
            kind = envelope.get("error") or envelope.get("kind")
            code = envelope.get("code")
            self.code = code if isinstance(code, str) else None
            message = envelope.get("message")
            self.kind = kind if isinstance(kind, str) else None
            self.message = message if isinstance(message, str) else None
        msg = self.message or stderr.strip() or f"crv exited {returncode}"
        super().__init__(f"{msg} (argv: {' '.join(shlex.quote(a) for a in args)})")


@dataclass
class Crv:
    """Synchronous `crv` CLI driver.

    Construct with the path to the `crv` binary (defaults to the
    user-installed one under ~/.local/bin; system /usr/bin is a
    fallback, but harness session-start probably wants to assert the
    user binary is in use). Optional `unix_socket` overrides which
    daemon `crv` talks to — useful when running multiple outer
    daemons side-by-side for harness self-tests.
    """

    binary: str
    unix_socket: str | None = None
    extra_env: dict[str, str] | None = None
    # Default subprocess timeout for "quick" calls; long-running ones
    # (build/apply with --wait) pass their own timeout explicitly.
    default_timeout_sec: float = 60.0

    @classmethod
    def autodetect(cls) -> Crv:
        """Find a usable `crv` binary for driving the outer daemon.

        The outer daemon is whatever Corvus install the developer
        is running on the host — typically the `make install`'d
        version under `~/.local/bin`. The inner daemon (running
        in test VMs) is the freshly compiled one from this tree.
        Driving a stable outer daemon with a freshly compiled
        `crv` causes wire-protocol drift the moment a schema
        change lands in `schema/`. So the outer driver picks the
        binary that lives on the operator's `$PATH`, not the
        dev-tree one.

        Preference order:
          1. `$CORVUS_CRV` env override — explicit pin for CI or
             for a developer running against a specific build.
          2. `crv` on `$PATH` — matches the binary the developer
             would type `crv` for outside the tests; usually the
             same build the running outer daemon was installed
             from (`make install`).
          3. `~/.local/bin/crv` — last-ditch fallback for when
             `~/.local/bin` isn't on `$PATH`.

        The freshly-built `.stack-work/install/.../bin/crv` is
        deliberately NOT in the preference list — that binary is
        for the inner daemon (attached to test VMs via virtiofs;
        see 'host_binary.py'). Pin via `$CORVUS_CRV` if you
        really want to drive the outer daemon with it.
        """
        override = os.environ.get("CORVUS_CRV")
        if override:
            override_path = Path(override)
            if not override_path.is_file() or not os.access(override_path, os.X_OK):
                raise RuntimeError(
                    f"$CORVUS_CRV points at {override_path} which is not an executable file"
                )
            return cls(binary=str(override_path))
        found = shutil.which("crv")
        if found:
            return cls(binary=found)
        local = Path.home() / ".local" / "bin" / "crv"
        if local.is_file() and os.access(local, os.X_OK):
            return cls(binary=str(local))
        raise RuntimeError(
            "`crv` not found on $PATH or in ~/.local/bin. Run `make install` (or set $CORVUS_CRV to an explicit path)."
        )

    # ---- raw subprocess machinery ----------------------------------------

    def _argv(self, *extra: str) -> list[str]:
        argv = [self.binary]
        if self.unix_socket:
            argv += ["--socket", self.unix_socket]
        argv.append("-o")
        argv.append("json")
        argv.extend(extra)
        return argv

    def run(
        self,
        *args: str,
        timeout: float | None = None,
        check: bool = True,
        input_bytes: bytes | None = None,
    ) -> JsonValue:
        """Run `crv -o json <args>` and return the parsed JSON payload.

        On non-zero exit (when `check=True`), raises `CrvError`. The
        returned payload is whatever the daemon emitted: a dict for
        show/status envelopes, a list for `vm list`/`disk list`/etc.
        Callers that need a specific shape coerce it locally.
        """
        argv = self._argv(*args)
        env = os.environ.copy()
        if self.extra_env:
            env.update(self.extra_env)
        proc = subprocess.run(
            argv,
            capture_output=True,
            input=input_bytes,
            env=env,
            timeout=timeout or self.default_timeout_sec,
        )
        stdout = proc.stdout.decode("utf-8", errors="replace")
        stderr = proc.stderr.decode("utf-8", errors="replace")
        if proc.returncode != 0:
            if check:
                raise CrvError(argv, proc.returncode, stdout, stderr)
            return {
                "status": "error",
                "stderr": stderr,
                "returncode": proc.returncode,
            }
        # Some commands (`apply --wait`) emit progress events one-per-line
        # before the final envelope. We want the last well-formed JSON
        # object from stdout.
        return _last_json_object(stdout)

    # ---- daemon-level ----------------------------------------------------

    def status(self) -> JsonObject:
        return _as_object(self.run("status"))

    def ping(self) -> None:
        self.run("ping")

    # ---- vm subsystem ----------------------------------------------------

    def vm_list(self) -> list[JsonObject]:
        return _as_list(self.run("vm", "list"), key="vms")

    def vm_show(self, name_or_id: str | int) -> JsonObject:
        return _as_object(self.run("vm", "show", str(name_or_id)))

    def vm_create(
        self,
        name: str,
        *,
        cpu_count: int = 1,
        ram: int = 1073741824,  # 1Gb
        description: str | None = None,
        headless: bool = False,
        guest_agent: bool = False,
        cloud_init: bool = False,
        autostart: bool = False,
    ) -> JsonObject:
        args = ["vm", "create", name, "-c", str(cpu_count), "-m", format_size(ram)]
        if description is not None:
            args += ["-d", description]
        if headless:
            args.append("--headless")
        if guest_agent:
            args.append("--guest-agent")
        if cloud_init:
            args.append("--cloud-init")
        if autostart:
            args.append("--autostart")
        return _as_object(self.run(*args))

    def vm_start(self, name_or_id: str | int, *, wait: bool = False) -> JsonObject:
        args = ["vm", "start", str(name_or_id)]
        if wait:
            args.append("--wait")
        # Boots with cloud-init can comfortably take 90s on a cold cache.
        return _as_object(self.run(*args, timeout=300))

    def vm_stop(
        self,
        name_or_id: str | int,
        *,
        wait: bool = False,
        timeout_sec: int | None = None,
    ) -> JsonObject:
        # `crv vm stop` is graceful only — there's no `--force` (that
        # option only exists on `network stop`). For uncooperative
        # guests, lower `timeout_sec` so the daemon's own watchdog
        # SIGKILLs QEMU once the ACPI shutdown deadline elapses.
        args = ["vm", "stop", str(name_or_id)]
        if wait:
            args.append("--wait")
        if timeout_sec is not None:
            args += ["--timeout", str(timeout_sec)]
        return _as_object(self.run(*args, timeout=180))

    def vm_delete(
        self, name_or_id: str | int, *, keep_disks: bool = False
    ) -> JsonObject:
        args = ["vm", "delete", str(name_or_id)]
        if keep_disks:
            args.append("--keep-disks")
        return _as_object(self.run(*args, timeout=120))

    def vm_exec(
        self,
        name_or_id: str | int,
        command: str,
        *,
        timeout_sec: float = 30.0,
    ) -> JsonObject:
        """Run a shell command inside the VM via the QEMU guest agent.

        Returns the parsed envelope: `{exitcode, stdout, stderr}` (the
        daemon's GuestExecResult shape). Used by tests to drive in-guest
        one-shots (mounting virtiofs shares, probing systemd units) that
        the inner Corvus daemon itself doesn't expose.
        """
        return _as_object(
            self.run("vm", "exec", str(name_or_id), command, timeout=timeout_sec)
        )

    # ---- shared-dir ------------------------------------------------------

    def shared_dir_add(
        self,
        vm: str | int,
        path: str,
        tag: str,
        *,
        cache: str | None = None,
        read_only: bool = False,
    ) -> JsonObject:
        args = ["shared-dir", "add", str(vm), str(path), tag]
        if cache is not None:
            args += ["--cache", cache]
        if read_only:
            args.append("--read-only")
        return _as_object(self.run(*args))

    def shared_dir_list(self, vm: str | int) -> list[JsonObject]:
        """List a VM's shared directories.

        `crv vm show` deliberately omits sharedDirs (the protocol-side
        VmDetails record doesn't carry them), so this is the canonical
        way to inspect them.
        """
        return _as_list(self.run("shared-dir", "list", str(vm)), key="sharedDirs")

    # ---- template / disk -------------------------------------------------

    def template_list(self) -> list[JsonObject]:
        return _as_list(self.run("template", "list"), key="templates")

    def disk_list(self) -> list[JsonObject]:
        return _as_list(self.run("disk", "list"), key="disks")

    def disk_show(self, name_or_id: str | int) -> JsonObject:
        return _as_object(self.run("disk", "show", str(name_or_id)))

    # ---- apply / build ---------------------------------------------------

    def apply(
        self,
        yaml_path: str | Path,
        *,
        wait: bool = True,
        timeout_sec: float = 3600.0,
    ) -> JsonObject:
        args = ["apply", str(yaml_path)]
        if wait:
            args.append("--wait")
        return _as_object(self.run(*args, timeout=timeout_sec))

    # ---- network subsystem -----------------------------------------------

    def network_list(self) -> list[JsonObject]:
        return _as_list(self.run("network", "list"), key="networks")

    def network_start(self, name: str) -> JsonObject:
        return _as_object(self.run("network", "start", name))

    def network_stop(self, name: str, *, force: bool = False) -> JsonObject:
        args = ["network", "stop", name]
        if force:
            args.append("--force")
        return _as_object(self.run(*args))

    def network_delete(self, name: str) -> JsonObject:
        return _as_object(self.run("network", "delete", name))

    def build(
        self,
        yaml_path: str | Path,
        *,
        wait: bool = True,
        timeout_sec: float = 7200.0,
    ) -> JsonObject:
        args = ["build", str(yaml_path)]
        if wait:
            args.append("--wait")
        return _as_object(self.run(*args, timeout=timeout_sec))


def _last_json_object(s: str) -> JsonValue:
    """Parse the last well-formed JSON value printed in `s`.

    The `crv apply --wait` and `crv build --wait` paths interleave
    streaming events (one JSON object per line) with the final
    envelope. Non-streaming commands like `crv vm list` emit a single
    JSON value at the top level — which may be an object (envelope)
    or an array (list-of-items).
    """
    s = s.strip()
    if not s:
        return {}
    # Cheap fast path: a single top-level JSON value.
    try:
        return cast(JsonValue, json.loads(s))
    except json.JSONDecodeError:
        pass
    # Fallback: the last non-empty line that parses as JSON.
    for line in reversed(s.splitlines()):
        line = line.strip()
        if not line:
            continue
        try:
            return cast(JsonValue, json.loads(line))
        except json.JSONDecodeError:
            continue
    return {"raw": s}


def _as_object(payload: JsonValue) -> JsonObject:
    if isinstance(payload, dict):
        return payload
    raise TypeError(f"expected JSON object, got {type(payload).__name__}")


def _as_list(payload: JsonValue, *, key: str) -> list[JsonObject]:
    """Coerce a list command's response to a list-of-dicts.

    `crv -o json` for list commands currently returns a top-level
    JSON array; older daemon versions may instead return an envelope
    `{"<key>": [...], "status": "ok"}`. We accept either shape.
    """
    if isinstance(payload, list):
        return [_as_object(item) for item in payload]
    if isinstance(payload, dict):
        nested = payload.get(key)
        if isinstance(nested, list):
            return [_as_object(item) for item in nested]
        nested = payload.get("data")
        if isinstance(nested, list):
            return [_as_object(item) for item in nested]
    return []
