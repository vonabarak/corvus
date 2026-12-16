"""Adapter from :class:`NodeShell` to :class:`corvus_admin.runner.Runner`.

The harness reaches every test-node via SSH-over-VSOCK
(:class:`integration_tests.corvus_test_harness.ssh.NodeShell`).
Corvus-admin's deploy code is written against a small
:class:`Runner` ABC with ``copy_bytes`` / ``run`` / ``mkdir_p``
methods; the production tool ships :class:`LocalRunner` and
:class:`SshRunner`. Wrapping ``NodeShell`` in a Runner-shaped
class lets the harness drive corvus-admin's existing
:func:`deploy_daemon` / :func:`deploy_node` / :func:`deploy_netd`
through its existing transport without paramiko or duplicate
plumbing.
"""

from __future__ import annotations

import base64
import shlex

from corvus_admin.runner import Runner, RunnerError, RunResult

from .ssh import NodeShell

USER_SYSTEMCTL = (
    "env XDG_RUNTIME_DIR=/run/user/$(id -u) "
    "DBUS_SESSION_BUS_ADDRESS=unix:path=/run/user/$(id -u)/bus systemctl --user"
)


class NodeShellRunner(Runner):
    """``Runner`` implementation that pipes every operation through
    a :class:`NodeShell`.

    Construction is cheap; the underlying ``NodeShell`` is what
    actually holds the VSOCK CID + key path. One ``NodeShellRunner``
    per test-node per deploy pass.
    """

    def __init__(self, shell: NodeShell, *, label: str | None = None) -> None:
        self._shell = shell
        # The label flows through to ``IssuedRecord.deployed_to`` so
        # the admin store's index distinguishes per-node deploys.
        # Format mirrors :class:`corvus_admin.runner.SshRunner`'s
        # ``ssh:<target>`` for consistency: ``vsock:<cid>`` is what
        # an operator would type if there were a real CLI form.
        self.label = label or f"vsock:{shell.cid}"

    # ------------------------------------------------------------------
    # File copy

    def copy_bytes(
        self,
        data: bytes,
        remote_path: str,
        *,
        mode: int,
        sudo: bool = True,
    ) -> None:
        """Push *data* to *remote_path* with the given Unix mode.

        Done in three SSH round-trips: base64-encode locally,
        decode into a staging file (the corvus user writes), then
        ``install`` it atomically into the final path with the
        right mode + owner. The base64 step lets us ship the
        bytes through ``NodeShell.run``'s positional-string argv
        without worrying about quoting, and keeps key files
        intact even when OpenSSL writes 8-bit PEM.

        Privileged copies retain the existing corvus ownership.
        """
        if not isinstance(remote_path, str) or not remote_path:
            raise ValueError(f"invalid remote_path {remote_path!r}")
        remote_path = self._expand_home(remote_path)
        encoded = base64.b64encode(data).decode("ascii")
        staging = f"/tmp/corvus-admin.{self._shell.cid}.{_safe_basename(remote_path)}"
        decode_cmd = f"set -e; printf '%s' {shlex.quote(encoded)} | base64 -d > {shlex.quote(staging)}"
        self._shell.run(decode_cmd, check=True)
        try:
            self.run(
                [
                    "install",
                    *(["-o", "corvus", "-g", "corvus"] if sudo else []),
                    "-m",
                    oct(mode)[2:],
                    staging,
                    remote_path,
                ],
                sudo=sudo,
                check=True,
            )
        finally:
            self.run(["rm", "-f", staging], check=False)

    # ------------------------------------------------------------------
    # Command execution

    def run(
        self,
        argv: list[str],
        *,
        check: bool = True,
        sudo: bool = False,
        capture: bool = False,
    ) -> RunResult:
        """Run *argv* in the test-node via SSH.

        ``capture`` is silently ignored — :class:`NodeShell` always
        captures, and the harness needs the output to diagnose
        deploy failures anyway. ``check=False`` mirrors
        :class:`LocalRunner`'s contract: don't raise on non-zero
        exit; the caller decides.
        """

        if argv[:2] == ["systemctl", "--user"] and not sudo:
            cmd_str = USER_SYSTEMCTL + " " + shlex.join(argv[2:])
        else:
            cmd_str = shlex.join(argv)
        if sudo:
            cmd_str = "sudo -n " + cmd_str
        proc = self._shell.run(cmd_str, check=False)
        stdout = proc.stdout.decode("utf-8", errors="replace") if proc.stdout else ""
        stderr = proc.stderr.decode("utf-8", errors="replace") if proc.stderr else ""
        result = RunResult(
            returncode=proc.returncode,
            stdout=stdout,
            stderr=stderr,
        )
        if check and proc.returncode != 0:
            # Bake stdout + stderr into the message because the
            # harness's pytest failure path surfaces the exception
            # repr, not the typed attributes — without this the
            # operator sees the rc but not the journalctl-style
            # systemd diagnostic that came back over the pipe.
            tail = ""
            if stderr.strip():
                tail += (
                    f"\n"
                    f"stderr:\n"
                    f"{stderr.strip()}"
                )
            if stdout.strip():
                tail += (
                    f"\n"
                    f"stdout:\n"
                    f"{stdout.strip()}"
                )
            raise RunnerError(
                f"command failed on {self.label} (rc={proc.returncode}): {cmd_str}{tail}",
                stderr=stderr,
            )
        return result

    # ------------------------------------------------------------------
    # mkdir -p

    def mkdir_p(self, path: str, *, mode: int = 0o755, sudo: bool = False) -> None:
        """``install -d -m <mode> <path>``.

        Goes through :meth:`run` so the sudo wrapping + error
        translation match the rest of the Runner surface."""

        self.run(
            ["install", "-d", "-m", oct(mode)[2:], self._expand_home(path)],
            sudo=sudo,
        )

    @property
    def home(self) -> str:
        if not hasattr(self, "_guest_home"):
            home = self._shell.run('printf %s "$HOME"').stdout.decode().strip()
            if not home.startswith("/"):
                raise RunnerError("Cannot resolve guest home directory")
            self._guest_home = home
        return self._guest_home

    def _expand_home(self, path: str) -> str:
        return self.home + path[1:] if path.startswith("~/") else path

    def which(self, name: str) -> str | None:
        """Resolve *name* on the test node's $PATH. The test image
        bakes corvus binaries into /opt/corvus/bin (mounted via
        virtiofs from the host stack-install dir), which is on
        every shell's $PATH — no login-shell trick required."""

        proc = self._shell.run(f"command -v {shlex.quote(name)}", check=False)
        if proc.returncode != 0:
            return None
        out = proc.stdout.decode("utf-8", errors="replace").strip()
        return out or None


# ---------------------------------------------------------------------------
# helpers


def _safe_basename(path: str) -> str:
    """Turn a remote path into a staging-friendly basename. The
    path may have slashes; the basename keeps the last segment
    and strips anything that would mis-interpret as shell
    metacharacters (paranoid — Corvus' cert filenames are
    `[a-z\\-.]+`)."""

    last = path.rsplit("/", 1)[-1]
    safe: list[str] = []
    for ch in last:
        safe.append(ch if ch.isalnum() or ch in "-_." else "_")
    return "".join(safe) or "blob"


# Re-export for callers that want to assert the Runner contract
# without importing corvus_admin themselves.
__all__: list[str] = ["NodeShellRunner"]
