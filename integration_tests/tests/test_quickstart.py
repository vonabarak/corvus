"""End-to-end test for ``corvus-admin quickstart``.

Boots a bare integration-test node (no pre-deployed certs, no
running corvus services), installs corvus + corvus-admin from the
mounted source tree, then runs ``corvus-admin quickstart`` as the
``corvus`` user and verifies the resulting deployment:

* all five Corvus executables resolve on ``$PATH``
* the daemon and nodeagent user services are active
* the netd system service is active
* ``crv`` talks to the daemon over its Unix socket
* the Python ``corvus_client`` library connects over the same
  socket and returns a sensible ``status()``
* the daemon has a Node row recording the just-registered host

The class fixture is custom (not ``SingleNodeCase``) because the
default class fixture would invoke ``corvus-admin deploy …``
itself, defeating the purpose of testing the one-shot path.

**Image prerequisite:** the test-node image must carry the
Python build deps that corvus-admin needs (``dev-python/{pip,
click,cryptography,jinja,pyyaml,pycapnp}``). The portage tree
isn't mounted on a *running* test node, so the deps cannot be
emerged at test time. They are baked into gentoo-rescue's
``corvus-test-node-base``. To refresh the integration node from the
published base, run:

    make image-rebuild IMAGE=corvus-test-node
"""

from __future__ import annotations

import shlex
import subprocess
import sys
import time
from collections.abc import Iterator

import pytest
from corvus_test_harness import Crv, HostBinary, ImageReady, TestNode
from corvus_test_harness.cases import IntegrationTestCase, state_for
from corvus_test_harness.sqlite import SqliteDatabase
from corvus_test_harness.topology import NodeSpec, Topology

# Where the harness mounts the host's repo when ``attach_source=True``.
SRC_MOUNT = "/mnt/corvus"

# User on the node that runs everything (matches the test-node
# image's home dir + Postgres role).
NODE_USER = "corvus"


# ---------------------------------------------------------------------------
# Helpers


def _run(
    node: TestNode,
    cmd: str,
    *,
    user: str = NODE_USER,
    check: bool = True,
    timeout_sec: float = 120.0,
) -> subprocess.CompletedProcess[bytes]:
    """``node.run`` wrapper that decodes stdout/stderr and exposes
    both via a small dataclass so assertions read cleanly."""

    cp = node.run(cmd, user=user, check=check, timeout_sec=timeout_sec)
    return cp


def _user_env_prefix() -> str:
    """Shell snippet to export $PATH + $XDG_RUNTIME_DIR so a
    non-interactive SSH session reaches the user-systemd bus
    AND finds binaries pip-installed under ``~/.local/bin``.

    ``loginctl enable-linger corvus`` (run once in the fixture)
    keeps the user manager alive across SSH sessions; this prefix
    just makes sure each command we shell into sees the same env
    the user manager exports."""

    return "export XDG_RUNTIME_DIR=/run/user/$(id -u); export DBUS_SESSION_BUS_ADDRESS=unix:path=$XDG_RUNTIME_DIR/bus; export PATH=$HOME/.local/bin:/opt/corvus/bin:$PATH; "


def _shrun(
    node: TestNode,
    body: str,
    *,
    user: str = NODE_USER,
    check: bool = True,
    timeout_sec: float = 120.0,
) -> subprocess.CompletedProcess[bytes]:
    """Run a multi-line shell snippet with the user env prefix."""

    full = _user_env_prefix() + body
    return _run(
        node,
        f"bash -c {shlex.quote(full)}",
        user=user,
        check=check,
        timeout_sec=timeout_sec,
    )


# ---------------------------------------------------------------------------
# Test class


QUICKSTART_DATABASE = "/home/corvus/.local/share/corvus/quickstart-test.db"


class TestQuickstart(IntegrationTestCase):
    """``corvus-admin quickstart`` bootstraps a one-node deployment.

    The class fixture brings up a single node with the source tree
    attached at ``/mnt/corvus`` and pip-installs corvus into the
    ``corvus`` user's site-packages — the test methods then drive
    quickstart and verify the resulting state."""

    NODES = ("quickstart",)

    # ---- Class fixture override ----------------------------------------

    @pytest.fixture(scope="class", autouse=True)
    @classmethod
    def _class_topology(
        cls,
        request: pytest.FixtureRequest,
        crv: Crv,
        image_ready: ImageReady,
        host_binary: HostBinary,
        session_test_network: str,
    ) -> Iterator[None]:
        """Bring up the bare node + install corvus-admin from source.

        Differs from the default :class:`IntegrationTestCase`
        fixture in three ways:

        1. ``attach_source=True`` so ``/mnt/corvus`` exposes the
           repo to the node (we need to pip-install corvus there).
        2. We skip ``deploy_certs()`` — quickstart will mint and
           deploy its own certs.
        3. We skip ``node.client()`` — there is no daemon to dial
           until quickstart starts one.
        """

        cls = request.cls
        assert cls is not None
        state = state_for(cls)
        topology: Topology | None = None
        try:
            topology = Topology(
                crv,
                image_ready,
                host_binary,
                class_name=cls.__name__,
                network_name=session_test_network,
                attach_source=True,
            ).__enter__()
            # init_cas is required by Topology's invariants even
            # though we won't call deploy_certs(): the case fixture
            # would otherwise raise on teardown when walking the
            # CA registry.
            topology.init_cas(("shared",))
            sys.stderr.write(f"[harness] booting bare node for {cls.__qualname__}\n")
            sys.stderr.flush()
            topology.boot_nodes([NodeSpec(name) for name in cls.NODES])
            node = topology.nodes[0]
            _bootstrap_node(node)
            state.topology = topology
        except BaseException as exc:
            import traceback

            state.setup_failed = True
            state.setup_error = f"{type(exc).__name__}: {exc}"
            sys.stderr.write(f"[harness] {cls.__qualname__} class fixture failed:\n")
            traceback.print_exc(file=sys.stderr)
            sys.stderr.flush()
            if topology is not None:
                try:
                    topology.finalize(leak_on_failure=True)
                except Exception:
                    pass
                state.topology = None
            yield
            return

        try:
            yield
        finally:
            t = state.topology
            state.topology = None
            if t is not None:
                leak = state.first_failure is not None or state.setup_failed
                try:
                    t.finalize(leak_on_failure=leak)
                except Exception as e:
                    sys.stderr.write(
                        f"[harness] finalize failed for {cls.__qualname__}: {e}\n"
                    )
                    sys.stderr.flush()

    @property
    def node(self) -> TestNode:
        return self.nodes[0]

    # ---- Tests ---------------------------------------------------------

    def test_01_all_required_binaries_on_path(self) -> None:
        """Every executable quickstart needs resolves via ``which``."""

        for binary in (
            "corvus",
            "corvus-nodeagent",
            "corvus-netd",
            "crv",
            "corvus-admin",
        ):
            cp = _shrun(self.node, f"which {binary}")
            path = cp.stdout.decode().strip()
            assert path, (
                f"{binary!r} not on $PATH (stderr: {cp.stderr.decode().strip()})"
            )

    def test_02_quickstart_succeeds(self) -> None:
        """``corvus-admin quickstart`` runs to completion on a fresh node.

        Bump the healthcheck timeout: the test-node VM's user-systemd
        cold-starts the daemon, runs migrations, and waits for the
        nodeagent supervisor's first dial — all of which routinely
        eat past the 15s production default.
        """

        cp = _shrun(
            self.node,
            f"corvus-admin quickstart --node-name self --listen-ip 127.0.0.1 "
            f"--healthcheck-timeout 60 --database {QUICKSTART_DATABASE}",
            check=False,
            timeout_sec=180.0,
        )
        assert cp.returncode == 0, (
            f"quickstart failed (rc={cp.returncode}).\n"
            f"--- stdout ---\n"
            f"{cp.stdout.decode(errors='replace')}\n"
            f"--- stderr ---\n"
            f"{cp.stderr.decode(errors='replace')}"
        )

    def test_03_daemon_user_service_active(self) -> None:
        cp = _shrun(
            self.node,
            "systemctl --user is-active corvus.service",
            check=False,
        )
        assert cp.returncode == 0 and b"active" in cp.stdout, (
            f"corvus.service (user) not active.\n"
            f"stdout: {cp.stdout.decode().strip()!r} stderr: {cp.stderr.decode().strip()!r}"
        )

    def test_04_nodeagent_user_service_active(self) -> None:
        cp = _shrun(
            self.node,
            "systemctl --user is-active corvus-nodeagent.service",
            check=False,
        )
        assert cp.returncode == 0 and b"active" in cp.stdout, (
            f"corvus-nodeagent.service (user) not active.\n"
            f"stdout: {cp.stdout.decode().strip()!r} stderr: {cp.stderr.decode().strip()!r}"
        )

    def test_05_netd_system_service_active(self) -> None:
        cp = _shrun(
            self.node,
            "systemctl is-active corvus-netd.service",
            check=False,
        )
        assert cp.returncode == 0 and b"active" in cp.stdout, (
            f"corvus-netd.service (system) not active.\n"
            f"stdout: {cp.stdout.decode().strip()!r} stderr: {cp.stderr.decode().strip()!r}"
        )

    def test_task_cleanup_user_timer(self) -> None:
        timer = "corvus-task-cleanup.timer"
        service = "corvus-task-cleanup.service"
        _shrun(
            self.node,
            f"systemctl --user is-enabled {timer} && systemctl --user is-active {timer}",
        )
        timer_contents = _shrun(self.node, f"systemctl --user cat {timer}").stdout
        service_contents = _shrun(self.node, f"systemctl --user cat {service}").stdout
        assert b"OnCalendar=*-*-* 03:00:00" in timer_contents
        assert b"Persistent=true" in timer_contents
        assert b"Type=oneshot" in service_contents
        assert b"task cleanup 1y" in service_contents
        with SqliteDatabase(self.node, QUICKSTART_DATABASE) as database:
            database.execute(
                "INSERT INTO task (started_at, subsystem, command, result, client_name) VALUES "
                "('2000-01-01 00:00:00', 'vm', 'old', 'success', 'quickstart-test'), "
                "('2099-01-01 00:00:00', 'vm', 'recent', 'success', 'quickstart-test')"
            )
            _shrun(self.node, f"systemctl --user start {service}")
            assert database.query(
                "SELECT command FROM task WHERE client_name = 'quickstart-test'"
            ) == [["recent"]]

    def test_06_crv_status_works(self) -> None:
        """The CLI talks to the user-mode daemon via its Unix
        socket (no TCP listener on a quickstart install)."""

        cp = _shrun(self.node, "crv status", check=False)
        assert cp.returncode == 0, (
            f"`crv status` failed (rc={cp.returncode}).\n"
            f"stdout: {cp.stdout.decode(errors='replace')}\n"
            f"stderr: {cp.stderr.decode(errors='replace')}"
        )
        # Default output includes a version line; be loose to
        # tolerate cosmetic changes.
        assert cp.stdout, "crv status returned empty stdout"

    def test_07_python_client_works_via_unix_socket(self) -> None:
        """``corvus_client.Client`` connects over the same socket."""

        snippet = "from corvus_client import Client; import os, json; sock = os.path.join(os.environ['XDG_RUNTIME_DIR'], 'corvus', 'corvus.sock'); c = Client(unix_socket=sock); info = c.status(); print(json.dumps({'protocol_version': info.protocol_version})); c.close()"
        cp = _shrun(self.node, f"python3 -c {shlex.quote(snippet)}", check=False)
        assert cp.returncode == 0, (
            f"corvus_client status call failed (rc={cp.returncode}).\n"
            f"stdout: {cp.stdout.decode(errors='replace')}\n"
            f"stderr: {cp.stderr.decode(errors='replace')}"
        )
        out = cp.stdout.decode().strip()
        assert "protocol_version" in out, f"unexpected output: {out!r}"

    def test_08_quickstart_registered_self_node(self) -> None:
        """``corvus-admin quickstart`` should have run ``crv node add``
        for the self node — verify the daemon has a row for it."""

        cp = _shrun(self.node, "crv node list", check=False)
        assert cp.returncode == 0, (
            f"`crv node list` failed: {cp.stderr.decode(errors='replace')}"
        )
        output = cp.stdout.decode()
        assert "self" in output, (
                f"node 'self' not registered. crv node list output:\n"
                f"{output}"
            )


# ---------------------------------------------------------------------------
# Bootstrap


def _bootstrap_node(node: TestNode) -> None:
    """One-time per-class prep: enable linger, ensure pip, install
    corvus from the mounted source tree.

    Idempotent — re-running over a leaked node is safe.
    """
    sys.stderr.write("[quickstart-test] enabling linger for corvus user\n")
    sys.stderr.flush()
    # loginctl needs root.
    _run(node, "sudo loginctl enable-linger corvus", user=NODE_USER)
    # Wait for the user manager to come up (linger starts it async).
    deadline = time.monotonic() + 30.0
    while time.monotonic() < deadline:
        cp = _run(
            node,
            "test -S /run/user/$(id -u corvus)/bus",
            user=NODE_USER,
            check=False,
        )
        if cp.returncode == 0:
            break
        time.sleep(0.5)
    else:
        raise RuntimeError(
            "user-systemd bus did not appear within 30s of enable-linger"
        )

    sys.stderr.write("[quickstart-test] verifying /mnt/corvus mount\n")
    sys.stderr.flush()
    cp = _run(node, f"test -d {SRC_MOUNT}/python/corvus_admin", check=False)
    if cp.returncode != 0:
        raise RuntimeError(
            f"source tree not visible at {SRC_MOUNT} — did Topology(attach_source=True) succeed?"
        )

    sys.stderr.write("[quickstart-test] installing corvus into ~corvus/.local\n")
    sys.stderr.flush()
    # The virtiofs mount is read-only, but setuptools' egg_info step
    # wants to write `corvus.egg-info/` inside the source dir. Copy
    # to a writable scratch dir first.
    #
    # Copy only the package inputs. Host build directories can contain
    # symlinks to paths outside the virtiofs mount; dereferencing them
    # in the guest makes rsync fail with code 23. ``-L`` is needed for
    # ``python/corvus_client/schema -> ../../schema`` so setuptools
    # sees the Cap'n Proto schema files. ``--relative`` retains the
    # package directory layout below the ``/./`` marker.
    # * ``--no-build-isolation`` reuses the node-installed
    #   setuptools instead of fetching one from pypi — the
    #   test-node has no internet, so build-env bootstrap would
    #   otherwise fail with a NameResolutionError on ``pypi.org``.
    # * ``--break-system-packages`` so PEP 668 doesn't refuse a
    #   user-site install on distros that ship EXTERNALLY-MANAGED.
    # * ``--no-deps`` skips dependency resolution entirely. The
    #   test image's emerge step pre-installs every direct +
    #   transitive dep corvus needs (pycapnp, pyyaml, cryptography,
    #   click, jinja2, fastapi, uvicorn, ...) — so pip has nothing
    #   to fetch. Without ``--no-deps``, pip sees ``uvicorn
    #   [standard]>=0.30`` in pyproject.toml and tries to install
    #   the `standard` extras' transitive deps (e.g.
    #   python-dotenv) from PyPI — which fails with "Network is
    #   unreachable" on the air-gapped test node.
    # Exclude Python tool caches and generated package metadata, which
    # can be unreadable to the guest user through the virtiofs mount.
    _shrun(
        node,
        f"rm -rf $HOME/corvus-src && rsync -aL --relative --exclude=.mypy_cache --exclude=.ruff_cache --exclude=.pytest_cache --exclude='__pycache__' --exclude='*.egg-info' {SRC_MOUNT}/./pyproject.toml {SRC_MOUNT}/./python/ {SRC_MOUNT}/./schema/ {SRC_MOUNT}/./integration_tests/corvus_test_harness/ $HOME/corvus-src/ && python3 -m pip install --user --quiet --break-system-packages --no-build-isolation --no-deps $HOME/corvus-src",
        timeout_sec=300.0,
    )
