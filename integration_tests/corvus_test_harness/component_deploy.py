"""Per-test-class cert minting + deploy orchestration.

Thin layer on top of :mod:`corvus_admin.ca` and
:mod:`corvus_admin.deploy`. The integration harness uses this
instead of calling deploy_* directly so each call site can stay
short and the bookkeeping (per-VM client cert directory on the
host) lives in one place.

Two shapes a test class might want:

* :func:`deploy_full_stack` — daemon + nodeagent + netd onto one
  VM. Used by :class:`SingleNodeCase` and by every node in
  :class:`TwoDaemonsCase` (each gets its own CA), plus by the
  alpha node in :class:`OneDaemonTwoNodesCase`.

* :func:`deploy_agents_only` — nodeagent + netd onto a VM that
  isn't running a daemon. Used by the beta node in
  :class:`OneDaemonTwoNodesCase`; the daemon side talks to it
  over mTLS as ``corvus-node:beta`` / ``corvus-netd:beta``
  (which is why beta still needs *its own* cert pair, signed by
  the same CA as alpha).
"""

from __future__ import annotations

from dataclasses import dataclass
from pathlib import Path

from corvus_admin import ca, deploy, store

from .runner import USER_SYSTEMCTL, NodeShellRunner
from .ssh import NodeShell

# systemd unit names match the production install (see
# gentoo-rescue's `corvus-test-node-base` assets and `systemd/`). corvus-admin's
# deploy helpers default to these names so the harness doesn't
# need to override them.
DAEMON_UNIT = "corvus.service"
NODE_AGENT_UNIT = "corvus-nodeagent.service"
NETD_UNIT = "corvus-netd.service"
SQLITE_PATH = "/home/corvus/.local/share/corvus/corvus.db"


@dataclass
class CaContext:
    """One CA + its admin store + the cached host-side client trio.

    The harness creates one per test class (or two, for
    :class:`TwoDaemonsCase`). Lifetime is class-scoped — the
    pytest tmpdir holding the admin store gets cleaned up by
    pytest's own fixture teardown.
    """

    store: store.AdminStore
    client_cert_pem: bytes
    client_key_pem: bytes

    @classmethod
    def new(cls, root: Path, *, client_name: str = "harness") -> CaContext:
        """Build a fresh CA rooted at *root* and mint a client
        cert under ``client_name``. The CA's private key never
        leaves *root* — make it a per-class tmpdir."""

        root.mkdir(parents=True, exist_ok=True)
        admin_store = store.AdminStore(root)
        ca.init_ca(admin_store)
        client = ca.issue_cert(
            admin_store, role=ca.ROLE_CLIENT, name=client_name, ip=None
        )
        return cls(
            store=admin_store,
            client_cert_pem=client.cert_pem,
            client_key_pem=client.key_pem,
        )

    @property
    def ca_pem(self) -> bytes:
        """The CA cert PEM, suitable for dropping next to the
        client cert in the host-side cert dir."""
        return self.store.ca_cert_path.read_bytes()

    def mint_host_cert_dir(
        self,
        *,
        role: str,
        name: str,
        root: Path,
    ) -> Path:
        """Mint a fresh cert+key under *role*+name and lay it
        out (alongside the CA cert) in a per-call subdir of
        *root*. Returns the directory.

        Filenames follow the harness-wide convention
        (``ca.crt``, ``<role>.crt``, ``<role>.key``) so the
        result can be passed straight to a Python client's
        ``cert_dir=`` kwarg, or to
        :func:`corvus_client._tls.build_client_bundle`.

        Used by tests that need to dial an agent directly —
        e.g. ``test_netd_smoke``'s direct-to-netd
        :class:`NetdClient`, which must present a
        ``corvus-daemon:…`` cert because netd's CN-prefix
        check refuses anything else. Cert/key are not
        re-deployed remotely: this is a host-side artefact for
        the Python side of the handshake only.
        """

        issued = ca.issue_cert(self.store, role=role, name=name, ip=None)
        dir_ = root / f"{role}-{name}"
        dir_.mkdir(parents=True, exist_ok=True)
        (dir_ / "ca.crt").write_bytes(self.ca_pem)
        (dir_ / f"{role}.crt").write_bytes(issued.cert_pem)
        key = dir_ / f"{role}.key"
        key.write_bytes(issued.key_pem)
        key.chmod(0o600)
        return dir_


# ---------------------------------------------------------------------------
# Deploy helpers


def deploy_full_stack(
    ca_ctx: CaContext,
    shell: NodeShell,
    *,
    node_name: str,
    node_ip: str,
    host_cert_root: Path,
) -> Path:
    """Mint + push daemon, nodeagent, netd certs onto one VM and
    enable + start the three units.

    Returns the host-side cert directory holding ``ca.crt`` +
    ``corvus-client.{crt,key}`` so the harness's pycapnp client
    can dial this node with ``Client(host=…, cert_dir=…)``.

    ``host_cert_root`` is typically a pytest tmpdir; we create a
    per-VM subdir under it so the cert trio can live alongside
    the other test artefacts for that class.

    All three deploys use the same :class:`NodeShellRunner` label.
    The label flows into
    the admin-store index's ``deployed_to`` column so
    ``corvus-admin list`` / future renew can see where each cert
    landed.
    """

    deploy_agents_only(ca_ctx, shell, node_name=node_name, node_ip=node_ip)
    runner = NodeShellRunner(shell, label=f"vsock:{node_name}")
    # Tests exercise the shutdown RPC and expect a clean exit to stay stopped.
    dropin = f"~/.config/systemd/user/{DAEMON_UNIT}.d"
    runner.mkdir_p(dropin)
    runner.copy_bytes(
        (
            b'[Service]\n'
            b'Restart=on-failure\n'
        ),
        f"{dropin}/integration-test.conf",
        mode=0o644,
        sudo=False,
    )
    deploy.deploy_daemon(
        ca_ctx.store,
        runner,
        listen_ip=node_ip,
        user_service=True,
        binary_path="/opt/corvus/bin/corvus",
        database=SQLITE_PATH,
        log_level="debug",
    )
    return _write_host_cert_dir(ca_ctx, host_cert_root, node_name)


def deploy_agents_only(
    ca_ctx: CaContext,
    shell: NodeShell,
    *,
    node_name: str,
    node_ip: str,
) -> None:
    """Mint + push nodeagent + netd certs onto a VM (no daemon).

    Used for the beta node in :class:`OneDaemonTwoNodesCase`:
    alpha's daemon dials beta's agents over mTLS, so beta still
    needs its own cert pair (one per agent), signed by the
    *same* CA as alpha so alpha's daemon trusts them. No host
    cert dir returned — there's no client to open against this
    node's (non-existent) daemon.
    """

    runner = NodeShellRunner(shell, label=f"vsock:{node_name}")
    shell.run("systemctl is-active --quiet opt-corvus-bin.mount")
    # Deployment and test probes can exceed the generator's 50 SSH
    # connections per 30 seconds on this disposable node.
    shell.run(
        "\n".join(
            (
                "set -e",
                "dropin=/run/systemd/system/sshd-vsock.socket.d",
                'sudo -n mkdir -p "$dropin"',
                "printf '%s\\n' '[Socket]' 'PollLimitIntervalSec=0' |",
                '    sudo -n tee "$dropin/integration-test.conf" >/dev/null',
                "sudo -n systemctl daemon-reload",
                "sudo -n systemctl restart sshd-vsock.socket",
                "sudo -n loginctl enable-linger corvus",
            )
        )
    )
    shell.run(
        f"timeout 30s sh -c 'until {USER_SYSTEMCTL} show-environment "
        f">/dev/null; do sleep 0.1; done'"
    )
    _reset_failed(runner, NETD_UNIT)
    # netd first; nodeagent has no Wants on netd but ordering by
    # dependency keeps both deploy paths symmetric.
    deploy.deploy_netd(
        ca_ctx.store,
        runner,
        name=node_name,
        ip=node_ip,
        user_service=False,
        install_unit=False,
    )
    deploy.deploy_node(
        ca_ctx.store,
        runner,
        name=node_name,
        ip=node_ip,
        user_service=True,
        binary_path="/opt/corvus/bin/corvus-nodeagent",
        log_level="debug",
    )


# ---------------------------------------------------------------------------
# Internals


def _reset_failed(runner: NodeShellRunner, *units: str) -> None:
    """Allow the existing system unit to start after a failed attempt."""
    runner.run(
        ["systemctl", "reset-failed", *units],
        sudo=True,
        check=False,
    )


def _write_host_cert_dir(ca_ctx: CaContext, root: Path, node_name: str) -> Path:
    """Write the trio that ``corvus_client._tls.build_client_bundle``
    expects under ``<root>/<node_name>/``. Returns that path so
    callers can plug it into ``Client(cert_dir=…)``.

    Same filename convention as :class:`corvus_admin.deploy.deploy_client`:

      * ``ca.crt``                     (mode 0644)
      * ``corvus-client.crt``          (mode 0644)
      * ``corvus-client.key``          (mode 0600)
    """

    dir = root / node_name
    dir.mkdir(parents=True, exist_ok=True)
    (dir / "ca.crt").write_bytes(ca_ctx.ca_pem)
    (dir / "corvus-client.crt").write_bytes(ca_ctx.client_cert_pem)
    (dir / "corvus-client.key").write_bytes(ca_ctx.client_key_pem)
    (dir / "corvus-client.key").chmod(0o600)
    return dir
