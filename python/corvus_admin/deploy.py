"""High-level deploy recipes.

Each ``deploy_*`` function mints (or reuses) the role's cert,
drops the three files (ca.crt, <role>.crt, <role>.key) into the
target's cert dir, fixes permissions, and (re)starts the relevant
systemd unit. The runner abstraction (local vs SSH) keeps the
recipes generic.

Conventions:

* System paths default to ``/etc/corvus/``. The ``--user-service``
  variant lands under ``~/.config/corvus/`` instead — that
  matches the current ``make install`` flow where the daemon runs
  as a user systemd service.
* Cert files are mode 0644; key files are mode 0600. We do **not**
  chown the key to a corvus group; the deploy step assumes the
  daemon / agent runs as whichever user owns the install. If the
  operator wants a stricter regime they'll bake it into the
  systemd unit's ``User=`` directive.
* Restart commands fail loudly. ``corvus-admin deploy …`` is meant
  to be the operator's smoke test of the whole pipeline; a
  silent restart that did nothing would be worse than a clear
  error.
"""

from __future__ import annotations

import datetime as dt
import json
import re
import uuid
from collections.abc import Sequence
from dataclasses import dataclass
from pathlib import Path

from corvus_admin import ca, store
from corvus_admin import systemd as systemd_mod
from corvus_admin.runner import Runner, for_target

# Default renewal window. Refusing to renew earlier than this stops
# operators from rolling certs constantly for no reason; --force
# bypasses it for the "I think a key leaked, get me out of here"
# case.
RENEW_WINDOW = dt.timedelta(days=30)


# System install paths. Keep these constants in sync with the
# Haskell-side default search path (Corvus.Tls.defaultCertSearchPath
# tries $XDG_CONFIG_HOME/corvus first, then /etc/corvus).
SYSTEM_CERT_DIR = "/etc/corvus"
SYSTEM_CERT_MODE = 0o644
SYSTEM_KEY_MODE = 0o600
SYSTEM_DATABASE_PATH = "/var/lib/corvus/corvus.db"
USER_DATABASE_PATH = "~/.local/share/corvus/corvus.db"
SYSTEM_DIR_MODE = 0o755


@dataclass
class DeployPlan:
    """What deploy_* is about to do, before it does it. Returned
    unconditionally from every deploy_* recipe (also under
    ``dry_run=True``, where it's the only side-effect) so callers
    can print a preview and tests can assert on the layout."""

    role: str
    name: str
    target: str
    cert_dir: str
    service_unit: str
    user_service: bool


# ---------------------------------------------------------------------------
# Daemon


def deploy_daemon(
    admin_store: store.AdminStore,
    runner: Runner,
    *,
    listen_ip: str | None,
    additional_ips: Sequence[str] = (),
    user_service: bool = False,
    reuse_uuid: str | None = None,
    binary_path: str | None = None,
    database: str | None = None,
    log_level: str = "info",
    install_unit: bool = True,
    dry_run: bool = False,
) -> DeployPlan:
    """Mint a daemon cert (CN ``corvus-daemon:<uuid>``) and deploy
    it to *runner*'s target. The UUID is fresh each call unless
    *reuse_uuid* is passed; rotating the daemon's identity by
    accident would orphan every node row, so the CLI surfaces
    this as ``--rotate-identity``.

    Installs the systemd unit (rendered against ``binary_path``,
    ``database`` and ``log_level``) before restarting. The
    default ``binary_path`` is ``~/.local/bin/corvus`` for user
    mode and ``/usr/local/bin/corvus`` for system mode. Pass
    ``install_unit=False`` to keep an existing custom unit on the
    target — the deploy still pushes certs and restarts the
    service, but does not rewrite the unit file.

    When ``dry_run=True``, the function returns the DeployPlan
    without minting a cert, pushing files, or restarting the
    unit. The plan's CN is computable from the inputs, so the
    caller still gets a meaningful preview.
    """

    if reuse_uuid is not None:
        daemon_uuid = reuse_uuid
    else:
        daemon_uuid = str(uuid.uuid4())

    plan = _plan(
        role=ca.ROLE_DAEMON,
        name=daemon_uuid,
        target=runner.label,
        user_service=user_service,
        service_unit="corvus.service",
    )
    if dry_run:
        return plan

    issued = ca.issue_cert(
        admin_store,
        role=ca.ROLE_DAEMON,
        name=daemon_uuid,
        ip=listen_ip,
        additional_ips=additional_ips,
    )
    _drop_cert_trio(admin_store, runner, issued, plan)
    _install_and_restart(
        runner,
        plan,
        component="daemon",
        binary_path=binary_path,
        database=database,
        log_level=log_level,
        install_unit=install_unit,
    )
    issued.record.deployed_to = runner.label
    issued.record.user_service = user_service
    admin_store.record(issued.record)
    return plan


# ---------------------------------------------------------------------------
# Node agent


def deploy_node(
    admin_store: store.AdminStore,
    runner: Runner,
    *,
    name: str,
    ip: str | None,
    user_service: bool = False,
    binary_path: str | None = None,
    log_level: str = "info",
    install_unit: bool = True,
    dry_run: bool = False,
) -> DeployPlan:
    """Mint and deploy a ``corvus-node:<name>`` cert.

    Installs the systemd unit (rendered against ``binary_path`` and
    ``log_level``) before restarting. The default ``binary_path``
    is ``~/.local/bin/corvus-nodeagent`` for user mode and
    ``/usr/local/bin/corvus-nodeagent`` for system mode. Pass
    ``install_unit=False`` to keep an existing custom unit on the
    target.

    When ``dry_run=True``, returns the DeployPlan without minting
    or touching the target.
    """

    plan = _plan(
        role=ca.ROLE_NODE,
        name=name,
        target=runner.label,
        user_service=user_service,
        service_unit="corvus-nodeagent.service",
    )
    if dry_run:
        return plan

    issued = ca.issue_cert(
        admin_store,
        role=ca.ROLE_NODE,
        name=name,
        ip=ip,
    )
    _drop_cert_trio(admin_store, runner, issued, plan)
    _install_and_restart(
        runner,
        plan,
        component="nodeagent",
        binary_path=binary_path,
        log_level=log_level,
        install_unit=install_unit,
    )
    issued.record.deployed_to = runner.label
    issued.record.user_service = user_service
    admin_store.record(issued.record)
    return plan


# ---------------------------------------------------------------------------
# Netd


def deploy_netd(
    admin_store: store.AdminStore,
    runner: Runner,
    *,
    name: str,
    ip: str | None,
    user_service: bool = False,
    binary_path: str | None = None,
    log_level: str = "info",
    install_unit: bool = True,
    dry_run: bool = False,
) -> DeployPlan:
    """Mint and deploy a ``corvus-netd:<name>`` cert.

    netd needs ``CAP_NET_ADMIN`` and so always runs as a system
    service; passing ``user_service=True`` will fail at unit
    render time. ``binary_path`` defaults to
    ``/usr/local/bin/corvus-netd``. Pass ``install_unit=False`` to
    keep an existing custom unit on the target.

    When ``dry_run=True``, returns the DeployPlan without minting
    or touching the target.
    """

    plan = _plan(
        role=ca.ROLE_NETD,
        name=name,
        target=runner.label,
        user_service=user_service,
        service_unit="corvus-netd.service",
    )
    if dry_run:
        return plan

    issued = ca.issue_cert(
        admin_store,
        role=ca.ROLE_NETD,
        name=name,
        ip=ip,
    )
    _drop_cert_trio(admin_store, runner, issued, plan)
    _install_and_restart(
        runner,
        plan,
        component="netd",
        binary_path=binary_path,
        log_level=log_level,
        install_unit=install_unit,
    )
    issued.record.deployed_to = runner.label
    issued.record.user_service = user_service
    admin_store.record(issued.record)
    return plan


# ---------------------------------------------------------------------------
# Web (corvus-web — HTTP/WS gateway). No cert minted: corvus-web
# talks to the local daemon over a Unix socket by default. When
# the operator points it at a remote daemon over TCP, they configure
# the client cert via @corvus-admin deploy client@ separately —
# corvus-web picks it up from $XDG_CONFIG_HOME/corvus the same way
# `crv` does.


def deploy_web(
    runner: Runner,
    *,
    user_service: bool = True,
    binary_path: str | None = None,
    bind_host: str = "127.0.0.1",
    bind_port: int = 8080,
    log_level: str = "info",
    install_unit: bool = True,
    dry_run: bool = False,
) -> DeployPlan:
    """Render and install the @corvus-web.service@ systemd unit
    and (re)start it. Unlike daemon / node / netd this is a
    cert-less deploy — corvus-web has no role in the mTLS PKI; it
    runs as a thin HTTP gateway in front of an existing daemon
    socket.

    Defaults to a user-mode service: corvus-web binds to localhost
    only and forwards to the local daemon's Unix socket, so it
    rarely needs root. Pass ``user_service=False`` for the
    system-systemd variant (cert dir under /etc/corvus,
    /etc/systemd/system, enable via system systemctl).

    When ``dry_run=True`` returns the DeployPlan without touching
    the target.
    """

    plan = _plan(
        role="corvus-web",
        name="",
        target=runner.label,
        user_service=user_service,
        service_unit="corvus-web.service",
    )
    if dry_run:
        return plan

    _install_and_restart(
        runner,
        plan,
        component="web",
        binary_path=binary_path,
        log_level=log_level,
        bind_host=bind_host,
        bind_port=bind_port,
        install_unit=install_unit,
    )
    return plan


# ---------------------------------------------------------------------------
# Client (admin's own client cert)


def deploy_client(
    admin_store: store.AdminStore,
    *,
    name: str,
    dry_run: bool = False,
) -> store.IssuedRecord | None:
    """Mint a client cert and drop it into the admin's own
    ``$XDG_CONFIG_HOME/corvus/`` so ``crv`` finds it without
    further flags. No service to restart, no remote — client
    certs are always local.

    The plan documents client certs as XDG-only (never
    /etc/corvus); this is enforced here by going through
    :func:`store.default_client_dir` and not the runner.

    When ``dry_run=True`` returns ``None`` and writes nothing; the
    caller is expected to print a synthetic preview built from
    *name* and :func:`store.default_client_dir`.
    """

    if dry_run:
        return None

    issued = ca.issue_cert(
        admin_store,
        role=ca.ROLE_CLIENT,
        name=name,
        ip=None,
    )
    client_dir = store.default_client_dir()
    client_dir.mkdir(mode=0o700, parents=True, exist_ok=True)

    ca_pem = ca.ca_cert_pem(admin_store)
    _local_atomic_write(client_dir / "ca.crt", ca_pem, mode=0o644)
    _local_atomic_write(client_dir / "corvus-client.crt", issued.cert_pem, mode=0o644)
    _local_atomic_write(client_dir / "corvus-client.key", issued.key_pem, mode=0o600)

    issued.record.deployed_to = f"local:{client_dir}"
    admin_store.record(issued.record)
    return issued.record


# ---------------------------------------------------------------------------
# Internals


def _plan(
    *,
    role: str,
    name: str,
    target: str,
    user_service: bool,
    service_unit: str,
) -> DeployPlan:
    if user_service:
        # Match the user-systemd layout produced by `make
        # install`: cert dir under ~/.config/corvus, unit under
        # `systemctl --user`.
        cert_dir = "~/.config/corvus"
    else:
        cert_dir = SYSTEM_CERT_DIR
    return DeployPlan(
        role=role,
        name=name,
        target=target,
        cert_dir=cert_dir,
        service_unit=service_unit,
        user_service=user_service,
    )


def _drop_cert_trio(
    admin_store: store.AdminStore,
    runner: Runner,
    issued: ca.IssuedCert,
    plan: DeployPlan,
) -> None:
    """Push ca.crt + <role>.crt + <role>.key into the target's
    cert dir with the right modes. The filenames match the
    Haskell-side ``roleFilename`` constants in ``Corvus.Tls``."""

    sudo = not plan.user_service
    runner.mkdir_p(plan.cert_dir, mode=SYSTEM_DIR_MODE, sudo=sudo)

    cert_basename = issued.record.role  # e.g. "corvus-daemon"
    ca_pem = ca.ca_cert_pem(admin_store)

    runner.copy_bytes(
        ca_pem,
        f"{plan.cert_dir}/ca.crt",
        mode=SYSTEM_CERT_MODE,
        sudo=sudo,
    )
    runner.copy_bytes(
        issued.cert_pem,
        f"{plan.cert_dir}/{cert_basename}.crt",
        mode=SYSTEM_CERT_MODE,
        sudo=sudo,
    )
    runner.copy_bytes(
        issued.key_pem,
        f"{plan.cert_dir}/{cert_basename}.key",
        mode=SYSTEM_KEY_MODE,
        sudo=sudo,
    )


def _install_and_restart(
    runner: Runner,
    plan: DeployPlan,
    *,
    component: str,
    binary_path: str | None,
    log_level: str = "info",
    database: str | None = None,
    bind_host: str | None = None,
    bind_port: int | None = None,
    install_unit: bool = True,
) -> None:
    """Render + install the systemd unit (when ``install_unit`` is
    True), daemon-reload, then enable-now + restart. The unit file
    is rewritten on every deploy so renewals automatically pick up
    binary-path or database changes. Setting ``install_unit``
    False keeps an existing custom unit on the target; the deploy
    still pushes certs and restarts the service.

    ``bind_host`` / ``bind_port`` are consumed by the ``web``
    template only — passing them for other components is a no-op
    (the templates don't reference the variables)."""

    mode: systemd_mod.InstallMode = "user" if plan.user_service else "system"
    if install_unit:
        effective_bin = _resolve_binary_path(runner, component, mode, binary_path)
        effective_database = database
        if component == "daemon":
            effective_database = _resolve_database(runner, mode, database)
            _prepare_database_path(runner, mode, effective_database)
        # Each template consumes a subset of these kwargs; the
        # ones it doesn't reference are silently ignored by Jinja.
        render_kwargs: dict[str, object] = {
            "binary_path": effective_bin,
            "log_level": log_level,
        }
        if effective_database is not None:
            render_kwargs["database"] = effective_database
        if bind_host is not None:
            render_kwargs["bind_host"] = bind_host
        if bind_port is not None:
            render_kwargs["bind_port"] = bind_port
        unit_text = systemd_mod.render_unit(component, mode=mode, **render_kwargs)  # type: ignore[arg-type]
        systemd_mod.install_unit(
            runner, component=component, mode=mode, content=unit_text
        )
        systemd_mod.daemon_reload(runner, mode=mode)
    # `enable --now` is friendlier than `restart` for first-time
    # deploys (the unit may not be enabled yet); follow it with an
    # explicit restart to pick up any cert rotation.
    systemd_mod.enable_now(runner, unit=plan.service_unit, mode=mode)
    systemd_mod.restart(runner, unit=plan.service_unit, mode=mode)


_BINARY_NAMES: dict[str, str] = {
    "daemon": "corvus",
    "nodeagent": "corvus-nodeagent",
    "netd": "corvus-netd",
    "web": "corvus-web",
}


def deploy_task_cleanup(
    runner: Runner,
    *,
    database: str,
    user_service: bool,
    binary_path: str | None = None,
    older_than: str = "1y",
    on_calendar: str = "*-*-* 03:00:00",
    dry_run: bool = False,
) -> list[str]:
    from corvus_admin.task_cleanup import is_postgres, retention, validate_database

    validate_database(database)
    retention(older_than)
    if not is_postgres(database) and not Path(database).is_absolute():
        raise ValueError("scheduled SQLite cleanup requires an absolute database path")
    if not on_calendar or "\n" in on_calendar or "\r" in on_calendar:
        raise ValueError("provide a single systemd calendar expression")

    mode: systemd_mod.InstallMode = "user" if user_service else "system"
    unit_dir = (
        systemd_mod.SYSTEMD_USER_DIR if user_service else systemd_mod.SYSTEMD_SYSTEM_DIR
    )
    components = ("task-cleanup", "task-cleanup-timer")
    if dry_run:
        return [
            f"{unit_dir}/{systemd_mod.unit_filename(component)}"
            for component in components
        ]

    if binary_path is None:
        binary_path = (
            runner.which("corvus-admin")
            if user_service
            else "/usr/local/bin/corvus-admin"
        )
    if binary_path is None or not Path(binary_path).is_absolute():
        raise ValueError(
            "install corvus-admin on the target or pass an absolute --binary-path"
        )
    runner.run(["test", "-x", binary_path], sudo=not user_service)
    runner.run(["systemd-analyze", "calendar", "--", on_calendar], capture=True)
    config_name = "corvus-task-cleanup.database"
    runner.mkdir_p(unit_dir, mode=0o755, sudo=not user_service)
    runner.copy_bytes(
        database.encode(),
        f"{unit_dir}/{config_name}",
        mode=0o600,
        sudo=not user_service,
    )
    config_path = f"{unit_dir}/{config_name}"
    if config_path.startswith("~/"):
        config_path = "%h/" + config_path[2:]
    binary_arg = json.dumps(
        binary_path.replace("%", "%%").replace("$", "$$"), ensure_ascii=False
    )
    database_arg = json.dumps(config_path, ensure_ascii=False)
    paths = [
        systemd_mod.install_unit(
            runner,
            component=component,
            mode=mode,
            content=systemd_mod.render_unit(
                component,
                mode=mode,
                binary_path=binary_arg,
                older_than=older_than,
                on_calendar=on_calendar,
                database_file=database_arg,
            ),
        )
        for component in components
    ]
    systemd_mod.daemon_reload(runner, mode=mode)
    systemd_mod.enable_now(
        runner, unit=systemd_mod.unit_filename("task-cleanup-timer"), mode=mode
    )
    return paths


def _resolve_binary_path(
    runner: Runner,
    component: str,
    mode: systemd_mod.InstallMode,
    explicit: str | None,
) -> str:
    """Pick the absolute binary path to bake into ``ExecStart=``.

    systemd does not expand ``~`` in ``ExecStart``, so we MUST
    produce an absolute path here. Resolution order:

    1. ``explicit`` (operator passed ``--binary-path``).
    2. ``runner.which(<binary>)`` — asks the target host where the
       binary actually lives on its $PATH. Picks up package
       installs (``/usr/bin/<bin>``) and ``make install`` layouts
       (``~/.local/bin/<bin>``) alike, and returns the right
       absolute path even on remote SSH targets.
    3. ``systemd_mod.default_binary_path(...)`` as a last resort,
       but only when it's already an absolute path. The ``~/``
       defaults are skipped at this stage — they'd just produce a
       broken ``ExecStart=``.

    Raises :class:`RunnerError` when none of the above produce an
    absolute path.
    """

    if explicit is not None:
        return explicit
    binary_name = _BINARY_NAMES[component]
    found = runner.which(binary_name)
    if found:
        return found
    default = systemd_mod.default_binary_path(component, mode=mode)
    if default.startswith("/"):
        return default
    from corvus_admin.runner import RunnerError

    raise RunnerError(
        f"could not locate {binary_name!r} on {runner.label} (`command -v {binary_name}` returned nothing). Install it on the target or pass --binary-path explicitly."
    )


_URI_RE = re.compile(r"^[A-Za-z][A-Za-z0-9+.-]*:")


def _is_postgres_database(database: str) -> bool:
    lowered = database.lower()
    return lowered.startswith("postgresql://") or lowered.startswith("postgres://")


def _is_sqlite_database(database: str) -> bool:
    return database == ":memory:" or not _URI_RE.match(database)


def _default_database(runner: Runner, mode: systemd_mod.InstallMode) -> str:
    if mode == "system":
        return SYSTEM_DATABASE_PATH
    result = runner.run(
        ["sh", "-lc", f'printf %s "$HOME{USER_DATABASE_PATH[1:]}"'],
        capture=True,
        sudo=False,
    )
    return result.stdout


def _resolve_database(
    runner: Runner,
    mode: systemd_mod.InstallMode,
    explicit: str | None,
) -> str:
    return explicit if explicit is not None else _default_database(runner, mode)


def _prepare_database_path(
    runner: Runner,
    mode: systemd_mod.InstallMode,
    database: str,
) -> None:
    if not _is_sqlite_database(database) or database == ":memory:":
        return
    parent = str(Path(database).parent)
    if parent in ("", "."):
        return
    runner.mkdir_p(parent, mode=0o700, sudo=mode == "system")


# ---------------------------------------------------------------------------
# Renewal


class RenewError(RuntimeError):
    """Raised when renewal can't proceed: cert isn't due yet, no
    matching record exists, or the target label can't be reused."""


def find_record(
    admin_store: store.AdminStore,
    *,
    role: str,
    name: str | None = None,
) -> store.IssuedRecord:
    """Find an issued cert by role and (for non-daemon roles) name.
    Raises :class:`RenewError` when nothing matches. The daemon
    is a special case: there's only one row with role
    ``corvus-daemon``, so the name is ignored."""

    records = list(admin_store.iter_records())
    if role == ca.ROLE_DAEMON:
        matches = [r for r in records if r.role == role]
        if len(matches) > 1:
            raise RenewError(
                f"multiple daemon records exist; admin store should have at most one — found {len(matches)}"
            )
    else:
        if name is None:
            raise ValueError(f"role {role!r} requires a name argument")
        matches = [r for r in records if r.role == role and r.name_or_uuid == name]
    if not matches:
        raise RenewError(
            f"no issued cert for role={role!r}"
            + (f" name={name!r}" if name is not None else "")
        )
    return matches[0]


def runner_label_to_target(label: str) -> str:
    """Reverse-engineer a runner target from the label we stored
    in :attr:`IssuedRecord.deployed_to`. ``"local"`` stays
    ``"local"``; ``"ssh:user@host"`` becomes ``"user@host"``;
    ``"local:<path>"`` (used for client deploys) raises — clients
    don't go through a runner."""

    if label == "local":
        return "local"
    if label.startswith("ssh:"):
        return label[len("ssh:") :]
    if label.startswith("local:"):
        raise RenewError(
            f"deploy target {label!r} is a local file path, not a runner target — use `deploy client` to re-mint a client cert"
        )
    raise RenewError(f"can't reuse target label {label!r} for renew")


def needs_renewal(
    record: store.IssuedRecord, *, now: dt.datetime | None = None
) -> bool:
    """True iff *record* expires within :data:`RENEW_WINDOW`. The
    CLI uses this both for the default behaviour (refuse if still
    well-in-date) and the documented ``--auto`` filter (Phase 4
    follow-up)."""

    now = now or dt.datetime.now(dt.timezone.utc)
    expires = dt.datetime.fromisoformat(record.expires_at)
    return (expires - now) <= RENEW_WINDOW


def renew_daemon(
    admin_store: store.AdminStore,
    *,
    target: str | None = None,
    force: bool = False,
    dry_run: bool = False,
) -> DeployPlan:
    """Re-mint + redeploy the daemon cert. Reuses the existing
    daemon UUID so the identity stays stable across renewals.
    ``target`` defaults to the original deploy target (parsed off
    ``IssuedRecord.deployed_to``); pass an explicit value to
    rehome the daemon to a different host (rare).
    """

    rec = find_record(admin_store, role=ca.ROLE_DAEMON)
    _check_due(rec, force=force)
    runner = for_target(target or runner_label_to_target(rec.deployed_to or ""))
    # rec.user_service is None for legacy records (predates the
    # field). Default to False (system-service) — that's what the
    # old code unconditionally assumed.
    additional_ips = rec.extra.get("additional_ips", [])
    return deploy_daemon(
        admin_store,
        runner,
        listen_ip=rec.ip,
        additional_ips=[str(ip) for ip in additional_ips]
        if isinstance(additional_ips, list)
        else (),
        user_service=bool(rec.user_service),
        reuse_uuid=rec.name_or_uuid,
        dry_run=dry_run,
    )


def renew_node(
    admin_store: store.AdminStore,
    *,
    name: str,
    target: str | None = None,
    force: bool = False,
    dry_run: bool = False,
) -> DeployPlan:
    rec = find_record(admin_store, role=ca.ROLE_NODE, name=name)
    _check_due(rec, force=force)
    runner = for_target(target or runner_label_to_target(rec.deployed_to or ""))
    return deploy_node(
        admin_store,
        runner,
        name=name,
        ip=rec.ip,
        user_service=bool(rec.user_service),
        dry_run=dry_run,
    )


def renew_netd(
    admin_store: store.AdminStore,
    *,
    name: str,
    target: str | None = None,
    force: bool = False,
    dry_run: bool = False,
) -> DeployPlan:
    rec = find_record(admin_store, role=ca.ROLE_NETD, name=name)
    _check_due(rec, force=force)
    runner = for_target(target or runner_label_to_target(rec.deployed_to or ""))
    return deploy_netd(
        admin_store,
        runner,
        name=name,
        ip=rec.ip,
        user_service=bool(rec.user_service),
        dry_run=dry_run,
    )


def renew_client(
    admin_store: store.AdminStore,
    *,
    name: str,
    force: bool = False,
    dry_run: bool = False,
) -> store.IssuedRecord | None:
    rec = find_record(admin_store, role=ca.ROLE_CLIENT, name=name)
    _check_due(rec, force=force)
    return deploy_client(admin_store, name=name, dry_run=dry_run)


def _check_due(record: store.IssuedRecord, *, force: bool) -> None:
    if force:
        return
    if not needs_renewal(record):
        expires = dt.datetime.fromisoformat(record.expires_at)
        remaining = expires - dt.datetime.now(dt.timezone.utc)
        days = max(0, int(remaining.total_seconds() // 86400))
        raise RenewError(
            f"cert {record.cn} is still valid for {days} days (renewal window is {RENEW_WINDOW.days}d); pass --force to renew anyway"
        )


def _local_atomic_write(path: Path, data: bytes, *, mode: int) -> None:
    import os

    path.parent.mkdir(mode=0o700, parents=True, exist_ok=True)
    tmp = path.with_suffix(path.suffix + ".tmp")
    fd = os.open(str(tmp), os.O_WRONLY | os.O_CREAT | os.O_TRUNC, mode)
    try:
        with os.fdopen(fd, "wb") as f:
            f.write(data)
    except Exception:
        try:
            os.unlink(tmp)
        finally:
            raise
    os.replace(tmp, path)
    os.chmod(path, mode)
