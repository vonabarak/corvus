"""Windows Server 2025 integration tests.

Ports `WindowsIntegrationSpec` from
[`doc/integration-tests-pre-capnp.md`](../../doc/integration-tests-pre-capnp.md).
A single combined test (`test_lifecycle_cloud_init_and_shared_directory`)
exercises every property of the Windows path in one VM boot:

  * (1a/1b) VM status + healthcheck renewal,
  * (2) `guest_exec` round-trip,
  * (3) `#ps1_sysnative` user-data executes via cloudbase-init,
  * (4) virtiofs share round-trip read/write after the first-boot reboot,
  * (5) QGA binary file round-trip and empty overwrite.

Relies on:
  * QGA + cloudbase-init + WinFSP + the virtio-fs driver baked into
    `windows-server-2025-eval` (see `autounattend.xml` FirstLogon
    Order 2–11).
  * The harness's `VmWindows` wrapper, which boots the image UEFI
    with `guest_agent=True` so the daemon transitions to `running`
    after QGA's first ping. Drive the guest via
    `vm.cap.guest_exec(...)`; no SSH on Windows.
"""

from __future__ import annotations

import base64
import secrets
import threading
import time
from datetime import datetime, timezone
from pathlib import Path
from typing import ClassVar, NoReturn

import pytest
from corvus_client import GuestAgentError, ServerError
from corvus_client.types import GuestAgentStatus
from corvus_test_harness import SingleNodeCase, VmWindows
from corvus_test_harness.vm import _CloudInitOptions, _SharedDirOptions


def _ps(script: str) -> str:
    """Wrap a PowerShell snippet in `powershell -EncodedCommand <base64>`.

    The daemon auto-wraps non-prefixed commands in `cmd.exe /c …`, and
    cmd.exe interprets `|`, `&`, `<`, `>`, `^` inside the line even
    when they're nested inside PowerShell's own quotes. PowerShell's
    `-EncodedCommand` takes a base64-encoded UTF-16LE string, which
    contains none of those metacharacters, so cmd.exe passes it
    through intact and PowerShell decodes + executes the original.
    """
    blob = base64.b64encode(script.encode("utf-16-le")).decode("ascii")
    return f"powershell -EncodedCommand {blob}"


@pytest.mark.slow
class TestWindows(SingleNodeCase):
    """One boot covering every Windows property."""

    base_images: ClassVar[list[str]] = ["windows-server-2025-eval:latest"]

    @pytest.mark.timeout(1200)
    def test_lifecycle_cloud_init_and_shared_directory(self, tmp_path: Path) -> None:
        """All Windows properties covered in a single VM boot.

        Folds together what used to be `test_lifecycle_and_cloud_init`
        and `test_shared_directory`. Phases 1a / 2 / 3 run in order;
        the healthcheck-renewal check (1b) overlaps the long phase-3
        wait by subscribing up front and validating the collected
        timestamps afterwards. Phase 4 (virtiofs round-trip) runs
        once cloudbase-init has finished its first-boot work (which
        includes a guest reboot).
        """
        marker_token = secrets.token_hex(4)
        share_path = f"/tmp/win-share-{secrets.token_hex(4)}"
        self.node.run(f"mkdir -p {share_path}")
        host_token = f"HOST-WROTE-{secrets.token_hex(4)}"
        self.node.run(f"echo {host_token} > {share_path}/from-host.txt")

        class _WinAll(VmWindows):
            def _cloud_init_config(_self) -> _CloudInitOptions:
                user_data = (
                    f"#ps1_sysnative\r\n"
                    f"Set-Content -Path C:\\corvus-marker.txt -Value 'ci-ok-{marker_token}'\r\n"
                )
                return {"user_data": user_data}

            def _shared_dirs(_self) -> list[_SharedDirOptions]:
                return [{"path": share_path, "tag": "winshare"}]

        with _WinAll(self) as vm:
            # The healthcheck-renewal check (1b) only needs two
            # distinct `last_healthcheck` timestamps from the
            # daemon's ~10 s poller — easily satisfied during the
            # long cloud-init wait below. Subscribe up front and
            # validate at the end of phase 5 so the 1b budget
            # overlaps with the unavoidable wait instead of
            # stacking on top of it.
            hc_events: list[datetime] = []
            hc_changed = threading.Condition()
            latest_status: GuestAgentStatus | None = None

            def _on_status(ev: GuestAgentStatus) -> None:
                nonlocal latest_status
                with hc_changed:
                    latest_status = ev
                    if (
                        ev.state == "reachable"
                        and not ev.message
                        and ev.last_healthcheck is not None
                    ):
                        hc_events.append(ev.last_healthcheck)
                    hc_changed.notify_all()

            def _wait_for_healthcheck(timeout: float) -> bool:
                after = datetime.now(timezone.utc)
                with hc_changed:
                    return hc_changed.wait_for(
                        lambda: bool(hc_events and hc_events[-1] > after),
                        timeout=timeout,
                    )

            with vm.cap.subscribe_guest_agent(_on_status):
                # ---- (1a) VM status ---------------------------------
                # `__enter__` only returns once start(wait=True) sees
                # the first QGA ping (daemon transitions to `running`).
                # Belt-and-suspenders: explicitly observe.
                assert vm.cap.show().status == "running"

                # ---- (2) guest-exec works ---------------------------
                r = vm.cap.guest_exec(
                    "cmd.exe /c echo windows-test-ok& echo windows-test-stderr 1>&2& exit /b 7"
                )
                assert r.exit_code == 7, r
                assert r.stdout.strip() == "windows-test-ok", r
                assert r.stderr.strip() == "windows-test-stderr", r

                # Give the periodic probe a turn before the first marker read.
                _wait_for_healthcheck(20)

                # ---- (3) Custom #ps1_sysnative user-data ran --------
                # Give the probe a turn between reads while Cloudbase-Init
                # works. Windows can reboot here, so a missed observation
                # is a reason to keep retrying the marker.
                marker_path = "C:\\corvus-marker.txt"
                found = False
                last_r = None
                last_err: Exception | None = None
                marker_started = time.monotonic()
                marker_deadline = marker_started + 600
                while time.monotonic() < marker_deadline:
                    try:
                        last_r = vm.cap.guest_exec(f"cmd.exe /c type {marker_path}")
                    except (GuestAgentError, ServerError) as e:
                        last_err = e
                    else:
                        last_err = None
                        if (
                            last_r.exit_code == 0
                            and f"ci-ok-{marker_token}" in last_r.stdout
                        ):
                            found = True
                            break
                    _wait_for_healthcheck(
                        min(20, max(0, marker_deadline - time.monotonic()))
                    )
                if not found:
                    # Gather diagnostics from the guest so the failure
                    # log tells us whether cloudbase-init even ran.
                    # Each helper is wrapped in its own try — if QGA
                    # is still flaky we want partial info, not a
                    # swallowed guest-agent error.
                    # Include the daemon status to help diagnose guest recovery.
                    try:
                        daemon_status = vm.cap.show().status
                    except Exception as e:
                        daemon_status = f"<show failed: {e!r}>"

                    svc = self._diagnostic_probe(
                        vm, _ps("(Get-Service cloudbase-init).Status")
                    )
                    log_tail = self._diagnostic_probe(
                        vm,
                        _ps(
                            "$p = 'C:\\Program Files\\Cloudbase Solutions\\Cloudbase-Init\\log\\cloudbase-init.log'; if (Test-Path $p) { Get-Content -Tail 40 -Path $p } else { 'log not present' }"
                        ),
                    )
                    last_desc = (
                        f"last err: {last_err!r}"
                        if last_err is not None
                        else (
                            f"last `type {marker_path}` exit={last_r.exit_code} stdout={last_r.stdout!r} stderr={last_r.stderr!r}"
                            if last_r is not None
                            else "no exec attempted"
                        )
                    )
                    with hc_changed:
                        status_at_failure = latest_status
                    raise AssertionError(
                        f"cloud-init #ps1_sysnative marker missing after {time.monotonic() - marker_started:.1f}s; {last_desc}\n"
                        f"daemon-side VM status: {daemon_status}\n"
                        f"last guest-agent observation: {status_at_failure!r}\n"
                        f"cloudbase-init service: {svc}\n"
                        f"cloudbase-init.log tail probe: {log_tail}"
                    )

                # ---- (4) virtiofs round-trip ------------------------
                # Confirm two misses before attempting one service restart.
                find_deadline = time.monotonic() + 300
                misses = 0
                restart_result = "not attempted"
                last_probe = "not attempted"
                while time.monotonic() < find_deadline:
                    try:
                        drive = self._probe_share(vm, host_token)
                    except GuestAgentError as exc:
                        last_probe = repr(exc)
                    else:
                        if drive is not None:
                            break
                        last_probe = "host sentinel missing"
                        misses += 1
                        if misses == 2 and time.monotonic() < find_deadline:
                            try:
                                restart_result = self._restart_virtiofs(
                                    vm, find_deadline
                                )
                            except GuestAgentError as exc:
                                restart_result = repr(exc)
                    _wait_for_healthcheck(
                        min(15, max(0, find_deadline - time.monotonic()))
                    )
                else:
                    self._raise_share_diagnostic(vm, last_probe, restart_result)

                # Write from the guest, observe on the host.
                guest_token = secrets.token_hex(4)
                w = vm.cap.guest_exec(
                    f"cmd.exe /c echo GUEST-WROTE-{guest_token} > {drive}:\\from-guest.txt"
                )
                assert w.exit_code == 0, w

                out = self.node.run(f"cat {share_path}/from-guest.txt").stdout.decode()
                assert f"GUEST-WROTE-{guest_token}" in out

                # ---- (5) QGA binary file round-trip ----------------
                # Preserve every byte of the binary payload and verify
                # that uploading an empty file clears the guest file.
                source = tmp_path / "source"
                destination = tmp_path / "destination"
                block = bytes(range(256))
                body = block * 128 + block[::-1] * 128 + block * 44
                source.write_bytes(body)
                path = r"C:\Windows\Temp\corvus-guest-file.bin"
                assert vm.cap.upload_from_file(source, path) == len(body)
                assert vm.cap.download_to_file(path, destination) == len(body)
                assert destination.read_bytes() == body
                shorter = b"short replacement\x00"
                source.write_bytes(shorter)
                assert vm.cap.upload_from_file(source, path) == len(shorter)
                assert vm.cap.download_to_file(path, destination) == len(shorter)
                assert destination.read_bytes() == shorter

                source.write_bytes(b"")
                assert vm.cap.upload_from_file(source, path) == 0
                assert vm.cap.download_to_file(path, destination) == 0
                assert destination.read_bytes() == b""

                # ---- (1b) Healthcheck renewal (deferred) -----------
                # The subscription has been collecting
                # `last_healthcheck` timestamps in the background
                # since right after the VM came up. The daemon
                # ticks every ~10 s, so by now we have plenty.
                # Two distinct timestamps with the second strictly
                # later than the first is the renewal proof.
                # Pre-reboot timestamps can both precede the reboot.
                # Require a fresh observation now that the guest is back.
                if not _wait_for_healthcheck(60):
                    with hc_changed:
                        status_at_failure = latest_status
                    pytest.fail(
                        f"QGA health did not recover after the Windows reboot"
                        f"; last guest-agent observation={status_at_failure!r}"
                    )
                with hc_changed:
                    distinct = sorted(set(hc_events))
                if not (len(distinct) >= 2 and distinct[1] > distinct[0]):
                    raise AssertionError(
                        f"guest-agent healthcheck did not renew across the cloud-init wait; observations={distinct!r} — Windows healthcheck-poller regression?"
                    )

    # ---- virtiofs helpers --------------------------------------------------

    def _probe_share(self, vm: VmWindows, token: str) -> str | None:
        result = vm.cap.guest_exec(
            _ps(
                f"foreach ($drive in Get-PSDrive -PSProvider FileSystem) {{ "
                f"if ($drive.Name -notmatch '^[A-Z]$') {{ continue }}; "
                f"$path = Join-Path $drive.Root 'from-host.txt'; "
                f"$content = Get-Content -LiteralPath $path -ErrorAction SilentlyContinue; "
                f"if ($content -ceq '{token}') {{ $drive.Name; break }} }}"
            )
        )
        assert result.exit_code == 0, result
        drive = result.stdout.strip()
        if not drive:
            return None
        assert len(drive) == 1 and drive.upper() in "ABCDEFGHIJKLMNOPQRSTUVWXYZ", result
        return drive

    def _restart_virtiofs(self, vm: VmWindows, mount_deadline: float) -> str:
        def service_state() -> str:
            result = vm.cap.guest_exec(
                _ps(
                    "(Get-Service -Name VirtioFsSvc -ErrorAction Stop).Status.ToString()"
                )
            )
            assert result.exit_code == 0, result
            return result.stdout.strip()

        deadline = min(mount_deadline, time.monotonic() + 30)
        state = service_state()
        if state not in {"Stopped", "StopPending"}:
            stop = vm.cap.guest_exec("cmd.exe /c sc.exe stop VirtioFsSvc")
            if stop.exit_code != 0:
                return f"stop failed: {stop!r}"
        while state != "Stopped" and time.monotonic() < deadline:
            state = service_state()
            if state != "Stopped":
                time.sleep(min(1, max(0, deadline - time.monotonic())))
        if state != "Stopped" or time.monotonic() >= mount_deadline:
            return f"service restart deadline reached (state={state})"
        start = vm.cap.guest_exec("cmd.exe /c sc.exe start VirtioFsSvc")
        return f"start result: {start!r}"

    def _diagnostic_probe(self, vm: VmWindows, cmd: str) -> str:
        try:
            result = vm.cap.guest_exec(cmd)
        except (GuestAgentError, ServerError) as exc:
            return f"{type(exc).__name__}({exc!r})"
        return (
            f"exit={result.exit_code} stdout={result.stdout!r} stderr={result.stderr!r}"
        )

    def _raise_share_diagnostic(
        self, vm: VmWindows, last_probe: str, restart_result: str
    ) -> NoReturn:
        def _probe(cmd: str) -> str:
            return self._diagnostic_probe(vm, cmd)

        svc = _probe(_ps("(Get-Service VirtioFsSvc).Status"))
        winfsp = _probe(
            _ps("(Get-Service WinFsp.Launcher -ErrorAction SilentlyContinue).Status")
        )
        # Enumerate virtio PnP devices. `Status: OK` = driver bound,
        # `Error`/`Unknown` = ConfigManagerErrorCode tells us why.
        pnp = _probe(
            _ps(
                "Get-PnpDevice -Class System -ErrorAction SilentlyContinue | Where-Object {$_.FriendlyName -match 'VirtIO|virtio'} | Select-Object FriendlyName,Status,InstanceId | Format-List | Out-String"
            )
        )
        drives_seen = _probe(
            _ps(
                "Get-PSDrive -PSProvider FileSystem | Select-Object Name,Used,Free | Format-Table | Out-String"
            )
        )
        # `Win32_Volume` lists volumes that may have no drive letter
        # but otherwise look mounted — covers the "viofs presented a
        # volume but Windows refused to assign a letter" case.
        volumes = _probe(
            _ps(
                "Get-CimInstance Win32_Volume | Select-Object DriveLetter,Label,FileSystem,Capacity | Format-Table | Out-String"
            )
        )
        # Windows event log entries from VirtioFsSvc / WinFsp —
        # usually the most direct signal when the service started
        # but the mount didn't.
        events = _probe(
            _ps(
                "Get-WinEvent -LogName Application -MaxEvents 200 -ErrorAction SilentlyContinue | Where-Object {$_.ProviderName -match 'virtio|VirtIO|WinFsp'} | Select-Object -First 10 TimeCreated,LevelDisplayName,Message | Format-List | Out-String"
            )
        )
        raise AssertionError(
            f"virtiofs share never mounted (host sentinel missing)\n"
            f"Last mount probe: {last_probe}\n"
            f"VirtioFsSvc recovery: {restart_result}\n"
            f"VirtioFsSvc status: {svc}\n"
            f"WinFsp.Launcher status: {winfsp}\n"
            f"virtio PnP devices: {pnp}\n"
            f"FileSystem PSDrives seen: {drives_seen}\n"
            f"Win32_Volume entries: {volumes}\n"
            f"VirtioFsSvc/WinFsp event log: {events}"
        )
