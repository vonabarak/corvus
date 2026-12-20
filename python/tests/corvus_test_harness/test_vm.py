from unittest.mock import MagicMock

import pytest
from corvus_test_harness.vm import Vm


@pytest.fixture
def vm_cap() -> tuple[Vm, MagicMock]:
    case = MagicMock()
    client = case.clients[0]
    cap = client.vms.create.return_value
    return Vm(case, name="test-vm"), cap


@pytest.mark.parametrize("during_start", [True, False])
def test_vm_dumps_console_before_deletion(
    vm_cap: tuple[Vm, MagicMock],
    capsys: pytest.CaptureFixture[str],
    during_start: bool,
) -> None:
    vm, cap = vm_cap
    stream = cap.serial_console.return_value.__enter__.return_value
    stream.read.side_effect = [b"begin" + b"x" * 16384, b"end\xff", b""]
    failure = RuntimeError("test failure")
    if during_start:
        cap.start.side_effect = failure

    output_at_deletion: list[str] = []
    cap.delete.side_effect = lambda **kwargs: output_at_deletion.append(
        capsys.readouterr().err
    )
    with pytest.raises(RuntimeError) as caught, vm:
        raise failure
    assert caught.value is failure
    cap.delete.assert_called_once_with(force=True)
    assert output_at_deletion == [
        (
            "test-vm serial console:\n"
            "begin"
        ) + "x" * 16384 + "end\ufffd\n"
    ]
    stream.read.assert_called()
    cap.serial_console.return_value.__exit__.assert_called_once()


def test_vm_preserves_failure_and_partial_console_on_read_error(
    vm_cap: tuple[Vm, MagicMock], capsys: pytest.CaptureFixture[str]
) -> None:
    vm, cap = vm_cap
    stream = cap.serial_console.return_value.__enter__.return_value
    stream.read.side_effect = [b"boot output", OSError("read failed")]

    with pytest.raises(pytest.fail.Exception, match="original failure"), vm:
        pytest.fail("original failure")

    assert capsys.readouterr().err == (
        "test-vm serial console unavailable: read failed\n"
        "test-vm serial console:\n"
        "boot output\n"
    )
    cap.delete.assert_called_once_with(force=True)


def test_vm_skips_console_on_success_skip_and_graphical_failure(
    vm_cap: tuple[Vm, MagicMock],
) -> None:
    vm, cap = vm_cap
    with vm:
        pass
    with pytest.raises(pytest.skip.Exception), vm:
        pytest.skip("skip")
    vm.headless = False
    with pytest.raises(RuntimeError), vm:
        raise RuntimeError("graphical VM failed")

    cap.serial_console.assert_not_called()
