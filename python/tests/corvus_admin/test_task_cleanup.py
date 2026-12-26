import sqlite3
from datetime import datetime, timezone
from pathlib import Path

import pytest
from click.testing import CliRunner
from corvus_admin import cli, deploy, task_cleanup

CUTOFF = datetime(2025, 1, 1, tzinfo=timezone.utc)


@pytest.fixture
def database(tmp_path: Path) -> Path:
    path = tmp_path / "corvus.db"
    with sqlite3.connect(path) as db:
        db.executescript(
            "\n"
            "            CREATE TABLE schema_version (id INTEGER PRIMARY KEY, version INTEGER);\n"
            "            INSERT INTO schema_version VALUES (1, 17);\n"
            "            CREATE TABLE task (\n"
            "                id INTEGER PRIMARY KEY,\n"
            "                parent INTEGER REFERENCES task(id),\n"
            "                result TEXT,\n"
            "                started_at TEXT\n"
            "            );\n"
            "            CREATE INDEX task_parent_idx ON task(parent);\n"
            "            INSERT INTO task VALUES\n"
            "                (1, NULL, 'success', '2024-12-31T23:59:59.999Z'),\n"
            "                (2, NULL, 'success', '2025-01-01T00:00:00Z'),\n"
            "                (3, NULL, 'success', '2025-01-01 00:00:00.001');\n"
            "            "
        )
    return path


def test_cleanup_retains_tasks_at_the_cutoff(database: Path) -> None:
    assert task_cleanup.cleanup(str(database), CUTOFF) == 1
    with sqlite3.connect(database) as db:
        assert db.execute("SELECT id FROM task ORDER BY id").fetchall() == [(2,), (3,)]


def test_cleanup_uses_default_user_database(
    database: Path, tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    monkeypatch.setenv("HOME", str(tmp_path))
    default_path = Path(deploy.USER_DATABASE_PATH).expanduser()
    default_path.parent.mkdir(parents=True)
    database.rename(default_path)

    result = CliRunner().invoke(cli.main, ["task", "cleanup", "1d"])

    assert result.exit_code == 0, result.output
    assert "Deleted 3 tasks." in result.output


def test_cleanup_reports_missing_default_user_database(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    monkeypatch.setenv("HOME", str(tmp_path))

    result = CliRunner().invoke(cli.main, ["task", "cleanup", "28d"])

    assert result.exit_code == 1
    assert (
        f"Default database file not found: {Path(deploy.USER_DATABASE_PATH).expanduser()}"
        in result.output
    )
    assert "--database" in result.output


def test_cleanup_reports_a_busy_database_without_deleting_tasks(
    database: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    connect = sqlite3.connect

    def connect_without_wait(
        database: str, *, uri: bool, timeout: float, isolation_level: None
    ) -> sqlite3.Connection:
        return connect(database, uri=uri, timeout=0, isolation_level=isolation_level)

    with connect(database) as writer:
        writer.execute("BEGIN IMMEDIATE")
        monkeypatch.setattr(sqlite3, "connect", connect_without_wait)
        with pytest.raises(task_cleanup.CleanupError, match=r"locked.*Deleted 0 tasks"):
            task_cleanup.cleanup(str(database), CUTOFF)
        assert writer.execute("SELECT count(*) FROM task").fetchone() == (3,)

    assert task_cleanup.cleanup(str(database), CUTOFF) == 1
