"""Direct database maintenance for completed task history."""

from __future__ import annotations

import re
import sqlite3
from datetime import datetime, timedelta, timezone
from pathlib import Path


def retention(period: str) -> timedelta:
    match = re.fullmatch(r"([1-9][0-9]{0,5})([dwy])", period)
    if match is None:
        raise ValueError("use a positive duration such as 90d, 12w, or 1y")
    amount, unit = match.groups()
    return timedelta(days=int(amount) * {"d": 1, "w": 7, "y": 365}[unit])


def is_postgres(database: str) -> bool:
    return database.lower().startswith(("postgresql://", "postgres://"))


def validate_database(database: str) -> None:
    if not database or database == ":memory:" or "\n" in database or "\r" in database:
        raise ValueError("cleanup requires a persistent database")
    if not is_postgres(database) and re.match(r"^[A-Za-z][A-Za-z0-9+.-]*:", database):
        raise ValueError("use a PostgreSQL URL or SQLite file path")


# Walk to the roots of active tasks, then protect their complete trees.
# A leaf can be deleted only while all its ancestors are still present.
DELETE_BATCH = (
    "\n"
    "WITH RECURSIVE active_ancestors(id, parent) AS (\n"
    "    SELECT id, parent FROM task WHERE result IN ('running', 'not_started')\n"
    "    UNION\n"
    "    SELECT task.id, task.parent FROM task JOIN active_ancestors a ON task.id = a.parent\n"
    "), protected(id) AS (\n"
    "    SELECT id FROM active_ancestors WHERE parent IS NULL\n"
    "    UNION\n"
    "    SELECT task.id FROM task JOIN protected ON task.parent = protected.id\n"
    "), expired(id) AS (\n"
    "    SELECT id FROM task WHERE {timestamp} < {parameter}\n"
    "        AND NOT EXISTS (SELECT 1 FROM protected WHERE protected.id = task.id)\n"
    "    UNION\n"
    "    SELECT task.id FROM task JOIN expired ON task.parent = expired.id\n"
    ")\n"
    "DELETE FROM task WHERE id IN (\n"
    "    SELECT expired.id FROM expired\n"
    "    WHERE NOT EXISTS (SELECT 1 FROM task child WHERE child.parent = expired.id)\n"
    "    ORDER BY expired.id LIMIT 1000\n"
    ")\n"
)


class CleanupError(RuntimeError):
    pass


def cleanup(database: str, cutoff: datetime) -> int:
    validate_database(database)
    if is_postgres(database):
        return _cleanup_postgres(database, cutoff)
    total = 0
    try:
        uri = Path(database).expanduser().resolve().as_uri() + "?mode=rw"
        sql = sqlite3.connect(uri, uri=True, timeout=5, isolation_level=None)
        try:
            sql.execute("PRAGMA foreign_keys = ON")
            statement = DELETE_BATCH.format(
                timestamp="substr(replace(started_at, 'T', ' '), 1, 19)", parameter="?"
            )
            value = cutoff.astimezone(timezone.utc).strftime("%Y-%m-%d %H:%M:%S")
            while True:
                with sql:
                    sql.execute("BEGIN IMMEDIATE")
                    _check_version(
                        sql.execute("SELECT id, version FROM schema_version").fetchall()
                    )
                    sql.execute(statement, (value,))
                    deleted = int(sql.execute("SELECT changes()").fetchone()[0])
                total += deleted
                if deleted == 0:
                    return total
        finally:
            sql.close()
    except (CleanupError, sqlite3.Error) as exc:
        raise CleanupError(f"{exc}. Deleted {total} tasks before failure.") from None


def _cleanup_postgres(database: str, cutoff: datetime) -> int:
    try:
        import psycopg
    except ImportError:
        raise CleanupError("PostgreSQL cleanup requires Psycopg and libpq") from None
    total = 0
    try:
        with psycopg.connect(database, connect_timeout=5, autocommit=True) as pg:
            pg.execute("SET lock_timeout = '5s'")
            pg.execute("SELECT pg_advisory_lock(170113, 17)")
            statement = DELETE_BATCH.format(timestamp="started_at", parameter="%s")
            while True:
                with pg.transaction():
                    _check_version(
                        pg.execute("SELECT id, version FROM schema_version").fetchall()
                    )
                    deleted = pg.execute(statement, (cutoff,)).rowcount
                total += deleted
                if deleted == 0:
                    return total
    except (CleanupError, psycopg.Error) as exc:
        detail = (
            str(exc)
            if isinstance(exc, CleanupError)
            else (
                f"PostgreSQL operation failed (SQLSTATE {exc.sqlstate or 'unavailable'})"
            )
        )
        raise CleanupError(f"{detail}. Deleted {total} tasks before failure.") from None


def _check_version(rows: list[tuple[int, int]]) -> None:
    if rows != [(1, 17)]:
        raise CleanupError("cleanup requires Corvus schema version 17")
