"""Build Corvus's GitHub Pages artifact from the repository Markdown."""

import json
import os
import posixpath
import shutil
import subprocess
from pathlib import Path
from urllib.parse import quote, unquote, urlsplit, urlunsplit

ROOT = Path(__file__).resolve().parents[2]
ASSETS = Path(__file__).resolve().parent
OUTPUT = ROOT / "build/docs-site"
SPECIAL = {
    "README.md": "index.html",
    "doc/INDEX.md": "doc/index.html",
    "doc/README.md": "doc/quick-start.html",
}
EXTRA_GUIDES = {
    "python/README.md",
    "integration_tests/README.md",
    "integration_tests/disk-images.md",
    "qemu-command-example.md",
    "frontend/src/lib/spice/README.md",
}


def run(*args, input_text=None):
    return subprocess.run(
        args, cwd=ROOT, input=input_text, capture_output=True, text=True, check=True
    ).stdout


def selected(path):
    parts = path.split("/")
    return (
        path in EXTRA_GUIDES
        or path == "README.md"
        or (parts[0] == "doc" and path.endswith(".md"))
        or (len(parts) == 3 and parts[0] == "yaml" and parts[-1] == "README.md")
    )


def route(path):
    if path in SPECIAL:
        return SPECIAL[path]
    if path.endswith("/README.md"):
        return path.removesuffix("README.md") + "index.html"
    return path.removesuffix(".md") + ".html"


def nodes(value):
    if isinstance(value, dict):
        if "t" in value:
            yield value
        for child in value.values():
            yield from nodes(child)
    elif isinstance(value, list):
        for child in value:
            yield from nodes(child)


def relative(origin, target):
    return quote(posixpath.relpath(target, posixpath.dirname(origin) or "."))


def rewrite(
    source, url, image, *, routes, anchors, tracked, directories, assets, github
):
    parsed = urlsplit(url)
    if parsed.scheme or parsed.netloc:
        return url

    target = source
    if parsed.path:
        path = unquote(parsed.path)
        target = posixpath.normpath(posixpath.join(posixpath.dirname(source), path))
        if path.startswith("/") or target not in tracked | directories:
            raise ValueError(f"{source}: missing repository target {url!r}")

    if image:
        if target not in tracked:
            raise ValueError(f"{source}: image is not a file: {url!r}")
        assets.add(target)
        destination = relative(routes[source], target)
    else:
        guide = target
        if target in directories:
            guide = {"doc": "doc/INDEX.md", ".": "README.md"}.get(
                target, target + "/README.md"
            )
        if guide in routes:
            if parsed.fragment and unquote(parsed.fragment) not in anchors[guide]:
                raise ValueError(f"{source}: missing heading in {url!r}")
            destination = relative(routes[source], routes[guide]) if parsed.path else ""
        else:
            kind = "tree" if target in directories else "blob"
            destination = f"{github[kind]}/{quote(target)}"
    return urlunsplit(("", "", destination, parsed.query, parsed.fragment))


def build():
    tracked = set(run("git", "ls-files", "-z").rstrip("\0").split("\0"))
    directories = {
        parent.as_posix() for path in tracked for parent in Path(path).parents
    }
    routes = {path: route(path) for path in sorted(tracked) if selected(path)}
    documents = {
        path: json.loads(run("pandoc", "--from=gfm", "--to=json", path))
        for path in routes
    }
    anchors = {
        path: {node["c"][1][0] for node in nodes(doc) if node["t"] == "Header"}
        for path, doc in documents.items()
    }
    repository = os.environ.get("GITHUB_REPOSITORY", "vonabarak/corvus")
    base = f"https://github.com/{repository}"
    revision = run("git", "rev-parse", "HEAD").strip()
    github = {kind: f"{base}/{kind}/{revision}" for kind in ("tree", "blob")}
    images = set()
    for path, doc in documents.items():
        for node in nodes(doc):
            if node["t"] in {"Link", "Image"}:
                target = node["c"][-1]
                target[0] = rewrite(
                    path,
                    target[0],
                    node["t"] == "Image",
                    routes=routes,
                    anchors=anchors,
                    tracked=tracked,
                    directories=directories,
                    assets=images,
                    github=github,
                )

    outputs = [*routes.values(), *images, "terminal.css"]
    if len({path.casefold() for path in outputs}) != len(outputs):
        raise ValueError("Conflicting documentation output paths")
    if OUTPUT.exists():
        shutil.rmtree(OUTPUT)
    OUTPUT.mkdir(parents=True)
    shutil.copyfile(ASSETS / "terminal.css", OUTPUT / "terminal.css")
    for image in sorted(images):
        destination = OUTPUT / image
        destination.parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(ROOT / image, destination)

    for path, doc in documents.items():
        destination = OUTPUT / routes[path]
        destination.parent.mkdir(parents=True, exist_ok=True)
        heading = next(node for node in nodes(doc) if node["t"] == "Header")
        doc["meta"]["title"] = {"t": "MetaInlines", "c": heading["c"][2]}
        variables = {
            "home": relative(routes[path], routes["README.md"]),
            "quick-start": relative(routes[path], routes["doc/README.md"]),
            "catalog": relative(routes[path], routes["doc/INDEX.md"]),
            "source": f"{github['blob']}/{quote(path)}",
        }
        run(
            "pandoc",
            "--from=json",
            "--to=html5",
            "--standalone",
            f"--template={ASSETS / 'page.html'}",
            "--highlight-style=breezeDark",
            f"--css={relative(routes[path], 'terminal.css')}",
            *(f"--variable={key}:{value}" for key, value in variables.items()),
            "--output",
            str(destination),
            input_text=json.dumps(doc),
        )
    print(f"Built {len(routes)} documentation pages in {OUTPUT.relative_to(ROOT)}")


if __name__ == "__main__":
    try:
        build()
    except subprocess.CalledProcessError as error:
        raise SystemExit(error.stderr or str(error)) from error
    except (OSError, ValueError) as error:
        raise SystemExit(str(error)) from error
