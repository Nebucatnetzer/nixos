"""Run a downloaded game in a bubblewrap sandbox without network or home access."""

import os
import sys
from pathlib import Path

HOME_DIRECTORY = Path.home().resolve()
STATE_DIRECTORY = HOME_DIRECTORY / "Games"
HIDDEN_DIRECTORIES = ["/home", "/media", "/mnt", "/run/media", "/run/user"]
PASSED_VARIABLES = [
    "DISPLAY",
    "LANG",
    "LOCALE_ARCHIVE",
    "PATH",
    "WAYLAND_DISPLAY",
    "XAUTHORITY",
    "XDG_RUNTIME_DIR",
    "XDG_SESSION_TYPE",
]


def find_game_directory(executable: Path) -> Path:
    game_directory = Path.cwd().resolve()
    usage = "play-game: run it in the game directory, two levels below $HOME"
    if not game_directory.is_relative_to(HOME_DIRECTORY):
        sys.exit(usage)
    # Directories directly in $HOME are ~/Downloads or ~/data, never a single game.
    if len(game_directory.relative_to(HOME_DIRECTORY).parts) < 2:
        sys.exit(usage)
    if not executable.is_relative_to(game_directory):
        sys.exit(f"play-game: {executable} is not inside {game_directory}")
    return game_directory


def sandbox_environment(home: Path) -> dict[str, str]:
    environment = {"HOME": str(home)}
    for name in PASSED_VARIABLES:
        value = os.environ.get(name)
        if value is not None:
            environment[name] = value
    return environment


def display_and_audio_paths() -> list[Path]:
    runtime_directory = Path(os.environ["XDG_RUNTIME_DIR"])
    paths = [
        runtime_directory / "pipewire-0",
        runtime_directory / "pulse" / "native",
    ]

    wayland_display = os.environ.get("WAYLAND_DISPLAY")
    if wayland_display:
        paths.append(runtime_directory / wayland_display)

    xauthority = os.environ.get("XAUTHORITY")
    if xauthority:
        paths.append(Path(xauthority))

    display = os.environ.get("DISPLAY")
    if display:
        display_number = display.removeprefix(":").split(".")[0]
        paths.append(Path(f"/tmp/.X11-unix/X{display_number}"))

    return paths


def bwrap_arguments(
    game_directory: Path,
    state_directory: Path,
    working_directory: Path,
    environment: dict[str, str],
) -> list[str]:
    arguments = [
        "bwrap",
        "--ro-bind", "/", "/",
        "--dev", "/dev",
        "--dev-bind", "/dev/dri", "/dev/dri",
        "--dev-bind-try", "/dev/input", "/dev/input",
        "--proc", "/proc",
        "--tmpfs", "/tmp",
    ]  # fmt: skip

    # The game directory and the sockets must be mounted after these tmpfs mounts.
    for directory in HIDDEN_DIRECTORIES:
        if Path(directory).is_dir():
            arguments += ["--tmpfs", directory]
    arguments += ["--perms", "0700", "--dir", os.environ["XDG_RUNTIME_DIR"]]
    arguments += ["--bind", str(game_directory), str(game_directory)]
    arguments += ["--bind", str(state_directory), str(state_directory)]
    for path in display_and_audio_paths():
        arguments += ["--ro-bind-try", str(path), str(path)]

    arguments.append("--clearenv")
    for name, value in environment.items():
        arguments += ["--setenv", name, value]

    arguments += [
        "--chdir", str(working_directory),
        "--unshare-all",
        "--die-with-parent",
        "--new-session",
        "--",
    ]  # fmt: skip
    return arguments


def main() -> None:
    if len(sys.argv) < 2:
        sys.exit("usage: play-game EXECUTABLE [ARGUMENT...]")

    executable = Path(sys.argv[1]).resolve()
    if not executable.is_file():
        sys.exit(f"play-game: {executable} is not a file")

    game_directory = find_game_directory(executable)
    state_directory = STATE_DIRECTORY / game_directory.name
    home = state_directory / "home"
    home.mkdir(parents=True, exist_ok=True)
    environment = sandbox_environment(home)

    if executable.suffix.lower() == ".exe":
        environment["WINEPREFIX"] = str(state_directory / "wine-prefix")
        # Wine asks to download Mono and Gecko, but the sandbox has no network.
        environment["WINEDLLOVERRIDES"] = "mscoree,mshtml="
        command = ["wine", str(executable)]
    else:
        command = ["steam-run", str(executable)]
    command += sys.argv[2:]

    arguments = bwrap_arguments(
        game_directory, state_directory, executable.parent, environment
    )
    os.execvp("bwrap", arguments + command)


if __name__ == "__main__":
    main()
