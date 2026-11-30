"""Receive shared links over HTTP and append them to a text file.

Syncthing shares the file with capricorn. There org-to-zotero saves the links.
"""

import fcntl
import os
from pathlib import Path
from typing import Final

import uvicorn
from fastapi import FastAPI
from fastapi import status
from pydantic import BaseModel
from pydantic import HttpUrl

# nginx is the only client. It listens on the WireGuard address.
LISTEN_HOST: Final = "127.0.0.1"


class Link(BaseModel):
    """The JSON body of a shared link."""

    url: HttpUrl


def append_line(links_file: Path, line: str) -> None:
    """Append one line to the file. The lock keeps parallel requests apart."""
    with links_file.open("a", encoding="utf-8") as stream:
        fcntl.flock(stream, fcntl.LOCK_EX)
        stream.write(f"{line}\n")


def create_app(links_file: Path) -> FastAPI:
    """Return the app that appends every posted URL to links_file."""
    app = FastAPI()

    @app.post("/links", status_code=status.HTTP_201_CREATED)
    def add_link(link: Link) -> Link:
        append_line(links_file, str(link.url))
        return link

    return app


def main() -> None:
    """Serve the app with the settings from the environment."""
    links_file = Path(os.environ["LINKS_FILE"])
    port = int(os.environ["PORT"])
    uvicorn.run(create_app(links_file), host=LISTEN_HOST, port=port)


if __name__ == "__main__":
    main()
