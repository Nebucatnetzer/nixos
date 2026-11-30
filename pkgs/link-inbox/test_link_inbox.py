"""Tests for link_inbox."""

from pathlib import Path

from fastapi import status
from fastapi.testclient import TestClient
from link_inbox import create_app


def test_post_appends_url_as_line(tmp_path: Path) -> None:
    links_file = tmp_path / "links.txt"
    client = TestClient(create_app(links_file))
    response = client.post("/links", json={"url": "https://example.org/a"})
    assert response.status_code == status.HTTP_201_CREATED
    assert response.json() == {"url": "https://example.org/a"}
    assert links_file.read_text(encoding="utf-8") == "https://example.org/a\n"


def test_second_post_appends_second_line(tmp_path: Path) -> None:
    links_file = tmp_path / "links.txt"
    client = TestClient(create_app(links_file))
    client.post("/links", json={"url": "https://example.org/a"})
    client.post("/links", json={"url": "https://example.org/b"})
    expected = "https://example.org/a\nhttps://example.org/b\n"
    assert links_file.read_text(encoding="utf-8") == expected


def test_rejects_non_http_url(tmp_path: Path) -> None:
    links_file = tmp_path / "links.txt"
    client = TestClient(create_app(links_file))
    response = client.post("/links", json={"url": "ftp://example.org/a"})
    assert response.status_code == status.HTTP_422_UNPROCESSABLE_ENTITY
    assert not links_file.exists()
