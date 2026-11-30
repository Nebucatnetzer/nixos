{
  lib,
  python3Packages,
  writers,
}:
lib.meta.addMetaAttrs
  {
    description = "Receive shared links over HTTP and append them to a text file";
    license = lib.licenses.gpl3Plus;
    mainProgram = "link-inbox";
    platforms = lib.platforms.linux;
  }
  (
    writers.writePython3Bin "link-inbox" {
      libraries = [
        python3Packages.fastapi
        python3Packages.uvicorn
      ];
    } (builtins.readFile ./link_inbox.py)
  )
