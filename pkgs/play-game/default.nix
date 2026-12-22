{
  bubblewrap,
  lib,
  steam-run,
  wineWow64Packages,
  writers,
}:
lib.meta.addMetaAttrs
  {
    description = "Run a downloaded game in a bubblewrap sandbox without network";
    license = lib.licenses.gpl3Plus;
    mainProgram = "play-game";
    platforms = lib.platforms.linux;
  }
  (
    writers.writePython3Bin "play-game" {
      flakeIgnore = [ "E501" ];
      makeWrapperArgs = [
        "--prefix"
        "PATH"
        ":"
        (lib.makeBinPath [
          bubblewrap
          steam-run
          wineWow64Packages.stable
        ])
      ];
    } (builtins.readFile ./play_game.py)
  )
