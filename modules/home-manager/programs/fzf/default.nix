{ pkgs, ... }:
{
  programs.fzf = {
    enable = true;
    changeDirWidget.command = "${pkgs.fd}/bin/fd --type d . --color=never --exclude .git --exclude .devenv --exclude .direnv --exclude lost+found";
    fileWidget.command = "${pkgs.fd}/bin/fd --type f --exclude .git --exclude .devenv --exclude .direnv --strip-cwd-prefix --exclude lost+found --exclude windows-home";
    defaultOptions = [
      "--border"
      "--height 40%"
      "--walker file"
    ];
    enableBashIntegration = true;
    tmux.enableShellIntegration = true;
  };
}
