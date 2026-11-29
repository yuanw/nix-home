{ pkgs, ... }: {
  # The activation script needs jq to parse the JXA JSON output.
  environment.systemPackages = [ pkgs.jq ];

  environment.loginItems = {
    enable = true;
    items = [
      "/Applications/Fresh Eyes.app"
    ];
  };
}
