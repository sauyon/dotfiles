{ pkgs, ... }:

let
  ai-usage-report = pkgs.writers.writePython3Bin "ai-usage-report" {
    flakeIgnore = [
      "E265"
      "E501"
      "W503"
    ];
  } (builtins.readFile ./home/scripts/ai-usage-report);
in
{
  home.packages = [ ai-usage-report ];
  xdg.configFile."ai-usage-report/config.json".source = ./home/ai-usage-report.json;
}
