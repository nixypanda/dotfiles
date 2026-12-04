# Values shared by the Claude Code and OpenCode modules.
{ lib, pkgs }:
{
  caBundle = "/etc/ssl/certs/ca-certificates.crt";
  # Headless, isolated Playwright MCP; macOS uses the installed Chrome.
  playwrightCommand = [
    (lib.getExe pkgs.playwright-mcp)
    "--headless"
    "--isolated"
  ]
  ++ lib.optionals pkgs.stdenv.hostPlatform.isDarwin [
    "--browser"
    "chrome"
    "--executable-path"
    "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"
  ];
}
