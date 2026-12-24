$env.STARSHIP_SHELL = "nu"
$env.SHELL = "nu"

$env.XDG_CONFIG_HOME = $"($env.HOME)/.config"
$env.XDG_CACHE_HOME = $"($env.HOME)/.cache"
$env.XDG_DATA_HOME = $"($env.HOME)/.local/share"
$env.XDG_STATE_HOME = $"($env.HOME)/.local/state"
# Linux gets this from logind, and `systemctl --user` needs that exact path.
if $nu.os-info.name == "macos" {
    $env.XDG_RUNTIME_DIR = $"($env.TMPDIR)"
}

# Nushell never sources hm-session-vars.sh, so set this here (links below). Don't
# source it wholesale: it also sets CODEX_HOME, which logs Codex out.
$env.CLAUDE_CONFIG_DIR = $"($env.XDG_CONFIG_HOME)/claude"

# Same gap. Inline settings win over cli.json, which the OpenCode service rewrites.
# Rex handles alerts; done and error are only reported with terminal-results on.
$env.OPENCODE_CLI_CONFIG_CONTENT = ({
    tabs: {
        mode: off
    }
    attention: {
        notifications: false
        sound: false
    }
    experimental: {
        "terminal-results": true
    }
} | to json --raw)

# https://github.com/nix-community/home-manager/issues/6507
# https://github.com/nushell/nushell/issues/8230
use std/util "path add"
# On NixOS this would shadow the setuid wrappers in /run/wrappers/bin, breaking sudo.
# The two profile paths cover the different Nix installers.
if $nu.os-info.name == "macos" {
    path add $"($env.HOME)/.nix-profile/bin"
    path add $"($env.XDG_STATE_HOME)/nix/profiles/profile/bin"
    path add "/run/current-system/sw/bin"
    path add "/nix/var/nix/profiles/default/bin"
    path add "/usr/local/bin"
}


def create_left_prompt [] {
    starship prompt --cmd-duration $env.CMD_DURATION_MS $'--status=($env.LAST_EXIT_CODE)'
}

$env.PROMPT_COMMAND = { || create_left_prompt }
$env.PROMPT_COMMAND_RIGHT = ""

$env.PROMPT_INDICATOR = ""
$env.PROMPT_INDICATOR_VI_INSERT = ""
$env.PROMPT_INDICATOR_VI_NORMAL = ""
$env.PROMPT_MULTILINE_INDICATOR = ""
