{ pkgs, ... }:

{
  home.packages = [
    # Install codex directly; programs.codex (package = null) only writes its
    # settings.
    pkgs.codex
  ];

  programs.codex = {
    enable = true;
    package = null;
    settings = {
      sandbox_mode = "workspace-write";
      approval_policy = "on-request";
      approvals_reviewer = "auto_review";
      tui = {
        notifications = [
          "agent-turn-complete"
          "approval-requested"
        ];
        notification_method = "bel";
        notification_condition = "always";
      };
    };
  };
}
