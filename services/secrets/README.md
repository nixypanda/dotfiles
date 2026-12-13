# Homelab Secrets

This directory stores agenix-encrypted secret files for the Rivendell
homelab. The NixOS config uses `/etc/ssh/ssh_host_ed25519_key` as its
decryption identity on the server; encrypt every secret here to the
Rivendell recipient:

```text
ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIKyBYbJ6EtAqs6yI3LPtfcCLQdkhK2VM+ezj0Vfiz/fy root@srt-n01-rivendell
```

Which secret is wired where is declared in the Nix modules — find it with
`rg 'age.secrets' services/`. Generated slskd web/API credentials (not
agenix secrets) are backed up in the gitignored `passes/slskd-web` and
`passes/slskd-api-key` files.
