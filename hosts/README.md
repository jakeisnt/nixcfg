# Host configurations

| Target | Platform | Purpose | Main modules |
| --- | --- | --- | --- |
| `work` | NixOS `x86_64-linux` | Framework laptop, always-on home server with a Sway desktop | Server (`server.nix`): Tailscale, SSH/Mosh, Rex, Home Assistant, flake updates. Desktop (`desktop.nix`): Sway, Chrome, audio, AirPlay, SuperCollider. Shared: AI development, PostgreSQL, Podman, Nushell, Git, GnuPG, direnv |
| `xps` | NixOS `x86_64-linux` | Dell XPS 9370 | Sway, Firefox, graphics/documents/recording, RSS/Signal/WeeChat, Vim/VS Code, AI/Node, Docker, SSH, DNSMasq, Bluetooth/scanner/printer |
| `mac` | nix-darwin `aarch64-darwin` | Apple Silicon Mac | Fish, Git, Node, Rust, ripgrep, fzf, jq |

All hosts share `hosts/personal.nix` where appropriate and the reusable modules
under `modules/`. The flake checks the two Linux targets on Linux and the Mac
target on Apple Silicon; use `hey check` to run the native audit.

Hosted services open their web UIs only on the interfaces in
`modules.services.interfaces` (Tailscale on `work`); see
`modules/services/interfaces.nix`.
