{
  description = "Home Manager MVP for Gunnar's dotfiles";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-25.11";
    home-manager = {
      url = "github:nix-community/home-manager/release-25.11";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    powerlevel10k = {
      url = "github:romkatv/powerlevel10k";
      flake = false;
    };
    zsh-vi-mode = {
      url = "github:jeffreytse/zsh-vi-mode";
      flake = false;
    };
    ista-dotfiles = {
      url = "git+ssh://git@github.com/gbastkowski/ista-dotfiles";
      flake = false;
    };
    chemacs2 = {
      url = "github:plexus/chemacs2";
      flake = false;
    };
    omo-herdr-dag = {
      url = "github:jc01rho/omo-herdr-dag";
      flake = false;
    };
  };

  outputs = { nixpkgs, home-manager, ... }@inputs:
    let
      commonModules = [
        ./common.nix
        ./agents.nix
        ./atuin.nix
        ./bin.nix
        ./direnv.nix
        ./gpg.nix
        ./herdr.nix
        ./omo-herdr-dag.nix
        ./idea.nix
        ./zsh.nix
        ./tmux.nix
        ./git.nix
        ./emacs.nix
        ./kitty.nix
        ./opencode
        ./password-store.nix
        ./plover.nix
        ./sbt
      ];

      mkHost = system: hostModules: home-manager.lib.homeManagerConfiguration {
        pkgs = nixpkgs.legacyPackages.${system};
        extraSpecialArgs = { inherit inputs; };
        modules = commonModules ++ hostModules;
      };
    in {
      homeConfigurations = {
        "ista-dotfiles"  = mkHost "aarch64-darwin" [ ./hammerspoon ./local-sshd ./modules/ntfy-mac.nix ./mvn ./raycast.nix ./ista.nix ];
        "akiko-dotfiles" = mkHost "x86_64-linux"   [ ./hypr ./quickshell ./wlogout ./claude.nix ./gtk.nix ./qt.nix ./akiko.nix ];
      };
    };
}
