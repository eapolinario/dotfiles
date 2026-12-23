{
  pkgs,
  inputs,
  ...
}:
{
  imports = [
    ./hardware-configuration.nix
  ];

  nixpkgs.overlays = [ inputs.claude-code.overlays.default ];

  networking = {
    hostName = "kvm-vm";
    networkmanager.enable = true;
  };

  boot.loader.systemd-boot.enable = true;
  boot.loader.efi.canTouchEfiVariables = true;

  # Hyprland desktop session (matching fusion-vm on x86_64 KVM/libvirt)
  programs.hyprland = {
    enable = true;
    withUWSM = true;
  };
  programs.uwsm.enable = true;

  users.users.eduardo.shell = pkgs.nushell;
  users.users.eduardo.extraGroups = [
    "input"
    "uinput"
    "docker"
    "networkmanager"
  ];

  virtualisation.docker.enable = true;

  # QEMU/KVM + SPICE guest integration (replaces fusion-vm's VMware guest tools)
  services.qemuGuest.enable = true;
  services.spice-vdagentd.enable = true;

  hardware.uinput.enable = true;

  # System-level GNOME Keyring + gcr D-Bus prompter + greetd PAM unlock
  # (home-manager's services.gnome-keyring alone lacks gcr on system D-Bus,
  # causing "couldn't create system prompt: ServiceUnknown").
  services.gnome.gnome-keyring.enable = true;
  security.pam.services.greetd.enableGnomeKeyring = true;

  # Display manager
  services.greetd = {
    enable = true;
    settings = {
      default_session = {
        command = "${pkgs.tuigreet}/bin/tuigreet --time --cmd 'uwsm start hyprland-uwsm.desktop'";
        user = "eduardo";
      };
      initial_session = {
        command = "uwsm start hyprland-uwsm.desktop";
        user = "eduardo";
      };
    };
  };

  # VirtIO GPU without 3D passthrough — force software rendering for Wayland/Hyprland
  environment.variables.LIBGL_ALWAYS_SOFTWARE = "1";

  # QEMU VirtIO defaults to 1280x800 (and SPICE + USB tablet already renders the
  # host cursor at exact 1:1 coordinates); use 1080p at 1x scale and hide the
  # redundant guest cursor so virt-viewer shows a single pointer.
  home-manager.users.eduardo.xdg.configFile."hypr/host.conf".text = ''
    monitor = desc:Red Hat Inc. QEMU Monitor,1920x1080@60,auto,1

    cursor {
      no_hardware_cursors = true
      invisible = true
    }
  '';

  # Required for Wayland/Hyprland
  hardware.graphics.enable = true;

  xdg.portal = {
    enable = true;
    extraPortals = [ pkgs.xdg-desktop-portal-hyprland ];
  };

  # Disable speech-dispatcher to avoid pulling ~1 GiB of speech synthesis voices.
  services.speechd.enable = false;

  system.stateVersion = "25.11";
}
