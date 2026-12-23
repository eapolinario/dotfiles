# Baseline hardware configuration for an x86_64-linux QEMU/KVM libvirt guest
# installed onto a UEFI VirtIO disk (/dev/vda) with standard partition labels.
# On an already-installed VM whose partitions use different labels/UUIDs, align
# the filesystem labels (`nixos` / `boot`) or replace this file with the guest's
# `/etc/nixos/hardware-configuration.nix` before running `make switch HOST=kvm-vm`.
{
  lib,
  modulesPath,
  ...
}:
{
  imports = [
    (modulesPath + "/profiles/qemu-guest.nix")
  ];

  boot.initrd.availableKernelModules = [
    "ahci"
    "xhci_pci"
    "virtio_pci"
    "virtio_scsi"
    "virtio_blk"
    "sd_mod"
    "sr_mod"
  ];
  boot.kernelModules = [ "kvm-intel" ];

  fileSystems."/" = {
    device = "/dev/disk/by-label/nixos";
    fsType = "ext4";
  };

  fileSystems."/boot" = {
    device = "/dev/disk/by-label/boot";
    fsType = "vfat";
    options = [
      "fmask=0077"
      "dmask=0077"
    ];
  };

  networking.useDHCP = lib.mkDefault true;
  nixpkgs.hostPlatform = lib.mkDefault "x86_64-linux";
}
