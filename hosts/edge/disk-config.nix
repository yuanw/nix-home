{ lib, ... }:
{
  disko.devices = {
    disk.main = {
      # Hetzner Cloud CPX11 (x86_64) virtio-scsi primary disk (Legacy BIOS / GRUB).
      device = lib.mkDefault "/dev/sda";
      type = "disk";
      content = {
        type = "gpt";
        partitions = {
          boot = {
            size = "1M";
            type = "EF02";
          };
          root = {
            name = "root";
            size = "100%";
            content = {
              type = "filesystem";
              format = "ext4";
              mountpoint = "/";
            };
          };
        };
      };
    };
  };
}
