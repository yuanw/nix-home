{ lib, ... }:
{
  disko.devices = {
    disk.main = {
      # DigitalOcean droplet (x86_64 KVM) virtio-blk primary disk (Legacy BIOS / GRUB).
      device = lib.mkDefault "/dev/vda";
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
