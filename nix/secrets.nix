let
  # users
  lafrenierejm = [
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAICBhgW7t1EZ9bk433JOEpazcwvkLtUHkByXk7gdX7lax" # earthbound
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIImNdD6cC3F9ji7xOhnPGs2ABEnxtgx+sG758egL6pgB" # airborn
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIBWQAiYw/6KRuf27ApogZq8ds3CB2rSH27PX17Qvoyqx" # darkstar
  ];

  # hosts
  airborn = [
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIG39sKh4+/cK915D2/AFdYefXUL26yUIqy1yUhASyDJv" # root@airborn
  ];
  earthbound = [
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIPlXf9T3ngqpk2cklKUKMdQT5q+0oa+Zf1Kv9FJj2Hjp" # root@earthbound
  ];
  darkstar = [
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIH9ajjG1hEY7PzB3N2q7EGAbZby50Qs3G/WrqKq8F32t" # root@darkstar
  ];
  uavionix = [
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAINM3zGjyYiWgGaU5dOL9cmmNjcJTmVn9HQxFUxwOamLD" # lafrenierejm@uavionix
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIN8Yglp/JETMhlSw/LhW7NYbTtetlz+FHDTE0Y477NKN" # root@uavionix
  ];
in {
  "earthbound/luks.age".publicKeys = earthbound ++ lafrenierejm;
  "earthbound/tailscale.age".publicKeys = earthbound ++ lafrenierejm;
  "earthbound/zfs-hdd.age".publicKeys = earthbound ++ lafrenierejm;
  "earthbound/earthbound.fin-alioth.ts.net.key.age" = {
    publicKeys = earthbound ++ lafrenierejm;
    armor = true;
  };
  "linux/uavionix/s3-aws-credentials.age".publicKeys = uavionix;
  "linux/uavionix/s3-binary-cache.age".publicKeys = uavionix;
  "darwin/airborn/b2-key-id.age".publicKeys = airborn ++ lafrenierejm;
  "darwin/airborn/b2-key.age".publicKeys = airborn ++ lafrenierejm;
  "secrets/cachix-auth.age".publicKeys = airborn ++ darkstar ++ earthbound ++ uavionix ++ lafrenierejm;
  "secrets/mullvad.age".publicKeys = earthbound ++ darkstar ++ lafrenierejm;
  "../restic/password.age".publicKeys = airborn ++ earthbound ++ lafrenierejm;
}
