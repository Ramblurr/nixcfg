let
  trunk = {
    interface = null;
    native = "lan0";
    tagged = true;
  };
  access = native: {
    interface = null;
    inherit native;
    tagged = false;
  };
in
{
  usw-pro-24 = {
    model = "USW-Pro-24";
    ports = {
      "2" = access "mgmt" // {
        machine = "apc";
        speed = 100;
      };
      "3" = access "prim" // {
        machine = "Bathroom";
        speed = 1000;
      };
      "4" = trunk // {
        machine = "mootforge";
        interface = "lan0";
        speed = 1000;
      };
      "6" = trunk // {
        machine = "dewey";
        interface = "lan0";
        speed = 1000;
      };
      "8" = trunk // {
        machine = "thingstead";
        interface = "eno1";
        speed = 1000;
      };
      "9" = access "mgmt" // {
        machine = "pikvm";
        speed = 1000;
      };
      "11" = trunk // {
        machine = "mali";
        interface = "bond0";
        speed = 1000;
      };
      "12" = trunk // {
        machine = "mali";
        interface = "bond0";
        speed = 1000;
      };
      "14" = trunk // {
        machine = "quine";
        interface = "lan0";
        speed = null;
      };
      "15" = trunk // {
        machine = "debord";
        interface = "lan0";
        speed = 1000;
      };
      "17" = access "mgmt" // {
        machine = "mali";
        interface = "ipmi";
        speed = 100;
      };
      "23" = trunk // {
        machine = "usw-24-poe";
        speed = 1000;
      };
      "24" = access "mgmt" // {
        machine = "tesmart";
        speed = 10;
      };
      "25" = trunk // {
        machine = "addams";
        interface = "lan0";
        speed = 10000;
      };
      "26" = trunk // {
        machine = "mikrotik-crs309-1g-8s-in";
        speed = 10000;
      };
    };
  };

  usw-24-poe = {
    model = "US-24-250W";
    ports = {
      "2" = trunk // {
        machine = "uap-ac-lite-office";
        speed = 100;
      };
      "15" = trunk // {
        machine = "usw-pro-24";
        speed = 1000;
      };
      "17" = trunk // {
        machine = "uap-ac-lite-closet";
        speed = 1000;
      };
      "19" = trunk // {
        machine = "usw-flex-office";
        speed = 1000;
      };
      "20" = access "prim" // {
        machine = "prusa-mini";
        speed = 1000;
      };
      "22" = trunk // {
        machine = "uap-iw-hd-bedroom";
        speed = 1000;
      };
      "23" = trunk // {
        machine = "u6-lite-living-room";
        speed = 1000;
      };
      "24" = trunk // {
        machine = "usw-8-living-room";
        speed = 1000;
      };
    };
  };

  usw-8-living-room = {
    model = "US-8";
    ports = {
      "1" = trunk // {
        machine = "usw-24-poe";
        speed = 1000;
      };
      "2" = access "prim" // {
        machine = "NVIDIA Shield";
        speed = 1000;
      };
      "3" = access "prim" // {
        machine = "LivingRoomTV";
        speed = 1000;
      };
      "4" = access "prim" // {
        machine = "zigbee2mqtt";
        interface = "eth0";
        speed = 1000;
      };
      "5" = access "prim" // {
        machine = "Bedroom";
        speed = 1000;
      };
      "6" = access "prim" // {
        machine = "Samsung Projector";
        speed = 100;
      };
    };
  };

  usw-flex-office = {
    model = "USW-Flex-Mini";
    ports = {
      "1" = trunk // {
        machine = "usw-24-poe";
        speed = 1000;
      };
      "4" = access "prim" // {
        machine = "peirce";
        interface = "prim";
        speed = 1000;
      };
      "5" = access "prim" // {
        machine = "KEF LSX";
        speed = 100;
      };
    };
  };

  uap-iw-hd-bedroom = {
    model = "UAP-IW-HD";
    ports = {
      "3" = access "prim" // {
        machine = "Brother MFC-L2750DW";
        speed = null;
      };
      "4" = access "prim" // {
        machine = "thinkpad1";
        interface = "dock";
        speed = null;
      };
      "5" = trunk // {
        machine = "usw-24-poe";
        speed = 1000;
      };
    };
  };

  uap-ac-lite-office = {
    model = "UAP-AC-Lite";
    ports = { };
  };

  uap-ac-lite-closet = {
    model = "UAP-AC-Lite";
    ports = { };
  };

  u6-lite-living-room = {
    model = "U6-Lite";
    ports = { };
  };

  mikrotik-crs309-1g-8s-in = {
    model = "MikroTik CRS309-1G-8S+";
    ports = {
      "1" = trunk // {
        machine = "quine";
        interface = "lan1";
        speed = 10000;
      };
      "8" = trunk // {
        machine = "usw-pro-24";
        speed = 10000;
      };
    };
  };
}
