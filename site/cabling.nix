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
        machine = "us-24-250w";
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
        machine = "mikrotik-crs309";
        speed = 10000;
      };
    };
  };

  us-24-250w = {
    model = "US-24-250W";
    ports = {
      "2" = trunk // {
        machine = "ap-office";
        speed = 100;
      };
      "15" = trunk // {
        machine = "usw-pro-24";
        speed = 1000;
      };
      "17" = trunk // {
        machine = "ap-closet";
        speed = 1000;
      };
      "19" = trunk // {
        machine = "usw-flex-mini-office";
        speed = 1000;
      };
      "20" = access "prim" // {
        machine = "prusa-mini";
        speed = 1000;
      };
      "22" = trunk // {
        machine = "ap-bedroom";
        speed = 1000;
      };
      "23" = trunk // {
        machine = "ap-living-room";
        speed = 1000;
      };
      "24" = trunk // {
        machine = "us-8-living-room";
        speed = 1000;
      };
    };
  };

  us-8-living-room = {
    model = "US-8";
    ports = {
      "1" = trunk // {
        machine = "us-24-250w";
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

  usw-flex-mini-office = {
    model = "USW-Flex-Mini";
    ports = {
      "1" = trunk // {
        machine = "us-24-250w";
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

  ap-bedroom = {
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
        machine = "us-24-250w";
        speed = 1000;
      };
    };
  };

  ap-office = {
    model = "UAP-AC-Lite";
    ports = { };
  };

  ap-closet = {
    model = "UAP-AC-Lite";
    ports = { };
  };

  ap-living-room = {
    model = "U6-Lite";
    ports = { };
  };

  mikrotik-crs309 = {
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
