{
  lib,
  python3,
  fetchurl,
  unzip,
  nodejs,
  jq,
  camoucat,
  writeShellScriptBin,
}:
let
  p = python3.pkgs;
  package =
    pname: version: hash: attrs:
    p.buildPythonPackage (
      {
        inherit pname version;
        pyproject = true;
        src = p.fetchPypi { inherit pname version hash; };
        pythonImportsCheck = [ pname ];
      }
      // attrs
    );
  playwright = p.buildPythonPackage {
    pname = "playwright";
    version = "1.62.0";
    format = "wheel";
    src = fetchurl {
      url = "https://files.pythonhosted.org/packages/43/6b/b24aebc2b04bffcb342bccf96e287c78b363e1615bed5cea97500cc0393a/playwright-1.62.0-py3-none-manylinux1_x86_64.whl";
      sha256 = "ba33bae6a13b3d9d354c751cb618af357d20fe1d57767cbcce52079bbef17ad3";
    };
    dependencies = [
      p.pyee
      p.greenlet
    ];
    postInstall = ''
      ln -sf ${lib.getExe nodejs} "$out/${python3.sitePackages}/playwright/driver/node"
    '';
    pythonImportsCheck = [ "playwright.sync_api" ];
  };
  cursory = package "cursory" "2.1.0" "sha256-HeJtNz/D+ESzg6l+WkcvQzyYeLPJNKqAQUaAPkwmaG8=" {
    build-system = [ p.setuptools ];
    dependencies = [ p.numpy ];
  };
  myuri = package "myuri" "5.1.1" "sha256-+1TWBYn5qqilRMa7OGN1tRUOqxk0OjXcHdA2bjkDNOA=" {
    build-system = [ p.hatchling ];
    dependencies = [ cursory ];
  };
  model = import ./model.nix { inherit fetchurl; };
  fpgen = package "fpgen" "1.3.0" "sha256-AXzBXq83PswEEEvI49QX1KJIqcPD6TcW+UrF62QqU0w=" {
    build-system = [ p.poetry-core ];
    dependencies = [
      p.click
      p.httpx
      p.indexed-zstd
      p.numpy
      p.orjson
      p.zstandard
    ];
    postPatch = ''
      substituteInPlace fpgen/pkgman.py --replace-fail 'files_are_recent(FILE_PAIRS.values())' 'True'
    '';
    postInstall = ''
      ${lib.getExe unzip} -q ${model} -d "$out/${python3.sitePackages}/fpgen/data"
    '';
  };
  core = package "camoucore" "0.8.3" "sha256-bKGX4uw5EUPSyqCTkpvfaAdguf1bxtpLGq9QeuUJEZs=" {
    build-system = [ p.setuptools ];
    dependencies = [
      fpgen
      myuri
      playwright
      p.requests
      p.pysocks
      p.rich
      p.rich-click
      p.pyyaml
      p.platformdirs
      p.typing-extensions
      p.screeninfo
      p.language-tags
      p.numpy
      p.inquirer
      p.ua-parser
    ];
    postPatch = ''
      substituteInPlace core/src/fpgen_model.py \
        --replace-fail '            _install(data_dir, archive)' '            raise FpgenModelError("Packaged model does not match the pin")' \
        --replace-fail '            _stamp(data_dir)' '            return'
      for file in */src/*.defaults.json; do
        ${lib.getExe jq} '.telemetry.default = false' "$file" > temp.json
        mv temp.json "$file"
      done
    '';
    postInstallCheck = ''
      python -c 'from camoucore.fpgen_model import is_pinned; assert is_pinned()'
    '';
  };
  launcher = package "camoucat" "0.5.12" "sha256-ZzgiaQyZKvz6gCjWLFOsKouwK/COD18PkPn7dtFw0QU=" {
    build-system = [ p.poetry-core ];
    dependencies = [ core ];
    postPatch = ''
      grep -F '"tag": "v${camoucat.version}"' camoucat_pin/browser-pin.json
    '';
  };
  executablePath = "${camoucat}/lib/camoucat/camoucat-bin";
  env = python3.withPackages (_: [ launcher ]);
in
(writeShellScriptBin "camoucat-launcher" ''
  export CAMOUCAT_EXECUTABLE_PATH=${executablePath}
  if [[ "$1" == python ]]; then
    shift
    exec ${env}/bin/python "$@"
  fi
  exec ${env}/bin/camoucat "$@"
'').overrideAttrs
  {
    passthru = {
      inherit camoucat executablePath python3;
      pythonPackage = launcher;
    };
  }
