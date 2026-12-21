{
  lib,
  buildGoModule,
}:
buildGoModule {
  pname = "mycroft-calendar";
  version = "0.1.0";

  src = lib.fileset.toSource {
    root = ./.;
    fileset = lib.fileset.fileFilter (file: file.hasExt "go" || file.name == "go.mod") ./.;
  };

  vendorHash = null;

  meta = {
    description = "Per-member Google Calendar broker for Mycroft";
    license = lib.licenses.mit;
    mainProgram = "mycroft-calendar";
    platforms = lib.platforms.linux;
  };
}
