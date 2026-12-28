{
  lib,
  pkgs,
  immich ? pkgs.immich,
}:
let
  # Keep the standard CUDA derivations so Flox substitutes remain usable.
  cuda = pkgs.cudaPackages_12_9;
  cudnn = pkgs.callPackage ./cudnn-pascal.nix { };
  python = pkgs.python313.override {
    packageOverrides =
      final: prev:
      let
        dropCpuOnnxruntime =
          pkg:
          pkg.overridePythonAttrs (old: {
            pythonRemoveDeps = (old.pythonRemoveDeps or [ ]) ++ [ "onnxruntime" ];
          });
      in
      {
        onnxruntime = final.buildPythonPackage {
          pname = "onnxruntime-gpu";
          version = "1.23.2";
          format = "wheel";
          src = pkgs.fetchurl {
            url = "https://files.pythonhosted.org/packages/03/05/40d561636e4114b54aa06d2371bfbca2d03e12cfdf5d4b85814802f18a75/onnxruntime_gpu-1.23.2-cp313-cp313-manylinux_2_27_x86_64.manylinux_2_28_x86_64.whl";
            sha256 = "1e8f75af5da07329d0c3a5006087f4051d8abd133b4be7c9bae8cdab7bea4c26";
          };
          nativeBuildInputs = [ pkgs.autoPatchelfHook ];
          buildInputs = [
            pkgs.stdenv.cc.cc.lib
            cuda.cuda_cudart
            cuda.libcublas
            cuda.libcufft
            cuda.libcurand
            cudnn
          ];
          dependencies = [
            final.coloredlogs
            final.numpy
            final.packaging
            final.flatbuffers
            final.protobuf
            final.sympy
          ];
          # TensorRT 10 does not support Pascal; Immich uses CUDAExecutionProvider.
          postInstall = ''
            rm "$out/${python.sitePackages}/onnxruntime/capi/libonnxruntime_providers_tensorrt.so"
          '';
          # ORT dlopens its provider bridge by basename, outside ELF DT_NEEDED.
          postPhases = [ "addOrtRunpath" ];
          addOrtRunpath = ''
            for elf in "$out/${python.sitePackages}/onnxruntime/capi/"*.so*; do
              patchelf --add-rpath '$ORIGIN' "$elf"
            done
          '';
          pythonImportsCheck = [ "onnxruntime" ];
          meta = {
            description = "Upstream CUDA 12 ONNX Runtime wheel with Pascal kernels";
            license = lib.licenses.mit;
            platforms = [ "x86_64-linux" ];
            sourceProvenance = [ lib.sourceTypes.binaryNativeCode ];
          };
        };
        # These consumers declare the CPU distribution name, but import the same module.
        insightface = dropCpuOnnxruntime prev.insightface;
        rapidocr = dropCpuOnnxruntime prev.rapidocr;
      };
  };
in
(pkgs.immich-machine-learning.override {
  inherit immich;
  python3 = python;
}).overrideAttrs
  (old: {
    meta = old.meta // {
      description = "Immich ML with a Pascal-compatible CUDA runtime";
      platforms = [ "x86_64-linux" ];
    };
    passthru = (old.passthru or { }) // {
      inherit python cudnn;
      validationPython = python.withPackages (p: [
        p.onnx
        p.onnxruntime
        p.pillow
        p.requests
      ]);
    };
  })
