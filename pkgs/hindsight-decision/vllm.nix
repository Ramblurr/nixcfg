{ pkgsCuda }:
let
  inherit (pkgsCuda.python3Packages) vllm;
  compressed-tensors = pkgsCuda.python3Packages.compressed-tensors.overridePythonAttrs (old: {
    disabledTestPaths = (old.disabledTestPaths or [ ]) ++ [
      "tests/test_compressors/test_compress_decompress_module.py"
      "tests/test_transform/factory/test_serialization.py"
    ];
  });
in
(vllm.override {
  inherit (pkgsCuda.pkgsForCudaArch.sm_89) cudaPackages;
  inherit compressed-tensors;
  vllm-flash-attn = vllm.vllm-flash-attn.overrideAttrs (old: {
    postPatch = (old.postPatch or "") + ''
      substituteInPlace CMakeLists.txt \
        --replace-fail '"3.12" "3.13")' '"3.12" "3.13" "3.14")' \
        --replace-fail 'set(FA3_ENABLED ON)' 'set(FA3_ENABLED OFF)'
    '';
  });
}).overridePythonAttrs
  (old: {
    postPatch = (old.postPatch or "") + ''
      substituteInPlace setup.py \
        --replace-fail 'ext_modules.append(CMakeExtension(name="vllm.vllm_flash_attn._vllm_fa3_C"))' 'pass'
    '';
    pythonRemoveDeps = (old.pythonRemoveDeps or [ ]) ++ [
      "nvtx"
      "PyNvVideoCodec"
    ];
    meta = old.meta // {
      broken = false;
    };
  })
