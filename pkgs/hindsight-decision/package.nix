{
  lib,
  buildPythonApplication,
  python,
  makePythonPath,
  setuptools,
  huggingface-hub,
  numpy,
  pillow,
  pydantic,
  quack-kernels,
  transformers,
  vllm,
  hs-decide-1-flash,
}:
buildPythonApplication {
  pname = "hindsight-decision";
  version = "0.6.0";
  pyproject = true;

  src = "${hs-decide-1-flash}/serving";

  postPatch = ''
    substituteInPlace hindsight_decision/endpoint.py \
      --replace-fail '    async def init_state(' ${lib.escapeShellArg "        app.router.routes.insert(0, app.router.routes.pop())\n\n    async def init_state("}
  '';

  build-system = [ setuptools ];

  dependencies = [
    huggingface-hub
    numpy
    pillow
    pydantic
    transformers
    vllm
  ];

  makeWrapperArgs = [
    "--prefix"
    "PYTHONPATH"
    ":"
    "${placeholder "out"}/${python.sitePackages}:${makePythonPath [ quack-kernels ]}"
  ];

  pythonImportsCheck = [
    "hindsight_decision.endpoint"
    "hindsight_decision.serve"
  ];

  passthru.model = hs-decide-1-flash;

  meta = {
    description = "vLLM endpoint plugin serving the hs-decide-1-flash decision model at /v1/systemone";
    homepage = "https://huggingface.co/hindsight-ai/hs-decide-1-flash";
    license = lib.licenses.asl20;
    mainProgram = "hindsight-decision";
    platforms = [ "x86_64-linux" ];
  };
}
