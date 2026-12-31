# MiaAI-Lab/NemoChonk-Engine — custom bare-metal C++17/C11/CUDA 13 inference
# engine for Mistral NemoChonk-Nano-95B on NVIDIA DGX Spark (GB10, sm_121a).
#
# Compiles:
#   - build/nemochonk_engine: native CUDA 13 engine daemon (zero PyTorch/vLLM)
#   - build/libnc_shm.so: POSIX shared-memory image ring library loaded via
#     ctypes by server/http_server.py at ../build/libnc_shm.so
#
# Also wraps the lightweight Python HTTP/SSE frontend (server/http_server.py)
# and PCA-256 MTP draft-head builder (scripts/build_pca_head.py) with
# mistral-common 2.0.0rc1 (Tekken v15), numpy, pillow, and opencv4.
{
  lib,
  fetchFromGitHub,
  fetchurl,
  symlinkJoin,
  makeWrapper,
  autoAddDriverRunpath,
  cudaPackages,
  python313Packages,
  target ? "spark",
}:

let
  inherit
    (import ./src.nix {
      inherit fetchFromGitHub fetchurl;
    })
    src
    mistralCommonWheel
    ;

  inherit (cudaPackages)
    backendStdenv
    cuda_nvcc
    cuda_crt
    cuda_cudart
    cccl
    libcublas
    ;

  cudaHome = symlinkJoin {
    name = "cuda-merged-${cudaPackages.cudaMajorMinorVersion}";
    paths = [
      cuda_nvcc
      cuda_crt
      cuda_cudart
      cccl
      libcublas.dev
      libcublas.include
      libcublas.lib
    ];
  };

  # mistral-common 2.0.0rc1 provides official Tekken v15 tokenization and
  # Pixtral image preprocessing for NemoChonk-Nano-95B.
  mistralCommon2 = python313Packages.buildPythonPackage {
    pname = "mistral-common";
    version = "2.0.0rc1";
    format = "wheel";
    src = mistralCommonWheel;
    doCheck = false;
    dependencies = with python313Packages; [
      pydantic
      pydantic-extra-types
      pycountry
      jsonschema
      tiktoken
      pillow
      requests
      numpy
      opencv4
    ];
  };

  frontendPython = python313Packages.python.withPackages (
    ps: with ps; [
      numpy
      pillow
      opencv4
      huggingface-hub
      mistralCommon2
    ]
  );
in
backendStdenv.mkDerivation {
  pname = "nemochonk-engine";
  version = "1.1-unstable-2026-12-31";

  inherit src;

  nativeBuildInputs = [
    cuda_nvcc
    makeWrapper
    autoAddDriverRunpath
  ];

  buildInputs = [
    cuda_crt
    cuda_cudart
    cccl
    libcublas.dev
    libcublas.include
    libcublas.lib
  ];

  # Build only the runtime binary and SHM ring library (skip GPU test_kernels).
  # CUDA_INC and LDFLAGS override the Makefile's hardcoded /usr/local/cuda path
  # and resolve -lcuda against cuda_cudart's lib/stubs; autoAddDriverRunpath
  # ensures /run/opengl-driver/lib is searched at runtime.
  buildPhase = ''
    runHook preBuild

    make -j"$NIX_BUILD_CORES" \
      TARGET=${lib.escapeShellArg target} \
      NVCC="${cudaHome}/bin/nvcc" \
      CUDA_INC="${cudaHome}/include" \
      LDFLAGS="-L${cudaHome}/lib64 -L${cudaHome}/lib -L${cudaHome}/lib/stubs -lcublasLt -lcublas -lcuda -lpthread -ldl -lrt" \
      build/nemochonk_engine build/libnc_shm.so

    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall

    # Preserve the relative layout expected by server/http_server.py, which
    # loads ../build/libnc_shm.so via ctypes relative to __file__.
    shareDir="$out/share/nemochonk-engine"
    mkdir -p "$shareDir/build" "$shareDir/server" "$shareDir/scripts" "$out/bin"

    install -m 0755 build/nemochonk_engine "$shareDir/build/nemochonk_engine"
    install -m 0755 build/libnc_shm.so "$shareDir/build/libnc_shm.so"
    cp -a server/http_server.py server/tekken_tokenizer.py server/vision_spool.py "$shareDir/server/"
    cp -a scripts/build_pca_head.py "$shareDir/scripts/"

    ln -s "$shareDir/build/nemochonk_engine" "$out/bin/nemochonk_engine"

    makeWrapper "${frontendPython}/bin/python3" "$out/bin/nemochonk-http" \
      --add-flags "$shareDir/server/http_server.py"

    makeWrapper "${frontendPython}/bin/python3" "$out/bin/nemochonk-build-pca-head" \
      --add-flags "$shareDir/scripts/build_pca_head.py"

    runHook postInstall
  '';

  passthru = {
    inherit cudaHome frontendPython mistralCommon2;
  };

  meta = {
    description = "Bare-metal C++17/CUDA 13 inference engine for Mistral NemoChonk-Nano-95B on DGX Spark";
    homepage = "https://github.com/MiaAI-Lab/NemoChonk-Engine";
    license = lib.licenses.asl20;
    platforms = [ "aarch64-linux" ];
    mainProgram = "nemochonk_engine";
  };
}
