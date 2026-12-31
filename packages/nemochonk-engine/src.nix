# Pinned sources for MiaAI-Lab/NemoChonk-Engine (custom C++17/C11/CUDA 13
# inference engine for NemoChonk-Nano-95B on DGX Spark GB10 / sm_121a).
#
# - src: MiaAI-Lab/NemoChonk-Engine main (v1.1+).
# - mistralCommonWheel: mistral-common 2.0.0rc1 pure-Python wheel from PyPI
#   (adds official Tekken v15 tokenizer support required by Mistral 5 /
#   NemoChonk; nixpkgs currently ships 1.12.0).
{
  fetchFromGitHub,
  fetchurl,
}:

{
  src = fetchFromGitHub {
    owner = "MiaAI-Lab";
    repo = "NemoChonk-Engine";
    rev = "7d6567195a5863732a618ebd620e5fd9fd2cdb7e";
    hash = "sha256-FsHzi+gdo49IvmJsWZOpsaYfCsvmnPNchTB8LcGMcnQ=";
  };

  mistralCommonWheel = fetchurl {
    url = "https://files.pythonhosted.org/packages/41/6d/76733c51da0c8a500041c6b8b1dfa68c79cbec67246db08297d539b6cbed/mistral_common-2.0.0rc1-py3-none-any.whl";
    hash = "sha256-hBIcE8lFirFKJp33F1g+v32jJmyECdAVTvtqry2J5jQ=";
  };
}
