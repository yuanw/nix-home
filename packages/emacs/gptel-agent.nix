{
  melpaBuild,
  fetchFromGitHub,
  # Elisp dependencies
  gptel ? null,
  yaml ? null,
  orderless ? null,
  ...
}:
melpaBuild {
  pname = "gptel-agent";
  version = "0-unstable-2026-12-05";
  src = fetchFromGitHub {
    owner = "karthink";
    repo = "gptel-agent";
    rev = "e5b92d8bca40516d811acd34839095d05d347e78";
    sha256 = "sha256-NzcRsMpmWq0l9/8NhYTqCBpfWxkm0w+biQ3FS0dcmFI=";
  };

  packageRequires = [
    gptel
    yaml
    orderless
  ];

  preferLocalBuild = true;
  allowSubstitutes = false;

}
