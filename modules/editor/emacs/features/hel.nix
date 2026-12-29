{ modalEditing, ... }:

{
  enable = modalEditing == "hel";

  epkgs = epkgs: [
    epkgs.hel
    epkgs.hel-leader
    epkgs.hel-collection
    # hel-org still targets Hel 0.x (hel-mark-inner-thing / hel-set-region);
    # enable again once it supports Hel 2.0 on develop.
    # epkgs.hel-org
    epkgs.consult
    epkgs.embark-consult
    epkgs.which-key
  ];

  elispFile = ./hel.el;
}
