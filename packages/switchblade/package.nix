{
  lib,
  bloodStdenv,
  buildBloodPackage,
  fetchFromGitHub,
  makeWrapper,
  makeBinaryWrapper,
  apple-sdk_15 ? null,
  darwinMinVersionHook ? null,
  icu,
  pkg-config,
  wayland-scanner,
  wayland-protocols,
  wgpu-native,
  cairo,
  libpng,
  harfbuzz,
  fontconfig,
  freetype,
  wayland,
  libxkbcommon,
  libxcb,
  curl,
  vulkan-loader,
}:
let
  inherit (bloodStdenv.hostPlatform) isDarwin isLinux;
  version = "0.1.12";

  guiLibs = [
    wgpu-native
    cairo
    libpng
    harfbuzz
    fontconfig
    freetype
    wayland
    libxkbcommon
    libxcb
    vulkan-loader
  ];
in
buildBloodPackage {
  pname = "switchblade";
  inherit version;

  src = fetchFromGitHub {
    owner = "anomalyco";
    repo = "switchblade";
    tag = "v${version}";
    hash = "sha256-JXGGGrASwKjkSOmDXJt0LkYUoXcJiHekcsmSFTz29iU=";
  };

  entry = "switchblade.main";
  toolchain = "0.0.30";
  depsHash = null;

  nativeBuildInputs =
    lib.optionals isDarwin [
      makeBinaryWrapper
    ]
    ++ lib.optionals isLinux [
      makeWrapper
      pkg-config
      wayland-scanner
    ];

  buildInputs =
    lib.optionals isDarwin [
      apple-sdk_15
      (darwinMinVersionHook "15.0")
      icu
    ]
    ++ lib.optionals isLinux (
      lib.concatMap (p: [
        (lib.getLib p)
        (lib.getDev p)
      ]) (guiLibs ++ [ wayland-protocols ])
    );

  env = lib.optionalAttrs isDarwin {
    BLOOD_CC = "${bloodStdenv.cc}/bin/clang";
    SDKROOT = apple-sdk_15.sdkroot;
    MACOSX_DEPLOYMENT_TARGET = "15.0";
    NIX_CC_WRAPPER_SUPPRESS_TARGET_WARNING = "1";
    # Nix's cc-wrapper injects -mmacos-version-min=..., while Blood passes
    # --target=arm64-apple-macosx15.0; upstream builds C/ObjC sources with -Werror,
    # and Clang 23+ flags -Wunused-but-set-global in emoji_semantic_mac.m.
    NIX_CFLAGS_COMPILE = "-Wno-overriding-option -Wno-unused-but-set-global";
  };

  # Blood probes Apple's /usr/bin/clang metadata even when BLOOD_CC is set.
  __sandboxProfile = lib.optionalString isDarwin ''
    (allow file-read-metadata (literal "/usr/bin/clang"))
  '';

  preConfigure = ''
    bash scripts/write-build-info.sh "${version}" release switchblade
  ''
  + lib.optionalString isLinux ''
    # `libs/ui/package.blood` links libgui2linux from `libs/ui/.build/linux`.
    # Compile its Linux host with the same Clang toolchain Blood uses.
    WGPU_NATIVE_PREFIX=${lib.getDev wgpu-native} \
      bash libs/gui2/linux/build.sh libs/ui/.build/linux
    ln -sf ${lib.getLib wgpu-native}/lib/libwgpu_native.so libs/ui/.build/linux/libwgpu_native.so
  '';

  # Upstream's suite needs /bin utilities, fontconfig config and a GPU runtime;
  # skip it in the build sandbox and smoke-test the installed binary instead.
  doCheck = false;

  postInstall =
    if isDarwin then
      ''
        app="$out/Applications/Switchblade.app"
        mkdir -p "$app/Contents/MacOS" "$app/Contents/Resources"
        mv "$out/bin/switchblade" "$app/Contents/MacOS/switchblade"

        if [ -f assets/AppIcon.icns ]; then
          cp assets/AppIcon.icns "$app/Contents/Resources/AppIcon.icns"
        fi
        if [ -f assets/Assets.car ]; then
          cp assets/Assets.car "$app/Contents/Resources/Assets.car"
        fi
        if [ -d assets/icons ]; then
          mkdir -p "$app/Contents/Resources/icons"
          for ic in assets/icons/*.png assets/icons/*.icns; do
            [ -f "$ic" ] && cp "$ic" "$app/Contents/Resources/icons/$(basename "$ic")"
          done
        fi

        cat > "$app/Contents/Info.plist" <<PLIST
        <?xml version="1.0" encoding="UTF-8"?>
        <!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
        <plist version="1.0">
        <dict>
          <key>CFBundleIdentifier</key><string>anomaly.switchblade</string>
          <key>CFBundleName</key><string>Switchblade</string>
          <key>CFBundleDisplayName</key><string>Switchblade</string>
          <key>CFBundleExecutable</key><string>switchblade</string>
          <key>CFBundleIconFile</key><string>AppIcon</string>
          <key>CFBundleIconName</key><string>AppIcon</string>
          <key>CFBundlePackageType</key><string>APPL</string>
          <key>CFBundleShortVersionString</key><string>${version}</string>
          <key>CFBundleVersion</key><string>1</string>
          <key>LSMinimumSystemVersion</key><string>15.0</string>
          <key>LSUIElement</key><true/>
          <key>CFBundleURLTypes</key>
          <array>
            <dict>
              <key>CFBundleTypeRole</key><string>Viewer</string>
              <key>CFBundleURLName</key><string>anomaly.switchblade</string>
              <key>CFBundleURLSchemes</key>
              <array>
                <string>switchblade</string>
              </array>
            </dict>
          </array>
          <key>NSHighResolutionCapable</key><true/>
          <key>NSCalendarsFullAccessUsageDescription</key><string>Switchblade displays and creates calendar events and opens meeting links locally.</string>
          <key>NSCalendarsUsageDescription</key><string>Switchblade displays and creates calendar events and opens meeting links locally.</string>
          <key>NSCameraUsageDescription</key><string>Switchblade previews your camera locally in Camera Mirror mode.</string>
          <key>NSAppleEventsUsageDescription</key><string>Switchblade uses Automation to list or switch your open browser tabs, save the current page, and run system or media commands you trigger.</string>
          <key>NSBluetoothAlwaysUsageDescription</key><string>Switchblade lists your paired Bluetooth devices and connects or disconnects them locally.</string>
          <key>NSBluetoothPeripheralUsageDescription</key><string>Switchblade lists your paired Bluetooth devices and connects or disconnects them locally.</string>
          <key>NSContactsUsageDescription</key><string>Switchblade searches your contacts and shows upcoming birthdays locally in memory.</string>
        </dict>
        </plist>
        PLIST

        makeWrapper "$app/Contents/MacOS/switchblade" "$out/bin/switchblade"

        install -Dm644 LICENSE "$out/share/licenses/switchblade/LICENSE"
        install -Dm644 libs/bwasm/LICENSE "$out/share/licenses/switchblade/LICENSE.bwasm"
      ''
    else
      ''
        install -Dm644 packaging/aur/switchblade.desktop \
          "$out/share/applications/switchblade.desktop"
        install -Dm644 assets/AppIcon-1024.png \
          "$out/share/icons/hicolor/1024x1024/apps/switchblade.png"
        install -Dm644 assets/AppIcon-1024.png \
          "$out/share/icons/hicolor/512x512@2/apps/switchblade.png"
        install -Dm644 assets/icons/vamp.png \
          "$out/share/icons/hicolor/512x512/apps/switchblade.png"
        install -Dm644 LICENSE "$out/share/licenses/switchblade/LICENSE"
        install -Dm644 libs/bwasm/LICENSE "$out/share/licenses/switchblade/LICENSE.bwasm"
      '';

  postFixup = lib.optionalString isLinux ''
    wrapProgram "$out/bin/switchblade" \
      --prefix PATH : ${lib.makeBinPath [ curl ]} \
      --prefix LD_LIBRARY_PATH : ${
        lib.makeLibraryPath [
          (lib.getLib wgpu-native)
          vulkan-loader
        ]
      }
  '';

  doInstallCheck = true;
  installCheckPhase = ''
    runHook preInstallCheck
    HOME="$TMPDIR" "$out/bin/switchblade" --version | grep -F "switchblade ${version}"
    HOME="$TMPDIR" "$out/bin/switchblade" --help > /dev/null
    runHook postInstallCheck
  '';

  meta = {
    description = "A small, sharp native keyboard launcher written in Blood";
    homepage = "https://github.com/anomalyco/switchblade";
    license = lib.licenses.mit;
    sourceProvenance = [ lib.sourceTypes.fromSource ];
    platforms = [
      "aarch64-darwin"
      "x86_64-linux"
      "aarch64-linux"
    ];
    mainProgram = "switchblade";
  };
}
