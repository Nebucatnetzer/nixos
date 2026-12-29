{
  fetchurl,
  jre_headless,
  lib,
  makeWrapper,
  stdenvNoCC,
}:
stdenvNoCC.mkDerivation (finalAttrs: {
  pname = "yacy";
  version = "1.942";
  src = fetchurl {
    url = "https://download.yacy.net/yacy_v${finalAttrs.version}_202608150808_f9c4b9700.tar.gz";
    hash = "sha256-LLMgDJUak9uKoOzg6nKq7rzmI4W3W/9OaQeT7Cwy+Z8=";
  };
  nativeBuildInputs = [ makeWrapper ];
  installPhase = ''
    runHook preInstall
    mkdir --parents $out/share
    cp --recursive . $out/share/yacy
    # Same Java options and classpath as startYACY.sh. The caller passes -startup DATA_PARENT.
    makeWrapper ${jre_headless}/bin/java $out/bin/yacy \
      --chdir $out/share/yacy \
      --add-flags "-Djava.awt.headless=true -Dfile.encoding=UTF-8" \
      --add-flag -Dsolr.directoryFactory=solr.MMapDirectoryFactory \
      --add-flag -classpath \
      --add-flag "$out/share/yacy:$out/share/yacy/lib/*" \
      --add-flag net.yacy.yacy
    runHook postInstall
  '';
  meta = {
    description = "Web crawler and search engine with a peer-to-peer index";
    homepage = "https://yacy.net";
    license = [
      lib.licenses.gpl2Plus
      lib.licenses.lgpl2Plus
    ];
    mainProgram = "yacy";
    platforms = lib.platforms.linux;
    sourceProvenance = [ lib.sourceTypes.binaryBytecode ];
  };
})
