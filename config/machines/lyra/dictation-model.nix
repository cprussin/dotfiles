# The speech model domicile's dictation runs, put where domicile looks for it so
# that dictation doesn't offer to download it (661 MB) on its first use.
#
# The directory, commit and hashes are domicile's own, from its
# platform/media/transcribe/src/model_files.rs and speech-models/src/curl.rs.  If
# domicile moves to another model, dictation offers the download again until
# they are updated here.
{
  lib,
  pkgs,
  ...
}: let
  from = "https://huggingface.co/csukuangfj/sherpa-onnx-nemo-parakeet-tdt-0.6b-v2-int8/resolve/84b478d541cdbf0c296a7ab5f1e20a6f8f998114";
  files = {
    "encoder.int8.onnx" = "92a10bd9c23936ea0566c29f963bc57c2a5df4261b6a8921c39abea66557ca8b";
    "decoder.int8.onnx" = "4d097bae3bac5c96018d5293ba39f1b657296102b142affda40378f38b020f41";
    "joiner.int8.onnx" = "77a29f3e5ac7d37074e0af465391b80f314015d5b97f0f90c6c7767f1d56f428";
    "tokens.txt" = "ec182b70dd42113aff6c5372c75cac58c952443eb22322f57bbd7f53977d497d";
  };
in {
  primary-user.home-manager.xdg.stateFile = lib.mapAttrs' (name: sha256:
    lib.nameValuePair "domicile/speech/parakeet-tdt-0.6b-v2-int8/${name}" {
      source = pkgs.fetchurl {
        url = "${from}/${name}";
        inherit sha256;
      };
    })
  files;
}
