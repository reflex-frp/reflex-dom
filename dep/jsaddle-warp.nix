{ pkgs }:
self: super: {
  # Native Warp needs a newer core than the pinned platform provides.
  jsaddle = if super.jsaddle-warp == null
    || (self.ghc.isGhcjs or false)
    || pkgs.lib.versionAtLeast super.jsaddle.version "0.9.9.0"
    then super.jsaddle
    else self.callHackageDirect {
      pkg = "jsaddle";
      ver = "0.9.9.4";
      sha256 = "sha256-6agO7Hj3wPFHHXV3hDWXt9LWW2h70OqvsM9v8n5dR5k=";
    } {};

  jsaddle-warp = if super.jsaddle-warp == null then null else
    pkgs.haskell.lib.overrideCabal
      (self.callHackageDirect {
        pkg = "jsaddle-warp";
        ver = "0.9.9.7";
        sha256 = "1dl7gq4dcvhylncl63hp9qcq3zxyriz615vnzln2blq2adwa5azp";
      } {})
      (old: {
        doCheck = super.jsaddle-warp.doCheck or false;
      });
}
