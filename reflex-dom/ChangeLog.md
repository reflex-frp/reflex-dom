# Revision history for reflex-dom

## 0.8.0.0

* Require reflex 0.11 and reflex-dom-core 0.10. reflex-dom re-exports reflex-dom-core, so this inherits its breaking changes: see reflex-dom-core's ChangeLog.md.

## 0.7.0.0

* Require jsaddle-warp >= 0.9.9.7 with the `use-warp` flag. Before that version, a WebSocket send could block the batch loop ([ghcjs/jsaddle#172](https://github.com/ghcjs/jsaddle/pull/172)).
* Require reflex < 0.11, because reflex 0.11 removes `EventTriggerRef` and changes the host API.
* Allow aeson 2.3.
* Build with reflex-dom-core 0.9 (ghcjs-dom / jsaddle-dom 0.10, with
  bindings regenerated from current specifications).  reflex-dom
  re-exports reflex-dom-core, so this inherits its breaking changes: see
  reflex-dom-core's ChangeLog.md.

## 0.6.3.4

* Fix WASM related issues

## 0.6.3.3

* Support GHC 9.12

## 0.6.3.2-r1

* Require reflex-dom-core >= 0.8.1.0

## 0.6.3.2

* Build with GHC 9.10

## 0.6.3.1-r1

* Require reflex-dom-core >= 0.8.1.0

## 0.6.3.1

* Don't depend on webkit2gtk on android

## 0.6.3.0

* Use android-activity 0.2
* Fix bug in android back button handler

## 0.6.2.0

* [#452](https://github.com/reflex-frp/reflex-dom/pull/452) Allow file access on newer android, following usage recommended by the [official docs](https://developer.android.com/reference/androidx/webkit/WebViewAssetLoader)
* [#453](https://github.com/reflex-frp/reflex-dom/pull/453) History management for android

## 0.6.1.1-r1

* Loosen reflex-dom-core version bounds to allow reflex-dom-core 0.7.*

## 0.6.1.1

* Compile with -fPIC

## 0.6.1.0-r1

* Loosen reflex-dom-core version bounds

## 0.6.1.0

* Update for new dependent-map and dependent-sum (after the "some" package split)

## 0.6.0.0

* ([#379](https://github.com/reflex-frp/reflex-dom/pull/379)) Re-export all modules from `reflex-dom-core`. The newly re-exported modules are:
    * `Foreign.JavaScript.Utils`
    * `Reflex.Dom.Builder.Hydratable`
    * `Reflex.Dom.Modals.Class`
    * `Reflex.Dom.Prerender`
    * `Reflex.Dom.Time`
    * `Reflex.Dom.WebSocket.Query`
    * `Reflex.Dom.Xhr.FormData`
* ([#366](https://github.com/reflex-frp/reflex-dom/pull/366)) Bump bounds for `reflex` to include 0.7.

## 0.5.3

* On Android, enable prompting the user for geolocation
  permissions on demand by default. See
  https://developer.android.com/reference/android/webkit/WebChromeClient.html#onGeolocationPermissionsShowPrompt(java.lang.String,%20android.webkit.GeolocationPermissions.Callback)
  for details.

 * Add `< 0.7` upper bound for reflex

## 0.5.2

* The default jsaddle backend on macOS when built from nix
  is now jsaddle-wkwebview, matching the behaviour of cabal
  builds.

## 0.5

* Re-export new hydration widget "mainWidget" functions.

* The use-warp flag now properly takes precedence on macOS.
