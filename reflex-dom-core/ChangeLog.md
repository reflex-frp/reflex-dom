# Revision history for reflex-dom-core

## 0.10.0.0

This release supports reflex 0.11. Code that uses `MonadWidget` should mostly keep compiling. Code with its own host or `DomBuilder` instances needs changes, see reflex's ChangeLog as well.

### Breaking changes

* Require reflex 0.11.
* `NotReady` is no longer a superclass of `DomBuilder`, and `Reflex.Dom.Builder.Class` no longer re-exports it. `MonadWidget` and `PrerenderClientConstraint` still include it, and reflex-dom's monads still have instances, which do nothing. reflex deprecates the class, so drop the constraint where you can.
* Functions like `dyn`, `dynText`, `elDynAttr`, `textInput`, `virtualList` and `webSocket` need `MonadHold t m` instead of `PostBuild t m`. `MonadWidget` and `PrerenderClientConstraint` still include `PostBuild`, and reflex-dom's monads still have instances. `getPostBuild` is now the same as `now`.
* `DomCoreWidget`, `StaticWidget` and the `Client` of `HydrationDomBuilderT` no longer have a `PostBuildT` layer. The instances for `PostBuildT` moved to `Reflex.Dom.Old`.
* `EventChannel` is now a `Chan [TriggerQueueEntry DomTimeline]`. A host that reads it has to fire the `TriggerQueueOccurrence`s and run the `TriggerQueueEnd` actions after that frame, like `processAsyncEvents` does.
* The functions passed to `attachImmediateWidget`, `attachHydrationWidget` and `attachWidget''` no longer return a post-build trigger.
* `runHydrationDomBuilderT` and `runHydrationRunnerT` take a function that queues `TriggerQueueEntry`s (`EnqueueTriggerInvocations`) instead of a `Chan`. With a `Chan`, pass `writeChan chan`. `askEvents` is now `askEnqueueTriggerInvocations`.
* Remove `_hydrationDomBuilderEnv_unreadyChildren`, `_hydrationDomBuilderEnv_commitAction`, `ChildReadyState` and `EventFilterTriggerRef`, and the re-export of `EventTriggerRef`.

### Fixes

* DOM events that were queued while their reflex event was torn down and set up again are no longer lost.

## 0.9.0.0

* Fix hydration of keyed collections (`traverseDMapWithKeyWithAdjust`, `traverseIntMapWithKeyWithAdjust`, `traverseDMapWithKeyWithAdjustWithMove`, and so `listWithKey`, `listHoldWithKey`, `simpleList`, etc.) that are patched before switchover, for example at `postBuild`. Their server-rendered children were deleted after hydration whenever the DOM update for such a patch ran after the hydration pass, which always happens with the wasm and JavaScript backends.
* Under jsaddle, `removeSubsequentNodes`, `extractBetweenExclusive` and `extractUpTo` no longer wait for the page at every sibling node. This made replacing the content of a `dyn` or `widgetHold` very slow over jsaddle-warp.
* Under jsaddle, DOM updates no longer wait for the page when they request an animation frame. The wait blocked the thread that fires the app's events, for a round trip per batch of updates, or forever when the page was gone.
* Allow aeson 2.3.
* Build with ghcjs-dom 0.10 / jsaddle-dom 0.10 (bindings regenerated from
  current specifications).  The `EventType` family follows the
  specifications' event types: `Click` and `Contextmenu` are
  `PointerEvent`s, the drag events `DragEvent`s, `Input` an `InputEvent`
  and `Submit` a `SubmitEvent`.
  Events no longer in any specification (`beforecut`, `beforecopy`,
  `beforepaste`, `mousewheel`, `search`) are still bound by name.
* New manual flag `jsffi` (default on).  On the JavaScript backends,
  turning it off (together with ghcjs-dom's `jsffi` flag) builds the jsaddle
  implementation (`src-ghc`) instead of the JavaScript FFI one, for
  applications written against jsaddle.

## 0.8.1.4
* Support hashable 1.5 in JS backend

## 0.8.1.3
* Fixes for JS backend FFI

## 0.8.1.2
* Support GHC 9.12

## 0.8.1.1
* Support GHC 9.10

## 0.8.1.0

* Add functions for managing history (popHistoryState and manageHistoryExposingExternalUpdates)

## 0.8.0.0-r1

* Loosen lens version bounds

## 0.8.0.0

* Support reflex 0.9
* *Breaking change*: tableDynAttr now requires an `Eq` constraint on the row value type
* *Breaking change*: all of the virtualList functions in Reflex.Dom.Widget.Lazy now require an `Eq` constraint on the row value type

## 0.7.0.3

* Loosen version bounds of aeson, ref-tf and constraints

## 0.7.0.2

* Require reflex >= 0.8.2.1 and switch to `commutative-semigroups`

## 0.7.0.1

* Add a variant of `postForms` that allows the `XhrRequestConfig` to be specified.

## 0.7.0.0

* ([#429](https://github.com/reflex-frp/reflex-dom/pull/429)) **(Breaking change)** Remove HasJS, HasJSContext and MonadJS. This change also removes the `js` type parameter from `Prerender`. Change `Prerender js t m` to `Prerender t m`.
  * `Reflex.Dom.WebSocket.Foreign.newWebSocket` takes one fewer argument: the first argument used to be a js context

## 0.6.3.0

* Remove calls to `eval` in Reflex.Dom.Builder.Immediate when compiling with ghcjs

## 0.6.2.1

* Fix hlint complaints with newer GHC.

## 0.6.2.0

* ([#400](https://github.com/reflex-frp/reflex-dom/pull/400/files)) Set value of input elements in static renderer

## 0.6.1.0

* Bump version bounds
* Update for new dependent-map and dependent-sum version (after the "some" package split)
* Add `MonadAtomicRef` instance for `UnrunnableT`
* Fix ([#467](https://github.com/reflex-frp/reflex-dom/issues/467)): Prevent multiple firings of XHR response event
* Updates for GHC 8.10
* Move `HasSetValue` from Reflex.Dom.Widget.Input to Reflex.Dom.Builder.Class and add an instance for `TextAreaElementConfig`
* Add `now` to the `MonadHold` instance for `UnrunnableT`


## 0.6.0.0

* ([#375](https://github.com/reflex-frp/reflex-dom/pull/375)) **(Breaking change)** Expose resized dimensions from `resizeDetector`, `resizeDetectorWithStyle`, and `resizeDetectorWithAttrs` from `Reflex.Dom.Widget.Resize`.
* ([#374](https://github.com/reflex-frp/reflex-dom/pull/374)) **(Breaking change)** Provide text clipboard data as value of `Paste` event.
* ([#348](https://github.com/reflex-frp/reflex-dom/pull/348)) **(Breaking change)** Make XHR response headers case insensitive by changing `_xhrResponse_headers :: Map Text Text` to `_xhrResponse_headers :: Map (CI Text) Text`.
* ([#225](https://github.com/reflex-frp/reflex-dom/pull/225)) **(Breaking change)** Add a functional dependency to `HasDomEvent`.
* ([#342](https://github.com/reflex-frp/reflex-dom/issues/342)) **(Breaking change)** The mouse wheel event is now a `WheelEventResult` rather than `()`. This provides information about the wheel's motion beyond the fact that it merely moved.
* ([#353](https://github.com/reflex-frp/reflex-dom/pull/353)) Support GHC 8.8.
* ([#358](https://github.com/reflex-frp/reflex-dom/pull/358)) Fix attribute support for explicitly namespaced elements.
* ([#363](https://github.com/reflex-frp/reflex-dom/pull/363)) Remove deprecation warnings for the following widgets in
  `Reflex.Dom.Widget.Basic`:
    * `Link`
    * `button`
    * `dtdd`
    * `linkClass`
    * `link`
    * `tabDisplay`
    * `tableDynAttr`
* ([#361](https://github.com/reflex-frp/reflex-dom/pull/361)) Fix bug in hydration causing the JavaScript to crash when dealing with unexpected HTML.
* ([#310](https://github.com/reflex-frp/reflex-dom/issues/310)) Fix the static rendering of which dropdown value is selected.
* ([#364](https://github.com/reflex-frp/reflex-dom/pull/364)) Export attributes used for controlling hydration at the element level:
  * "data-ssr" is now available as `Reflex.Dom.Builder.Immediate.hydratableAttribute`.
  * "data-hydration-skip" is now available as `Reflex.Dom.Builder.Immediate.skipHydrationAttribute`.
* ([#366](https://github.com/reflex-frp/reflex-dom/pull/366)) Bump bounds for `reflex` to include 0.7.

## 0.5.3

* Deprecate a number of old inflexible widget helpers in `Reflex.Dom.Widget.Basic`:
    * `Link`
    * `button`
    * `dtdd`
    * `linkClass`
    * `link`
    * `tabDisplay`
    * `tableDynAttr`

  And in `Reflex.Dom.Widget.Input`:
    * `TextInput`
    * `TextAreaConfig`
    * `CheckboxConfig`
    * `FileInput`
* Add `< 0.7` upper bound for `reflex`.

## 0.5.2

* Update to use new dependent-sum/map packages and drop dependency on `*Tag` classes (e.g., `ShowTag`).

* Update version bounds of base, containers, and stm

* Update to use the newly split `these`/`semialign` packages. To use the pre-split `these` package, set the `split-these` flag to false.

* Reintroduce "data-ssr": elements without this attribute are skipped during
  hydration.

* Fix an issue in the hydration tests that prevented the test from finding the chromium executable

* Relax constraints on `dyn` and `widgetHold` to match the ones in `networkView` and `networkHold` respectively

* Fix prerender for RequesterT so that it doesn't accidentally discard a request that is made at the same moment as getPostBuild's Event fires

## 0.5.1

* Added support for marking elements with a "data-skip-hydration" attribute, which will cause hydration to ignore and skip over them.

* Removed "data-ssr" attributes from statically rendered output.

## 0.5

* Add HydrationDomBuilderT to support hydration of statically rendered DOM nodes. See the note at the top of Reflex.Dom.Builder.Immediate.

* As a result of the hydration changes, the Prerender class has changed, the type of `prerender` has changed and it is now a class method.

* Add the Reflex.Dom.Xhr.FormData module to make posting formdata over xhr more convenient.
