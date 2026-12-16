# Changelog

## [3.0.3](https://github.com/convertcom/javascript-sdk/compare/js-sdk-utils-v3.0.2...js-sdk-utils-v3.0.3) (2026-12-16)


### Bug Fixes

* **api:** keep tracking events enqueued during a queue release ([42353f1](https://github.com/convertcom/javascript-sdk/commit/42353f174ea22856810613f3c04c0d087e0aefdc))

## [3.0.2](https://github.com/convertcom/javascript-sdk/compare/js-sdk-utils-v3.0.1...js-sdk-utils-v3.0.2) (2026-12-15)


### Bug Fixes

* retry a failed config fetch and keep refreshing after a failure ([bf1f38f](https://github.com/convertcom/javascript-sdk/commit/bf1f38fee9fd89f2ead44da9f2737a42f9a1476b))

## [3.0.1](https://github.com/convertcom/javascript-sdk/compare/js-sdk-utils-v3.0.0...js-sdk-utils-v3.0.1) (2026-08-09)


### Bug Fixes

* **build:** bump rollup-plugin-typescript2 to 0.37 for picomatch 2.3.2 ([15633da](https://github.com/convertcom/javascript-sdk/commit/15633daef67aeb13f4f8f0b48b4d3e9df3c30264))
* **deps:** drop build-generated peerDependency churn from the diff ([4b6bbdd](https://github.com/convertcom/javascript-sdk/commit/4b6bbdda5059bc6d9b4163f8a0bbc7e613c6e5ea))

## [3.0.0](https://github.com/convertcom/javascript-sdk/compare/js-sdk-utils-v2.4.1...js-sdk-utils-v3.0.0) (2026-07-24)


### ⚠ BREAKING CHANGES

* **bucketing:** bucketing layout is now selected by experience.version; experiences at version > 11 use the new anchored layout instead of the packed cumulative walk.

### Features

* **bucketing:** anchored (ramping) bucketing layout selected by experience version ([03bfb5e](https://github.com/convertcom/javascript-sdk/commit/03bfb5ef5d0568658d985ed962dd8f36d5d62214))

## [2.4.1](https://github.com/convertcom/javascript-sdk/compare/js-sdk-utils-v2.4.0...js-sdk-utils-v2.4.1) (2026-06-05)


### Bug Fixes

* **js-sdk:** pick up Web Worker runtime detection fix from js-sdk-utils ([7d47d87](https://github.com/convertcom/javascript-sdk/commit/7d47d87a82b6797e7683205a26a5f60589d3c06e))
* **utils:** classify browser Web Workers as browser runtime in HttpClient ([e17f06e](https://github.com/convertcom/javascript-sdk/commit/e17f06edc9cb7885ee428ae68a66dffe6c634002))
* **utils:** classify browser Web Workers as browser runtime in HttpClient ([49b2af0](https://github.com/convertcom/javascript-sdk/commit/49b2af0e2a5ce444c2bec57a474324fff2bf5a4b))
* **utils:** tolerate null self in worker runtime detection ([d852dc3](https://github.com/convertcom/javascript-sdk/commit/d852dc370653581abe3d656eb3c35cd2f0edd587))

## [2.4.0](https://github.com/convertcom/javascript-sdk/compare/js-sdk-utils-v2.3.0...js-sdk-utils-v2.4.0) (2026-05-25)


### Features

* **utils:** always announce as Convert SDK via ConvertAgent User-Agent ([0c68a45](https://github.com/convertcom/javascript-sdk/commit/0c68a45bba928c206474a0c569eb654c9f5a53ee))
* **utils:** always announce as Convert SDK via ConvertAgent User-Agent ([fa7e6f9](https://github.com/convertcom/javascript-sdk/commit/fa7e6f9726fa612fe1cca56c60dcc6e38e54d0a5))

## [2.3.0](https://github.com/convertcom/javascript-sdk/compare/js-sdk-utils-v2.2.3...js-sdk-utils-v2.3.0) (2026-05-21)


### Features

* adding cookie (exist , not exist) conditions ([f5529c3](https://github.com/convertcom/javascript-sdk/commit/f5529c3d82988ff5896082d14e1404db85f401cb))
* adding cookie (exist , not exist) conditions ([8183b67](https://github.com/convertcom/javascript-sdk/commit/8183b67d4aeb22a2627f07b60313cc3dc8b844d7))

## [2.2.3](https://github.com/convertcom/javascript-sdk/compare/js-sdk-utils-v2.2.2...js-sdk-utils-v2.2.3) (2025-09-05)


### Bug Fixes

* expose "data" property ([5df9d29](https://github.com/convertcom/javascript-sdk/commit/5df9d295af348485a2f8a1aff8c5440ef1552681))
* Improve numeric check utility ([af0d74c](https://github.com/convertcom/javascript-sdk/commit/af0d74cd027664da90d719a9b9a325dbf60ee62d))
* Improve numeric check utility ([dc49c20](https://github.com/convertcom/javascript-sdk/commit/dc49c20f4237b63ecda1ed5d230d228e8b35d2a7))

## [2.2.2](https://github.com/convertcom/javascript-sdk/compare/js-sdk-utils-v2.2.1...js-sdk-utils-v2.2.2) (2025-03-26)


### Bug Fixes

* expose "data" property ([9c5528d](https://github.com/convertcom/javascript-sdk/commit/9c5528d8989bbca80c7c4b56fa8fb1b4e1d2826d))

## [2.2.1](https://github.com/convertcom/javascript-sdk/compare/js-sdk-utils-v2.2.0...js-sdk-utils-v2.2.1) (2025-03-26)


### Bug Fixes

* handle numeric strings in comparison rules ([cbca105](https://github.com/convertcom/javascript-sdk/commit/cbca1051a314bf22d40fb95ba035474632f7018d))

## [2.2.0](https://github.com/convertcom/javascript-sdk/compare/js-sdk-utils-v2.1.0...js-sdk-utils-v2.2.0) (2024-09-26)


### Features

* enable "keepalive" on "fetch" ([8574193](https://github.com/convertcom/javascript-sdk/commit/85741934738275981d7bd2079b69e959adf93c1b))

## [2.1.0](https://github.com/convertcom/javascript-sdk/compare/js-sdk-utils-v2.0.0...js-sdk-utils-v2.1.0) (2024-07-16)


### Features

* generate rollup config per package ([1f00878](https://github.com/convertcom/javascript-sdk/commit/1f008780cc716a697e1a80bb407159b783f88a9f))


### Bug Fixes

* properly process "equals" comparison against object keys ([db2231d](https://github.com/convertcom/javascript-sdk/commit/db2231dc6dd1f6f82181c1e060ca4245242f7c0e))
* resolve missing dependencies for type declarations ([4fa0feb](https://github.com/convertcom/javascript-sdk/commit/4fa0feb2926acfc7ec82ec0b41c46b8f3753b7f1))

## [2.0.0](https://github.com/convertcom/javascript-sdk/compare/js-sdk-utils-v1.1.3...js-sdk-utils-v2.0.0) (2024-03-23)


### ⚠ BREAKING CHANGES

* use generated API config types to match the published specs at https://api.convert.com/doc/serving/

### Features

* use generated API config types to match the published specs at https://api.convert.com/doc/serving/ ([681d038](https://github.com/convertcom/javascript-sdk/commit/681d03845c2d36e303930865275677e8a37faa15))

## [1.1.3](https://github.com/convertcom/javascript-sdk/compare/js-sdk-utils-v1.1.2...js-sdk-utils-v1.1.3) (2024-03-12)


### Bug Fixes

* more robust utility for checking plain object ([c4c28bf](https://github.com/convertcom/javascript-sdk/commit/c4c28bf82765054011a170bceeaa0488cf364437))

## [1.1.2](https://github.com/convertcom/javascript-sdk/compare/js-sdk-utils-v1.1.1...js-sdk-utils-v1.1.2) (2024-02-16)


### Bug Fixes

* case-insensitive "equal" and "matches" comparisons ([b9dea18](https://github.com/convertcom/javascript-sdk/commit/b9dea189fe0e4ff52ebfa2ec547205cfe9c30304))

## [1.1.1](https://github.com/convertcom/javascript-sdk/compare/js-sdk-utils-v1.1.0...js-sdk-utils-v1.1.1) (2024-02-15)


### Bug Fixes

* less/lessEqual comparison negation logic ([8a1ed8f](https://github.com/convertcom/javascript-sdk/commit/8a1ed8f9ddfb0bf89da1619e04c9b04b3c424480))

## [1.1.0](https://github.com/convertcom/javascript-sdk/compare/js-sdk-utils-v1.0.2...js-sdk-utils-v1.1.0) (2024-01-18)


### Features

* introduce Context.updateVisitorProperties and Context.getConfigEntity ([0238d18](https://github.com/convertcom/javascript-sdk/commit/0238d18afa1699261c1acc30514931937dd430a1))

## [1.0.2](https://github.com/convertcom/javascript-sdk/compare/js-sdk-utils-v1.0.1...js-sdk-utils-v1.0.2) (2023-11-19)


### Bug Fixes

* support edge runtime ([31056bc](https://github.com/convertcom/javascript-sdk/commit/31056bc38db7370e673fc693b5446dce8abf30d1))

## [1.0.1](https://github.com/convertcom/javascript-sdk/compare/js-sdk-utils-v1.0.0...js-sdk-utils-v1.0.1) (2023-11-09)


### Bug Fixes

* correct types declarations at built time ([2141e80](https://github.com/convertcom/javascript-sdk/commit/2141e800049f9bcbf4641444b763443f196de146))

## 1.0.0 (2023-11-08)


### ⚠ BREAKING CHANGES

* extract rule-manager, bucketing-manager, and log-manager as peer dependencies

### Features

* controlled bundle cache via environment variables ([449a3fe](https://github.com/convertcom/javascript-sdk/commit/449a3fe6a80f8cbaa2acf6aceb6c6b73eea387d3))
* extend rule manager ([3287c3b](https://github.com/convertcom/javascript-sdk/commit/3287c3bd9dcfc059d3131925b8d4fc03ac6a7092))
* favor sendBeacon over fetch for sending tracking events ([c6418bb](https://github.com/convertcom/javascript-sdk/commit/c6418bb6a261875467913de923370a1263409333))


### Bug Fixes

* expose serialize helper ([7568f01](https://github.com/convertcom/javascript-sdk/commit/7568f01119f7144e139cc81f4427e41de6b7eb14))
* rename npm packages ([ab54f2f](https://github.com/convertcom/javascript-sdk/commit/ab54f2ff6da4bb11caf28136117d871b48b262ef))


### Performance Improvements

* configure whether logging is enabled ([fffd9ad](https://github.com/convertcom/javascript-sdk/commit/fffd9ade05178bf5b42d11f1b0c462f94dae59c9))


### Code Refactoring

* extract rule-manager, bucketing-manager, and log-manager as peer dependencies ([2f26d4b](https://github.com/convertcom/javascript-sdk/commit/2f26d4be5cfe4ab8c8c499a2c2536368483ae74f))
