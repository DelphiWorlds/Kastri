# App Review Demo

## Description

Demonstrates implementation of app review frameworks on Android and iOS.

## Supported versions

Delphi 13.x

## Project Configuration

### Android

In the Libraries node of the Android 32-bit target in Project Manager, add:

* `review-2.0.2.jar` 
* `core-common-2.0.4.aar`
  
from the `ThirdParty\Android` folder in Kastri. Also **DISABLE**:

* `core-common-2.0.4-dex.jar`

by right-clicking the library and clicking `Disable`, for **BOTH Android 32-bit and Android 64-bit targets**

## Usage

It's as simple as adding the `DW.AppReview` unit and this one line of code:

```
  AppReview.RequestReview;
```

Unfortunately, neither Android nor iOS appear to support any reliable way of knowing whether a user has already submitted a review, however if the user has done so already, calling `RequestReview` should do nothing at all.


