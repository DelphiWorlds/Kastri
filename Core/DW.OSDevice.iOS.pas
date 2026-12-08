unit DW.OSDevice.iOS;

{*******************************************************}
{                                                       }
{                      Kastri                           }
{                                                       }
{         Delphi Worlds Cross-Platform Library          }
{                                                       }
{  Copyright 2020-2026 Dave Nottage under MIT license   }
{  which is located in the root folder of this library  }
{                                                       }
{*******************************************************}

interface

uses
  // iOS
  iOSapi.Foundation, iOSapi.AVFoundation,
  // DW
  DW.OSDevice;

type
  TPlatformOSDevice = record
  private
    class function LockDevice(const ADevice: AVCaptureDevice): Boolean; static;
    class procedure OpenNSURL(const AURL: NSURL; const ACompletion: TOpenURLCompletionMethod); static;
  public
    class function CanOpenURL(const AURL: string): Boolean; static;
    class function EnableTorch(const AEnable: Boolean): Boolean; static;
    class function GetCurrentLocaleInfo: TLocaleInfo; static;
    class function GetDeviceModel: string; static;
    class function GetDeviceName: string; static;
    class function GetPackageID: string; static;
    class function GetPackageName: string; static;
    class function GetPackageVersion: string; static;
    class function GetPackageDisplayVersion: string; static;
    class function GetUniqueDeviceID: string; static;
    class function IsLocationServiceEnabled: Boolean; static;
    class function IsScreenLocked: Boolean; static;
    class function IsTablet: Boolean; static;
    class function IsTouchDevice: Boolean; static;
    class procedure OpenAppSettings(const ACompletion: TOpenURLCompletionMethod); static;
    class procedure OpenURL(const AURL: string; const ACompletion: TOpenURLCompletionMethod); static;
    class procedure SetPreventScreenLock(const AValue: Boolean); static;
  end;

implementation

uses
  // RTL
  System.SysUtils,
  // macOS
  Macapi.Helpers,
  // iOS
  iOSapi.Helpers, iOSapi.CoreLocation,
  {$IF CompilerVersion > 36} iOSapi.UIKit, {$ENDIF}
  // Posix
  Posix.SysUtsname,
  // DW
  {$IF CompilerVersion < 37} DW.iOSapi.UIKit, {$ENDIF}
  DW.Macapi.Helpers, DW.iOSapi.Foundation;

function SharedApplication: UIApplication;
begin
  Result := TUIApplication.OCClass.sharedApplication;
end;

{ TPlatformOSDevice }

{$IF CompilerVersion < 37}
class function TPlatformOSDevice.LockDevice(const ADevice: AVCaptureDevice): Boolean;
begin
  Result := ADevice.lockForConfiguration;
end;

{$ELSE}
class function TPlatformOSDevice.LockDevice(const ADevice: AVCaptureDevice): Boolean;
var
  LError: Pointer;
begin
  LError := nil;
  Result := ADevice.lockForConfiguration(@LError) and (LError = nil);
end;
{$ENDIF}

class function TPlatformOSDevice.CanOpenURL(const AURL: string): Boolean;
begin
  Result := SharedApplication.canOpenURL(TNSURL.Wrap(TNSURL.OCClass.URLWithString(StrToNSStr(AURL))));
end;

class function TPlatformOSDevice.EnableTorch(const AEnable: Boolean): Boolean;
var
  LDevice: AVCaptureDevice;
  LMode: AVCaptureTorchMode;
begin
  Result := False;
  {$IF CompilerVersion < 37}
  LDevice := TAVCaptureDevice.Wrap(TAVCaptureDevice.OCClass.defaultDeviceWithMediaType(AVMediaTypeVideo));
  {$ELSE}
  LDevice := TAVCaptureDevice.OCClass.defaultDeviceWithMediaType(AVMediaTypeVideo);
  {$ENDIF}
  if (LDevice <> nil) and LDevice.hasTorch and LockDevice(LDevice) then
  try
    if AEnable then
      LMode := AVCaptureTorchModeOn
    else
      LMode := AVCaptureTorchModeOff;
    LDevice.setTorchMode(LMode);
    Result := LDevice.torchMode = LMode;
  finally
    LDevice.unlockForConfiguration;
  end;
end;

class function TPlatformOSDevice.GetCurrentLocaleInfo: TLocaleInfo;
var
  LLocale: NSLocale;
begin
  LLocale := TNSLocale.Wrap(TNSLocale.OCClass.currentLocale);
  Result.LanguageCode := NSStrToStr(LLocale.languageCode);
  Result.LanguageDisplayName := NSStrToStr(LLocale.localizedStringForLanguageCode(LLocale.languageCode));
  Result.CountryCode := NSStrToStr(LLocale.countryCode);
  Result.CountryDisplayName := NSStrToStr(LLocale.localizedStringForCountryCode(LLocale.countryCode));
  Result.CurrencySymbol := NSStrToStr(LLocale.currencySymbol);
end;

class function TPlatformOSDevice.GetDeviceModel: string;
var
  LUtsName: utsname;
begin
  Result := '';
  if uname(LUtsName) <> -1 then
    Result := string(UTF8String(LUtsName.machine));
end;

class function TPlatformOSDevice.GetDeviceName: string;
begin
  Result := NSStrToStr(TiOSHelper.CurrentDevice.name);
end;

class function TPlatformOSDevice.GetUniqueDeviceID: string;
begin
  Result := NSStrToStr(TiOSHelper.CurrentDevice.identifierForVendor.UUIDString);
end;

class function TPlatformOSDevice.IsLocationServiceEnabled: Boolean;
begin
  Result := TCLLocationManager.Create.locationServicesEnabled;
end;

class function TPlatformOSDevice.IsScreenLocked: Boolean;
begin
  Result := False; // To be implemented
end;

class function TPlatformOSDevice.IsTablet: Boolean;
begin
  Result := TiOSHelper.CurrentDevice.userInterfaceIdiom = UIUserInterfaceIdiomPad;
end;

class function TPlatformOSDevice.IsTouchDevice: Boolean;
begin
  Result := True;
end;

class procedure TPlatformOSDevice.OpenNSURL(const AURL: NSURL; const ACompletion: TOpenURLCompletionMethod);
begin
  SharedApplication.openURL(AURL, nil, ACompletion)
end;

class procedure TPlatformOSDevice.OpenAppSettings(const ACompletion: TOpenURLCompletionMethod);
begin
  OpenNSURL(TNSURL.Wrap(TNSURL.OCClass.URLWithString(UIApplicationOpenSettingsURLString)), ACompletion);
end;

class procedure TPlatformOSDevice.OpenURL(const AURL: string; const ACompletion: TOpenURLCompletionMethod);
begin
  OpenNSURL(TNSURL.Wrap(TNSURL.OCClass.URLWithString(StrToNSStr(AURL))), ACompletion);
end;

class procedure TPlatformOSDevice.SetPreventScreenLock(const AValue: Boolean);
begin
  TiOSHelper.SharedApplication.setIdleTimerDisabled(AValue);
end;

class function TPlatformOSDevice.GetPackageDisplayVersion: string;
begin
  Result := TMacHelperEx.GetBundleValue('CFBundleShortVersionString');
end;

class function TPlatformOSDevice.GetPackageID: string;
begin
  Result := TMacHelperEx.GetBundleValue('CFBundleIdentifier');
end;

class function TPlatformOSDevice.GetPackageName: string;
begin
  Result := TMacHelperEx.GetBundleValue('CFBundleName');
end;

class function TPlatformOSDevice.GetPackageVersion: string;
begin
  Result := TMacHelperEx.GetBundleValue('CFBundleVersion');
end;

end.
