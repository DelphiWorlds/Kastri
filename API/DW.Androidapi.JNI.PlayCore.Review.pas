unit DW.Androidapi.JNI.PlayCore.Review;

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
  // Android
  Androidapi.JNIBridge, Androidapi.JNI.App, Androidapi.JNI.GraphicsContentViewText, Androidapi.JNI.JavaTypes, Androidapi.JNI.Os,
  Androidapi.JNI.Util, Androidapi.JNI.PlayServices.Tasks;

type
  JReviewInfo = interface;
  JReviewManager = interface;
  JReviewManagerFactory = interface;

  JReviewInfoClass = interface(JParcelableClass)
    ['{8079D6F2-05E3-4B0E-8068-2D20C0BE8EBF}']
    {class} function _GetCREATOR: JParcelable_Creator; cdecl;
    {class} function init: JReviewInfo; cdecl;
    {class} property CREATOR: JParcelable_Creator read _GetCREATOR;
  end;

  [JavaSignature('com/google/android/play/core/review/ReviewInfo')]
  JReviewInfo = interface(JParcelable)
    ['{55A96D56-C473-45D6-A3D7-5072A27AA368}']
    function describeContents: Integer; cdecl;
    procedure writeToParcel(parcel: JParcel; i: Integer); cdecl;
  end;
  TJReviewInfo = class(TJavaGenericImport<JReviewInfoClass, JReviewInfo>) end;

  JReviewManagerClass = interface(IJavaClass)
    ['{D2A03EA0-F2F2-43DA-9F36-8B726BCFF72D}']
  end;

  [JavaSignature('com/google/android/play/core/review/ReviewManager')]
  JReviewManager = interface(IJavaInstance)
    ['{8E95BFB1-8A6A-47F4-B791-8C3C35606103}']
    function launchReviewFlow(activity: JActivity; reviewInfo: JReviewInfo): JTask; cdecl;
    function requestReviewFlow: JTask; cdecl;
  end;
  TJReviewManager = class(TJavaGenericImport<JReviewManagerClass, JReviewManager>) end;

  JReviewManagerFactoryClass = interface(IJavaClass)
    ['{E0CB4900-E18F-444F-8F6F-ACF3299FEA25}']
    {class} function create(context: JContext): JReviewManager; cdecl;
  end;

  [JavaSignature('com/google/android/play/core/review/ReviewManagerFactory')]
  JReviewManagerFactory = interface(IJavaInstance)
    ['{E4CA1B8A-06C2-46A2-953A-C531CE9F04CD}']
  end;
  TJReviewManagerFactory = class(TJavaGenericImport<JReviewManagerFactoryClass, JReviewManagerFactory>) end;

implementation

end.
