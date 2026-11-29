{-------------------------------------------------------------------------------
The contents of this file are subject to the Mozilla Public License
Version 1.1 (the "License"); you may not use this file except in compliance
with the License. You may obtain a copy of the License at
http://www.mozilla.org/MPL/

Software distributed under the License is distributed on an "AS IS" basis,
WITHOUT WARRANTY OF ANY KIND, either express or implied. See the License for
the specific language governing rights and limitations under the License.

Description: Vcl.SynEdit functions
The initial author of this file is Kassebaum Development.
Copyright (c) 2026, all rights reserved.

Contributors to the SynEdit and mwEdit projects are listed in the
Contributors.txt file.

Alternatively, the contents of this file may be used under the terms of the
GNU General Public License Version 2 or later (the "GPL"), in which case
the provisions of the GPL are applicable instead of those above.
If you wish to allow use of your version of this file only under the terms
of the GPL and not to allow others to use your version of this file
under the MPL, indicate your decision by deleting the provisions above and
replace them with the notice and other provisions required by the GPL.
If you do not delete the provisions above, a recipient may use your version
of this file under either the MPL or the GPL.
-------------------------------------------------------------------------------}

unit Vcl.SynFunc;

interface

{$IF COMPILERVERSION < 36}
uses
  System.Classes, System.Types, Winapi.Windows, Vcl.Controls, Vcl.Forms,
  Vcl.Graphics, Vcl.Themes;

type
{$IFEND}

{$IF COMPILERVERSION < 34}TControlHelper = class helper for TControl
  strict private
    {$IF COMPILERVERSION < 33}function GetCurrentPPI: Integer;{$IFEND}
  public
    {$IF COMPILERVERSION < 34}function ClientToScreen(const ARect: TRect): TRect; overload;{$IFEND}
    {$IF COMPILERVERSION < 32}function FCurrentPPI: Integer;{$IFEND}
    {$IF COMPILERVERSION < 31}procedure ScaleForPPI(ANewPPI: Integer);{$IFEND}
    {$IF COMPILERVERSION < 33}property CurrentPPI: Integer read GetCurrentPPI;{$IFEND}
  end;{$IFEND}

{$IF COMPILERVERSION < 34}TScreenHelper = class helper for TScreen
  public
    function DefaultPixelsPerInch: Integer;
  end;{$IFEND}

{$IF COMPILERVERSION < 33}TCustomStyleServicesHelper = class helper for TCustomStyleServices
  public
    function DrawElement(ADC: HDC; ADetails: TThemedElementDetails; const AR: TRect; AClipRect: PRect = nil; ADPI: Integer = 0): Boolean; overload;
  end;{$IFEND}

{$IF COMPILERVERSION < 36}TFontHelper = class helper for TFont
  strict private
{$IF COMPILERVERSION < 36}function GetIsDPIRelated: Boolean;{$IFEND}
{$IF COMPILERVERSION < 36}function GetIsScreenFont: Boolean;{$IFEND}
{$IF COMPILERVERSION < 36}procedure SetIsDPIRelated(const AValue: Boolean);{$IFEND}
{$IF COMPILERVERSION < 36}procedure SetIsScreenFont(const AValue: Boolean);{$IFEND}
  public
{$IF COMPILERVERSION < 36}property IsDPIRelated: Boolean read GetIsDPIRelated write SetIsDPIRelated;{$IFEND}
{$IF COMPILERVERSION < 36}property IsScreenFont: Boolean read GetIsScreenFont write SetIsScreenFont;{$IFEND}
  end;{$IFEND}

{$IF COMPILERVERSION < 34}function StyleServices(AControl: TControl = nil): TCustomStyleServices;{$IFEND}

{$IF COMPILERVERSION < 33}function GetSystemMetricsForDpi(nIndex: Integer; dpi: UINT): Integer; stdcall;{$IFEND}

implementation

{$IF COMPILERVERSION < 34}function TControlHelper.ClientToScreen(const ARect: TRect): TRect;
var
  lOrigin: TPoint;
begin
  Result := ARect;
  lOrigin := ClientOrigin;
  OffsetRect(Result, lOrigin.X, lOrigin.Y);
end;{$IFEND}

{$IF COMPILERVERSION < 32}function TControlHelper.FCurrentPPI: Integer;
begin
  Result := Screen.PixelsPerInch;
end;{$IFEND}

{$IF COMPILERVERSION < 33}function TControlHelper.GetCurrentPPI: Integer;
begin
  Result := Screen.PixelsPerInch;
end;{$IFEND}

{$IF COMPILERVERSION < 31}procedure TControlHelper.ScaleForPPI(ANewPPI: Integer);
begin
end;{$IFEND}

{ TScreenHelper }

{$IF COMPILERVERSION < 34}function TScreenHelper.DefaultPixelsPerInch: Integer;
begin
  Result := Winapi.Windows.USER_DEFAULT_SCREEN_DPI;
end;{$IFEND}

{ TCustomStyleServicesHelper }

{$IF COMPILERVERSION < 33}function TCustomStyleServicesHelper.DrawElement(ADC: HDC; ADetails: TThemedElementDetails; const AR: TRect; AClipRect: PRect; ADPI: Integer): Boolean;
begin
  Result := DrawElement(ADC, ADetails, AR, AClipRect);
end;{$IFEND}

{ TFontHelper }

{$IF COMPILERVERSION < 36}function TFontHelper.GetIsDPIRelated: Boolean;
begin
  Result := False;
end;{$IFEND}

{$IF COMPILERVERSION < 36}function TFontHelper.GetIsScreenFont: Boolean;
begin
  Result := False;
end;{$IFEND}

{$IF COMPILERVERSION < 36}procedure TFontHelper.SetIsDPIRelated(const AValue: Boolean);
begin
end;{$IFEND}

{$IF COMPILERVERSION < 36}procedure TFontHelper.SetIsScreenFont(const AValue: Boolean);
begin
end;{$IFEND}

{$IF COMPILERVERSION < 34}function StyleServices(AControl: TControl): TCustomStyleServices;
begin
  Result := Vcl.Themes.StyleServices;
end;{$IFEND}

{$IF COMPILERVERSION < 33}
{$WARN SYMBOL_PLATFORM OFF}
function GetSystemMetricsForDpi(nIndex: Integer; dpi: UINT): Integer; stdcall; external 'user32.dll' name 'GetSystemMetricsForDpi' delayed;
{$WARN SYMBOL_PLATFORM ON}
{$IFEND}

end.
