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

unit Vcl.SynEditMiscProcs;

interface

uses
  SynFunc, Vcl.Graphics;

// In Windows Vista or later use the Consolas font
function DefaultFontName: string;

function GetCorrectFontWeight(Font: TFont): TSynNativeInt;

implementation

uses
  System.SysUtils, Winapi.D2D1, Winapi.Windows, Vcl.Forms, Vcl.SynDWrite;

function DefaultFontName: string;
begin
  if CheckWin32Version(6) then
  begin
    Result := 'Consolas';
    if Screen.Fonts.IndexOf(Result) >= 0 then
      Exit;
  end;

  Result := 'Lucida Console';
  if Screen.Fonts.IndexOf(Result) >= 0 then
    Exit;

  Result := 'Courier New';
  if Screen.Fonts.IndexOf(Result) < 0 then
    Result := 'Courier';
end;

function WeightEnumFontsProc(EnumLogFontExDV: PEnumLogFontExDV;
  EnumTextMetric: PEnumTextMetric;
  FontType: DWORD; LParam: LPARAM): Integer; stdcall;
begin;
  PInteger(LPARAM)^ :=  EnumLogFontExDV.elfEnumLogfontEx.elfLogFont.lfWeight;
  Result := 0;
end;

function GetCorrectFontWeight(Font: TFont): TSynNativeInt;
var
  DC: HDC;
  LogFont: TLogFont;
begin
  if TFontStyle.fsBold in Font.Style then
    Result := FW_BOLD
  else
  begin
    Result := FW_NORMAL;
    DC := GetDC(0);
    FillChar(LogFont, SizeOf(LogFont), 0);
    LogFont.lfCharSet := DEFAULT_CHARSET;
    StrPLCopy(LogFont.lfFaceName, Font.Name, Length(LogFont.lfFaceName) - 1);
    EnumFontFamiliesEx(DC, LogFont, @WeightEnumFontsProc, LPARAM(@Result), 0);
    ReleaseDC(0, DC);
  end;
end;

end.
