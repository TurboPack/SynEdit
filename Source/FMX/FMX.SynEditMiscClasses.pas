{-------------------------------------------------------------------------------
TurboPack SynEdit - FMX Edition

The contents of this file are subject to the Mozilla Public License
Version 1.1 (the "License"); you may not use this file except in compliance
with the License. You may obtain a copy of the License at
http://www.mozilla.org/MPL/
-------------------------------------------------------------------------------}

unit FMX.SynEditMiscClasses;

{$I SynEdit.inc}

interface

uses
  System.Classes,
  System.Generics.Collections,
  System.Math,
  System.SysUtils,
  System.Types,
  System.UITypes,
  FMX.ActnList,
  FMX.Controls,
  FMX.Edit,
  FMX.Graphics,
  FMX.StdActns,
  FMX.Types,
  SynEditKeyCmds,
  SynEditKeyConstShared,
  SynEditSelections,
  SynEditTypes;

const
  { Cross-platform selection color defaults.
    TColors.SysHighlight/SysHighlightText are system colors (negative TColor
    values) that resolve via GetSysColor on Windows.  On non-Windows FMX
    targets TColorToAlphaColor returns TAlphaColors.Null for system colors.
    Use explicit TColor values (BGR format) that work on all platforms. }
  clDefaultSelectionBG = TColors.Dodgerblue;  // $FF901E in BGR
  clDefaultSelectionFG = TColors.White;       // $FFFFFF in BGR

type
  { Bookmark/mark for FMX SynEdit }
  TSynFMXEditMark = class
  private
    FLine: NativeInt;
    FChar: NativeInt;
    FBookmarkNum: Integer;
    FVisible: Boolean;
    function GetIsBookmark: Boolean;
  public
    constructor Create;
    property Line: NativeInt read FLine write FLine;
    property Char: NativeInt read FChar write FChar;
    property BookmarkNumber: Integer read FBookmarkNum write FBookmarkNum;
    property IsBookmark: Boolean read GetIsBookmark;
    property Visible: Boolean read FVisible write FVisible;
  end;

  { List of marks/bookmarks }
  TSynFMXEditMarkList = class(TObjectList<TSynFMXEditMark>)
  public
    function GetMarksForLine(ALine: Integer): TArray<TSynFMXEditMark>;
    procedure ClearLine(ALine: Integer);
  end;

  { Forward declarations }
  TSynFMXGutter = class;
  TSynFMXGutterBands = class;

  { Gutter band kind }
  TSynFMXGutterBandKind = (gbkCustom, gbkMarks, gbkLineNumbers, gbkFold, gbkMargin);

  { Gutter band background }
  TSynFMXGutterBandBackground = (gbbNone, gbbGutter, gbbEditor);

  { Gutter band paint event }
  TFMXGutterBandPaintEvent = procedure(Canvas: TCanvas; ClipR: TRectF;
    const FirstRow, LastRow: NativeInt; var DoDefaultPaint: Boolean) of object;

  { Gutter band click event }
  TFMXGutterBandClickEvent = procedure(Sender: TObject; Button: TMouseButton;
    X, Y: Single; Row, Line: NativeInt) of object;

  { Individual gutter band }
  TSynFMXGutterBand = class
  private
    FKind: TSynFMXGutterBandKind;
    FWidth: Single;
    FVisible: Boolean;
    FBackground: TSynFMXGutterBandBackground;
    FOnPaintLines: TFMXGutterBandPaintEvent;
    FOnClick: TFMXGutterBandClickEvent;
    FGutter: TSynFMXGutter;
    procedure SetVisible(Value: Boolean);
    procedure SetWidth(Value: Single);
    // Built-in paint methods (implementation uses FMX.SynEdit)
    procedure PaintLineNumbers(Canvas: TCanvas; const ClipR: TRectF;
      FirstRow, LastRow: NativeInt);
    procedure PaintMarks(Canvas: TCanvas; const ClipR: TRectF;
      FirstRow, LastRow: NativeInt);
    procedure PaintFoldShapes(Canvas: TCanvas; const ClipR: TRectF;
      FirstRow, LastRow: NativeInt);
    procedure PaintMarginLine(Canvas: TCanvas; const ClipR: TRectF;
      FirstRow, LastRow: NativeInt);
  public
    constructor Create(AGutter: TSynFMXGutter; AKind: TSynFMXGutterBandKind;
      AWidth: Single; AVisible: Boolean);
    function RealWidth: Single;
    function LeftX: Single;
    procedure PaintLines(Canvas: TCanvas; const ClipR: TRectF; FirstRow, LastRow: NativeInt);
    procedure DoClick(Button: TMouseButton; X, Y: Single; Row, Line: NativeInt);
    property Kind: TSynFMXGutterBandKind read FKind;
    property Width: Single read FWidth write SetWidth;
    property Visible: Boolean read FVisible write SetVisible;
    property Background: TSynFMXGutterBandBackground read FBackground
      write FBackground;
    property Gutter: TSynFMXGutter read FGutter;
    property OnPaintLines: TFMXGutterBandPaintEvent read FOnPaintLines
      write FOnPaintLines;
    property OnClick: TFMXGutterBandClickEvent read FOnClick write FOnClick;
  end;

  { Collection of gutter bands }
  TSynFMXGutterBands = class(TObjectList<TSynFMXGutterBand>)
  private
    FGutter: TSynFMXGutter;
  public
    constructor Create(AGutter: TSynFMXGutter);
    function Add(AKind: TSynFMXGutterBandKind; AWidth: Single;
      AVisible: Boolean): TSynFMXGutterBand;
    function BandByKind(AKind: TSynFMXGutterBandKind): TSynFMXGutterBand;
  end;

  { Top-level gutter }
  TSynFMXGutter = class(TPersistent)
  private
    FBands: TSynFMXGutterBands;
    FColor: TColor;
    FVisible: Boolean;
    FOnChange: TNotifyEvent;
    FOwner: TObject; // TCustomFMXSynEdit (avoids circular ref in interface)
    procedure SetColor(Value: TColor);
    procedure SetVisible(Value: Boolean);
  public
    constructor Create(AOwner: TObject);
    destructor Destroy; override;
    function RealGutterWidth: Single;
    function BandAtX(X: Single): TSynFMXGutterBand;
    procedure Changed;
    property Bands: TSynFMXGutterBands read FBands;
    property Owner: TObject read FOwner;
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
  published
    property Color: TColor read FColor write SetColor default TColors.Whitesmoke;
    property Visible: Boolean read FVisible write SetVisible default True;
  end;

  { Selected text color — shared class from SynEditTypes.pas }
  TSynSelectedColor = SynEditTypes.TSynSelectedColor;

  { TSynEditSearchCustom is now in the shared SynEditTypes.pas unit }

  { FMX multi-selection support — thin subclass of shared TSynSelectionsBase }
  TSynFMXSelections = class(TSynSelectionsBase)
  protected
    procedure CaretsChanged; override;
    procedure DoInvalidateSelection(const Sel: TSynSelection); override;
    procedure DoRestoreSelection(const Sel: TSynSelection;
      EnsureVisible: Boolean); override;
    function GetLineText(ALine: NativeInt): string; override;
    function GetWordWrap: Boolean; override;
    function GetScrollPastEOL: Boolean; override;
    function GetRowLength(ARow: NativeInt): NativeInt; override;
    function BufferToDisplayPos(const P: TBufferCoord): TDisplayCoord; override;
    function DisplayToBufferPos(const P: TDisplayCoord): TBufferCoord; override;
    function SelectionToDisplayRow(var Sel: TSynSelection): NativeInt; override;
  public
    constructor Create(Owner: TObject);
  end;

  TSynFMXEditAction = class(TAction)
  strict private
    FControl: TCustomEdit;
    procedure SetControl(AValue: TCustomEdit);
  strict protected
    function GetControl(ATarget: TObject): TCustomEdit; virtual;
    procedure Notification(AComponent: TComponent; AOperation: TOperation); override;
  public
    destructor Destroy; override;
    function HandlesTarget(ATarget: TObject): Boolean; override;
    procedure UpdateTarget(ATarget: TObject); override;
    property Control: TCustomEdit read FControl write SetControl;
  end;

  TSynFMXEditUndo = class(TSynFMXEditAction)
  public
    procedure ExecuteTarget(ATarget: TObject); override;
    procedure UpdateTarget(ATarget: TObject); override;
  end;

  TSynFMXEditCut = class(TSynFMXEditAction)
  public
    procedure ExecuteTarget(ATarget: TObject); override;
  end;

  TSynFMXEditCopy = class(TSynFMXEditAction)
  public
    procedure ExecuteTarget(ATarget: TObject); override;
  end;

  TSynFMXEditPaste = class(TSynFMXEditAction)
  strict private
    function ClipboardHasText: Boolean;
  public
    procedure UpdateTarget(ATarget: TObject); override;
    procedure ExecuteTarget(ATarget: TObject); override;
  end;

  TSynFMXEditDelete = class(TSynFMXEditAction)
  public
    procedure ExecuteTarget(ATarget: TObject); override;
    procedure UpdateTarget(ATarget: TObject); override;
  end;

  TSynFMXEditRedo = class(TSynFMXEditAction)
  end;

  TSynFMXEditSelectAll = class(TSynFMXEditAction)
  public
    procedure ExecuteTarget(ATarget: TObject); override;
    procedure UpdateTarget(ATarget: TObject); override;
  end;

function ShortCut(AKey: Word; AShift: TShiftState): TShortCut;

implementation

uses
  System.Rtti,
  System.UIConsts,
  FMX.Platform,
  FMX.SynEdit,
  FMX.SynEditRenderer,
  SynEditCodeFolding,
  SynFunc;

function HiByte(AValue: Word): Byte;
begin
  Result := ToUInt8(AValue shr 8);
end;

function ShortCut(AKey: Word; AShift: TShiftState): TShortCut;
begin
  Result := 0;
  if HiByte(AKey) <> 0 then
    Exit;
  Result := AKey;
  if ssShift in AShift then
    Inc(Result, scShift);
  if ssCtrl in AShift then
    Inc(Result, scCtrl);
  if ssAlt in AShift then
    Inc(Result, scAlt);
end;

{ TSynFMXEditMark }

constructor TSynFMXEditMark.Create;
begin
  inherited;
  FBookmarkNum := -1;
  FVisible := True;
end;

function TSynFMXEditMark.GetIsBookmark: Boolean;
begin
  Result := FBookmarkNum >= 0;
end;

{ TSynFMXEditMarkList }

function TSynFMXEditMarkList.GetMarksForLine(ALine: Integer): TArray<TSynFMXEditMark>;
var
  I, Count: NativeInt;
begin
  Count := 0;
  SetLength(Result, Self.Count);
  for I := 0 to Self.Count - 1 do
    if Items[I].Line = ALine then
    begin
      Result[Count] := Items[I];
      Inc(Count);
    end;
  SetLength(Result, Count);
end;

procedure TSynFMXEditMarkList.ClearLine(ALine: Integer);
var
  I: NativeInt;
begin
  for I := Count - 1 downto 0 do
    if (Items[I].Line = ALine) and not Items[I].IsBookmark then
      Delete(I);
end;

{ TSynFMXGutterBand }

constructor TSynFMXGutterBand.Create(AGutter: TSynFMXGutter;
  AKind: TSynFMXGutterBandKind; AWidth: Single; AVisible: Boolean);
begin
  inherited Create;
  FGutter := AGutter;
  FKind := AKind;
  FWidth := AWidth;
  FVisible := AVisible;
  FBackground := gbbGutter;
end;

procedure TSynFMXGutterBand.SetVisible(Value: Boolean);
begin
  if FVisible <> Value then
  begin
    FVisible := Value;
    FGutter.Changed;
  end;
end;

procedure TSynFMXGutterBand.SetWidth(Value: Single);
begin
  if FWidth <> Value then
  begin
    FWidth := Value;
    FGutter.Changed;
  end;
end;

function TSynFMXGutterBand.RealWidth: Single;
var
  Editor: TCustomSynFMXEdit;
  DigitCount, LC: NativeInt;
begin
  if not FVisible then
    Exit(0);

  Editor := TCustomSynFMXEdit(FGutter.Owner);

  case FKind of
    gbkLineNumbers:
    begin
      LC := Max(Editor.Lines.CountNative, 1);
      DigitCount := Max(2, Length(IntToStr(LC)));
      Result := Round((DigitCount + 1) * Editor.CharWidth) + 4;
    end;
    gbkMarks:
      Result := Round(Editor.LineHeight);
    gbkFold:
    begin
      if Editor.UseCodeFolding then
        Result := Editor.CodeFolding.GutterShapeSize + 8
      else
        Result := 0;
    end;
  else
    Result := FWidth;
  end;
end;

function TSynFMXGutterBand.LeftX: Single;
var
  I: NativeInt;
  Band: TSynFMXGutterBand;
begin
  Result := 0;
  for I := 0 to FGutter.Bands.Count - 1 do
  begin
    Band := FGutter.Bands[I];
    if Band = Self then
      Break;
    Result := Result + Band.RealWidth;
  end;
end;

procedure TSynFMXGutterBand.PaintLines(Canvas: TCanvas; const ClipR: TRectF;
  FirstRow, LastRow: NativeInt);
var
  DoDefault: Boolean;
begin
  DoDefault := True;
  if Assigned(FOnPaintLines) then
    FOnPaintLines(Canvas, ClipR, FirstRow, LastRow, DoDefault);

  if DoDefault then
    case FKind of
      gbkLineNumbers: PaintLineNumbers(Canvas, ClipR, FirstRow, LastRow);
      gbkMarks: PaintMarks(Canvas, ClipR, FirstRow, LastRow);
      gbkFold: PaintFoldShapes(Canvas, ClipR, FirstRow, LastRow);
      gbkMargin: PaintMarginLine(Canvas, ClipR, FirstRow, LastRow);
    end;
end;

procedure TSynFMXGutterBand.DoClick(Button: TMouseButton; X, Y: Single; Row, Line: NativeInt);
var
  Editor: TCustomSynFMXEdit;
  Index: TSynNativeInt;
  I, BmkX, BmkY: NativeInt;
begin
  if Assigned(FOnClick) then
    FOnClick(Self, Button, X, Y, Row, Line);

  Editor := TCustomSynFMXEdit(FGutter.Owner);

  if FKind = gbkMarks then
  begin
    // Click on marks band clears bookmark on that line
    for I := 0 to 9 do
      if Editor.IsBookmarkSet(I) then
      begin
        Editor.GetBookmark(I, BmkX, BmkY);
        if BmkY = Line then
        begin
          Editor.ClearBookmark(I);
          Break;
        end;
      end;
  end
  else if FKind = gbkFold then
  begin
    if Editor.UseCodeFolding and
      Editor.AllFoldRanges.FoldStartAtLine(Line, Index) then
    begin
      if Editor.AllFoldRanges.Ranges[Index].Collapsed then
        Editor.Uncollapse(Index)
      else
        Editor.Collapse(Index);
    end;
  end;
end;

procedure TSynFMXGutterBand.PaintLineNumbers(Canvas: TCanvas;
  const ClipR: TRectF; FirstRow, LastRow: NativeInt);
var
  Editor: TCustomSynFMXEdit;
  Renderer: TSynFMXRenderer;
  Row, Line: NativeInt;
  Y: Single;
  R: TRectF;
  NumStr: string;
begin
  Editor := TCustomSynFMXEdit(FGutter.Owner);
  Renderer := TSynFMXRenderer(Editor.Renderer);

  for Row := FirstRow to LastRow do
  begin
    Line := Editor.RowToLine(Row);
    if Line > Editor.Lines.CountNative then Break;
    Y := (Row - Editor.TopLine) * Editor.LineHeight;
    // In word wrap mode, only show number on first display row of each line
    if Editor.WordWrap then
    begin
      if Editor.LineToRow(Line) <> Row then
        Continue;
    end;
    NumStr := IntToStr(Line);
    R := RectF(ClipR.Left + 2, Y, ClipR.Right - 4, Y + Editor.LineHeight);
    Renderer.PaintLineNumber(Canvas, R, NumStr, TAlphaColors.Gray);
  end;
end;

procedure TSynFMXGutterBand.PaintMarks(Canvas: TCanvas;
  const ClipR: TRectF; FirstRow, LastRow: NativeInt);
var
  Editor: TCustomSynFMXEdit;
  Renderer: TSynFMXRenderer;
  Row, Line, I: NativeInt;
  Y, CX, CY, Radius: Single;
  Mark: TSynFMXEditMark;
begin
  Editor := TCustomSynFMXEdit(FGutter.Owner);
  Renderer := TSynFMXRenderer(Editor.Renderer);

  if (Editor.Marks = nil) or (Editor.Marks.Count = 0) then
    Exit;

  for Row := FirstRow to LastRow do
  begin
    Line := Editor.RowToLine(Row);
    if Line > Editor.Lines.CountNative then Break;
    Y := (Row - Editor.TopLine) * Editor.LineHeight;

    for I := 0 to Editor.Marks.Count - 1 do
    begin
      Mark := Editor.Marks[I];
      if Mark.Visible and Mark.IsBookmark and (Mark.Line = Line) then
      begin
        CX := ClipR.Left + Editor.CharWidth;
        CY := Y + Editor.LineHeight / 2;
        Radius := Editor.LineHeight / 2 - 1;
        Canvas.Fill.Color := TAlphaColors.Dodgerblue;
        Canvas.FillEllipse(
          RectF(CX - Radius, CY - Radius, CX + Radius, CY + Radius), 1.0);
        Renderer.PaintToken(Canvas,
          CX - Editor.CharWidth / 2, Y,
          IntToStr(Mark.BookmarkNumber),
          TAlphaColors.White, TAlphaColors.Null, [fsBold]);
        Break; // one indicator per line
      end;
    end;
  end;
end;

procedure TSynFMXGutterBand.PaintFoldShapes(Canvas: TCanvas;
  const ClipR: TRectF; FirstRow, LastRow: NativeInt);
var
  Editor: TCustomSynFMXEdit;
  Renderer: TSynFMXRenderer;
  Row, Line: NativeInt;
  Index: TSynNativeInt;
  Y, X, ShapeSize, Margin: Single;
  rcFold: TRectF;
  FoldRange: TSynFoldRange;
  LinesColor: TAlphaColor;
begin
  Editor := TCustomSynFMXEdit(FGutter.Owner);
  if not Editor.UseCodeFolding then Exit;
  Renderer := TSynFMXRenderer(Editor.Renderer);
  ShapeSize := Editor.CodeFolding.GutterShapeSize;
  Margin := 2;
  LinesColor := TColorToAlphaColor(Editor.CodeFolding.FolderBarLinesColor);

  for Row := FirstRow to LastRow do
  begin
    Line := Editor.RowToLine(Row);
    if Line > Editor.Lines.CountNative then Break;

    Y := (Row - Editor.TopLine) * Editor.LineHeight;
    rcFold := RectF(
      ClipR.Left + (ClipR.Width - ShapeSize) / 2,
      Y + (Editor.LineHeight - ShapeSize) / 2,
      ClipR.Left + (ClipR.Width - ShapeSize) / 2 + ShapeSize,
      Y + (Editor.LineHeight + ShapeSize) / 2);

    if Editor.AllFoldRanges.FoldStartAtLine(Line, Index) then
    begin
      FoldRange := Editor.AllFoldRanges.Ranges[Index];

      Canvas.Stroke.Color := LinesColor;
      Canvas.Stroke.Thickness := 1;
      Canvas.DrawRect(rcFold, 0, 0, AllCorners, 1.0);

      X := rcFold.Left + ShapeSize / 2;
      Renderer.DrawLine(Canvas,
        rcFold.Left + Margin, rcFold.Top + ShapeSize / 2,
        rcFold.Right - Margin, rcFold.Top + ShapeSize / 2,
        LinesColor);

      if FoldRange.Collapsed then
      begin
        Renderer.DrawLine(Canvas,
          X, rcFold.Top + Margin,
          X, rcFold.Bottom - Margin,
          LinesColor);
      end
      else
      begin
        Renderer.DrawLine(Canvas,
          X, rcFold.Bottom,
          X, Y + Editor.LineHeight,
          LinesColor);
      end;
    end
    else
    begin
      X := rcFold.Left + ShapeSize / 2;

      if Editor.AllFoldRanges.FoldEndAtLine(Line, Index) then
      begin
        Renderer.DrawLine(Canvas,
          X, Y,
          X, Y + Editor.LineHeight / 2,
          LinesColor);
        Renderer.DrawLine(Canvas,
          X, Y + Editor.LineHeight / 2,
          rcFold.Right, Y + Editor.LineHeight / 2,
          LinesColor);
      end;

      if Editor.AllFoldRanges.FoldAroundLine(Line, Index) then
      begin
        Renderer.DrawLine(Canvas,
          X, Y,
          X, Y + Editor.LineHeight,
          LinesColor);
      end;
    end;
  end;
end;

procedure TSynFMXGutterBand.PaintMarginLine(Canvas: TCanvas;
  const ClipR: TRectF; FirstRow, LastRow: NativeInt);
var
  Renderer: TSynFMXRenderer;
begin
  Renderer := TSynFMXRenderer(
    TCustomSynFMXEdit(FGutter.Owner).Renderer);
  Renderer.DrawLine(Canvas,
    ClipR.Right - 1, ClipR.Top,
    ClipR.Right - 1, ClipR.Bottom,
    TAlphaColors.Lightgray);
end;

{ TSynFMXGutterBands }

constructor TSynFMXGutterBands.Create(AGutter: TSynFMXGutter);
begin
  inherited Create(True); // owns objects
  FGutter := AGutter;
end;

function TSynFMXGutterBands.Add(AKind: TSynFMXGutterBandKind; AWidth: Single;
  AVisible: Boolean): TSynFMXGutterBand;
begin
  Result := TSynFMXGutterBand.Create(FGutter, AKind, AWidth, AVisible);
  inherited Add(Result);
end;

function TSynFMXGutterBands.BandByKind(
  AKind: TSynFMXGutterBandKind): TSynFMXGutterBand;
var
  I: NativeInt;
begin
  for I := 0 to Count - 1 do
    if Items[I].Kind = AKind then
      Exit(Items[I]);
  Result := nil;
end;

{ TSynFMXGutter }

constructor TSynFMXGutter.Create(AOwner: TObject);
begin
  inherited Create;
  FOwner := AOwner;
  FColor := TColors.Whitesmoke;
  FVisible := True;
  FBands := TSynFMXGutterBands.Create(Self);
  // Default bands matching original hardcoded layout
  FBands.Add(gbkLineNumbers, 0, True);
  FBands.Add(gbkMarks, 0, True);
  FBands.Add(gbkFold, 0, False); // hidden until UseCodeFolding enabled
  FBands.Add(gbkMargin, 3, True).Background := gbbNone;
end;

destructor TSynFMXGutter.Destroy;
begin
  FBands.Free;
  inherited;
end;

function TSynFMXGutter.RealGutterWidth: Single;
var
  I: NativeInt;
begin
  if not FVisible then
    Exit(0);
  Result := 0;
  for I := 0 to FBands.Count - 1 do
    Result := Result + FBands[I].RealWidth;
end;

function TSynFMXGutter.BandAtX(X: Single): TSynFMXGutterBand;
var
  I: NativeInt;
  Left: Single;
  W: Single;
begin
  Left := 0;
  for I := 0 to FBands.Count - 1 do
  begin
    W := FBands[I].RealWidth;
    if (X >= Left) and (X < Left + W) then
      Exit(FBands[I]);
    Left := Left + W;
  end;
  Result := nil;
end;

procedure TSynFMXGutter.Changed;
begin
  if Assigned(FOnChange) then
    FOnChange(Self);
end;

procedure TSynFMXGutter.SetColor(Value: TColor);
begin
  if FColor <> Value then
  begin
    FColor := Value;
    Changed;
  end;
end;

procedure TSynFMXGutter.SetVisible(Value: Boolean);
begin
  if FVisible <> Value then
  begin
    FVisible := Value;
    Changed;
  end;
end;

{ TSynSelectedColor — now in SynEditTypes.pas }

{ TSynFMXSelections }

constructor TSynFMXSelections.Create(Owner: TObject);
begin
  inherited Create(Owner);
end;

procedure TSynFMXSelections.CaretsChanged;
begin
  TCustomSynFMXEdit(FOwner).Repaint;
end;

procedure TSynFMXSelections.DoInvalidateSelection(const Sel: TSynSelection);
begin
  TCustomSynFMXEdit(FOwner).Repaint;
end;

procedure TSynFMXSelections.DoRestoreSelection(const Sel: TSynSelection;
  EnsureVisible: Boolean);
begin
  TCustomSynFMXEdit(FOwner).SetCaretAndSelection(
    Sel.Caret, Sel.Start, Sel.Stop);
end;

function TSynFMXSelections.GetLineText(ALine: NativeInt): string;
begin
  Result := TCustomSynFMXEdit(FOwner).Lines[ALine - 1];
end;

function TSynFMXSelections.GetWordWrap: Boolean;
begin
  Result := TCustomSynFMXEdit(FOwner).WordWrap;
end;

function TSynFMXSelections.GetScrollPastEOL: Boolean;
begin
  Result := eoScrollPastEol in TCustomSynFMXEdit(FOwner).ScrollOptions;
end;

function TSynFMXSelections.GetRowLength(ARow: NativeInt): NativeInt;
begin
  Result := TCustomSynFMXEdit(FOwner).GetRowLength(ARow);
end;

function TSynFMXSelections.BufferToDisplayPos(
  const P: TBufferCoord): TDisplayCoord;
begin
  Result := TCustomSynFMXEdit(FOwner).BufferToDisplayPos(P);
end;

function TSynFMXSelections.DisplayToBufferPos(
  const P: TDisplayCoord): TBufferCoord;
begin
  Result := TCustomSynFMXEdit(FOwner).DisplayToBufferPos(P);
end;

function TSynFMXSelections.SelectionToDisplayRow(var Sel: TSynSelection): NativeInt;
begin
  Result := BufferToDisplayPos(Sel.Caret).Row;
end;

{ TSynFMXEditAction }

destructor TSynFMXEditAction.Destroy;
begin
  if Assigned(FControl) then
    FControl.RemoveFreeNotification(Self);
  inherited Destroy;
end;

function TSynFMXEditAction.GetControl(ATarget: TObject): TCustomEdit;
begin
  Result := Target as TCustomEdit;
end;

function TSynFMXEditAction.HandlesTarget(ATarget: TObject): Boolean;
begin
  Result := (Assigned(Control) and (Target = Control) or
    (Control = nil) and (Target is TCustomEdit)) and TCustomEdit(Target).IsFocused;
end;

procedure TSynFMXEditAction.Notification(AComponent: TComponent; AOperation: TOperation);
begin
  inherited Notification(AComponent, AOperation);
  if (AOperation = opRemove) and (AComponent = Control) then
    Control := nil;
end;

procedure TSynFMXEditAction.SetControl(AValue: TCustomEdit);
begin
  if AValue <> FControl then
  begin
    FControl := AValue;
    if Assigned(AValue) then
      AValue.FreeNotification(Self);
  end;
end;

procedure TSynFMXEditAction.UpdateTarget(ATarget: TObject);
begin
  if Self is TSynFMXEditCut then
    Enabled := (GetControl(ATarget).SelLength > 0) and not GetControl(ATarget).ReadOnly
  else if (Self is TSynFMXEditCopy) then
    Enabled := (GetControl(ATarget).SelLength > 0);
end;

{ TSynFMXEditUndo }

procedure TSynFMXEditUndo.ExecuteTarget(ATarget: TObject);
begin
  GetControl(Target).Undo;
end;

procedure TSynFMXEditUndo.UpdateTarget(ATarget: TObject);
begin
  Enabled := not GetControl(ATarget).ReadOnly;
end;

{ TSynFMXEditCut }

procedure TSynFMXEditCut.ExecuteTarget(ATarget: TObject);
begin
  GetControl(ATarget).CutToClipboard;
end;

{ TSynFMXEditCopy }

procedure TSynFMXEditCopy.ExecuteTarget(ATarget: TObject);
begin
  GetControl(ATarget).CopyToClipboard;
end;

{ TSynFMXEditPaste }

function TSynFMXEditPaste.ClipboardHasText: Boolean;
var
  lClipboardService: IFMXClipboardService;
  lText: string;
  lValue: TValue;
begin
  Result := False;

  if TPlatformServices.Current.SupportsPlatformService(
       IFMXClipboardService, lClipboardService) then
  begin
    lValue := lClipboardService.GetClipboard;
    Result := lValue.TryAsType(lText);
  end;
end;

procedure TSynFMXEditPaste.ExecuteTarget(ATarget: TObject);
begin
  GetControl(ATarget).PasteFromClipboard;
end;

procedure TSynFMXEditPaste.UpdateTarget(ATarget: TObject);
begin
  Enabled := ClipboardHasText and not GetControl(ATarget).ReadOnly;
end;

{ TSynFMXEditDelete }

procedure TSynFMXEditDelete.ExecuteTarget(ATarget: TObject);
begin
  GetControl(Target).SelText := string.Empty;
end;

procedure TSynFMXEditDelete.UpdateTarget(ATarget: TObject);
begin
  Enabled := (GetControl(Target).SelLength > 0) and not GetControl(Target).ReadOnly;
end;

{ TSynFMXEditSelectAll }

procedure TSynFMXEditSelectAll.ExecuteTarget(ATarget: TObject);
begin
  GetControl(ATarget).SelectAll;
end;

procedure TSynFMXEditSelectAll.UpdateTarget(ATarget: TObject);
begin
  Enabled := not GetControl(ATarget).Text.IsEmpty;
end;

end.
