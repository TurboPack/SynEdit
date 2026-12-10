unit FMX.SynPopupMenu;

interface

uses
  System.Classes, FMX.Menus;

type
  TSynFMXDefaultPopupMenu = (dpmDisabled, dpmBefore, dpmAfter);

  TSynFMXMenuEntry = (meNone, meUndo, meRedo, meCut, meCopy, mePaste,
                meDelete, meSelectAll);


  TSynFMXPopupMenu = class(TPopupMenu)
  private
    FDefaultPopupMenu: TSynFMXDefaultPopupMenu;
    FDefaultItems: array[TSynFMXMenuEntry] of TMenuItem;
    FFilled: Boolean;
    procedure FillDefaultMenu;
    function GetDefaultItem(AEntry: TSynFMXMenuEntry): TMenuItem;
  protected
    procedure Loaded; override;
  public
    constructor Create(AOwner: TComponent); override;
    procedure Popup(X, Y: Single); override;
    property DefaultItems[AEntry: TSynFMXMenuEntry]: TMenuItem read GetDefaultItem;
  published
    property DefaultPopupMenu: TSynFMXDefaultPopupMenu read
      FDefaultPopupMenu write FDefaultPopupMenu default dpmBefore;
  end;

implementation

uses
  System.UITypes, FMX.ActnList, FMX.SynEdit, FMX.SynEditMiscClasses;

{ TSynFMXPopupMenu }

constructor TSynFMXPopupMenu.Create(AOwner: TComponent);
begin
  inherited;
  FDefaultPopupMenu := dpmBefore;
  if not (csLoading in ComponentState) then
    FillDefaultMenu;
end;

procedure TSynFMXPopupMenu.Loaded;
begin
  inherited;
  FillDefaultMenu;
end;

function TSynFMXPopupMenu.GetDefaultItem(AEntry: TSynFMXMenuEntry): TMenuItem;
begin
  Result := FDefaultItems[AEntry];
end;

procedure TSynFMXPopupMenu.FillDefaultMenu;
var
  i: Integer;

  procedure InsertItem(Item: TMenuItem);
  begin
    if FDefaultPopupMenu = dpmAfter then
      DoInsertObject(ItemsCount, Item)
    else
      DoInsertObject(i, Item);
    Inc(i);
  end;

  procedure AddSeparator;
  var
    Item: TMenuItem;
  begin
    Item := TMenuItem.Create(Self);
    Item.Text := '-';
    InsertItem(Item);
  end;

  procedure AddAction(ActionClass: TBasicActionClass; Entry: TSynFMXMenuEntry;
    const ACaption, AHint: string);
  var
    Action: TCustomAction;
    Item: TMenuItem;
  begin
    Action := TCustomAction(ActionClass.Create(Self));
    Action.Caption := ACaption;
    Action.Hint := AHint;
    Item := TMenuItem.Create(Self);
    Item.Action := Action;
    FDefaultItems[Entry] := Item;
    InsertItem(Item);
  end;

var
  FEmpty: Boolean;
begin
  if FFilled or (FDefaultPopupMenu = dpmDisabled) or (csDesigning in ComponentState) then
    Exit;
  FFilled := True;
  i := 0;
  FEmpty := ItemsCount = 0;
  if not FEmpty and (FDefaultPopupMenu = dpmAfter) then
    AddSeparator;
  AddAction(TSynFMXEditUndo, meUndo, '&Undo',
    'Undo|Reverts the last action');
  AddAction(TSynFMXEditRedo, meRedo, '&Redo',
    'Redo|Redo last action');
  AddSeparator;
  AddAction(TSynFMXEditCut, meCut, 'Cu&t',
    'Cut|Cuts the selection and puts it on the Clipboard');
  AddAction(TSynFMXEditCopy, meCopy, '&Copy',
    'Copy|Copies the selection and puts it on the Clipboard');
  AddAction(TSynFMXEditPaste, mePaste, '&Paste',
    'Paste|Inserts Clipboard contents');
  AddSeparator;
  AddAction(TSynFMXEditDelete, meDelete, '&Delete',
    'Delete|Erases the selection');
  AddAction(TSynFMXEditSelectAll, meSelectAll, 'Select &All',
    'Select All|Selects the entire document');
  if not FEmpty and (FDefaultPopupMenu = dpmBefore) then
    AddSeparator;
end;

procedure TSynFMXPopupMenu.Popup(X, Y: Single);
begin
  if PopupComponent is TCustomSynFMXEdit then
    FillDefaultMenu;
  inherited;
end;

end.

