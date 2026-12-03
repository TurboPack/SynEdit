{-------------------------------------------------------------------------------
TurboPack SynEdit - FMX Edition
-------------------------------------------------------------------------------}

unit FMX.SynEditReg;

{$I SynEdit.inc}

interface

procedure Register;

implementation

uses
  System.Classes,
  SynEditHighlighter,
  SynEditStrConst,
  FMX.SynEdit,
  FMX.SynCompletionProposal,
  FMX.SynEditMiscClasses,
  FMX.SynEditPrint,
  FMX.SynMacroRecorder,
  FMX.SynPopupMenu,
  FMX.SynSpellCheck;

procedure Register;
const
  cPage = 'SynEdit FMX';
begin
  RegisterComponents(cPage, [TFMXSynEdit,
    TSynFMXCompletionProposal, TSynFMXSpellCheck, TSynFMXEditPrint,
    TFMXSynMacroRecorder, TSynFMXPopupMenu]);
end;

end.
