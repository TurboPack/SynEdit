{-------------------------------------------------------------------------------
TurboPack SynEdit - FMX Edition
-------------------------------------------------------------------------------}

unit FMX.SynEditReg;

{$I SynEdit.inc}

interface

procedure Register;

implementation

uses
  System.Actions,
  System.Classes,
  // SynEdit components
  SynEditHighlighter,
  SynEditRegexSearch,
  SynEditSearch,
  SynEditStrConst,
  SynEditTypes,
  SynHighlighterADSP21xx,
  SynHighlighterAsm,
  SynHighlighterAsmX86_64,
  SynHighlighterAutoIt,
  SynHighlighterAWK,
  SynHighlighterBaan,
  SynHighlighterBat,
  SynHighlighterCAC,
  SynHighlighterCache,
  SynHighlighterCobol,
  SynHighlighterCPM,
  SynHighlighterCpp,
  SynHighlighterCS,
  SynHighlighterCss,
  SynHighlighterDelphi,
  SynHighlighterDfm,
  SynHighlighterDml,
  SynHighlighterDockerfile,
  SynHighlighterDOT,
  SynHighlighterDWS,
  SynHighlighterEiffel,
  SynHighlighterENV,
  SynHighlighterErlang,
  SynHighlighterFortran,
  SynHighlighterFoxpro,
  SynHighlighterGalaxy,
  SynHighlighterGeneral,
  SynHighlighterGo,
  SynHighlighterGWS,
  SynHighlighterHaskell,
  SynHighlighterHC11,
  SynHighlighterHCL,
  SynHighlighterHP48,
  SynHighlighterHtml,
  SynHighlighterIDL,
  SynHighlighterIni,
  SynHighlighterInno,
  SynHighlighterJava,
  SynHighlighterJScript,
  SynHighlighterJSON,
  SynHighlighterKix,
  SynHighlighterKotlin,
  SynHighlighterLDraw,
  SynHighlighterLLVM,
  SynHighlighterLua,
  SynHighlighterM3,
  SynHighlighterMakefile,
  SynHighlighterMarkdown,
  SynHighlighterMatlab,
  SynHighlighterModelica,
  SynHighlighterMsg,
  SynHighlighterMulti,
  SynHighlighterNSIS,
  SynHighlighterOmni,
  SynHighlighterPas,
  SynHighlighterPerl,
  SynHighlighterPHP,
  SynHighlighterPowerShell,
  SynHighlighterProgress,
  SynHighlighterPython,
  SynHighlighterRC,
  SynHighlighterRegistry,
  SynHighlighterRexx,
  SynHighlighterRuby,
  SynHighlighterRust,
  SynHighlighterSDD,
  SynHighlighterSml,
  SynHighlighterSQL,
  SynHighlighterST,
  SynHighlighterSwift,
  SynHighlighterTclTk,
  SynHighlighterTeX,
  SynHighlighterTOML,
  SynHighlighterTypeScript,
  SynHighlighterUNIXShellScript,
  SynHighlighterUnreal,
  SynHighlighterURI,
  SynHighlighterVB,
  SynHighlighterVBScript,
  SynHighlighterVrml97,
  SynHighlighterWebIDL,
  SynHighlighterWebStencils,
  SynHighlighterXML,
  SynHighlighterYAML,
  FMX.SynCompletionProposal,
  FMX.SynEdit,
  FMX.SynEditMiscClasses,
  FMX.SynEditPlugins,
  FMX.SynEditPrint,
  FMX.SynMacroRecorder,
  FMX.SynPopupMenu,
  FMX.SynSpellCheck;

procedure Register;
const
  cPrefix = ' FMX';
begin
// SynEdit main components
  RegisterComponents(SYNS_ComponentsPage + cPrefix, [TSynFMXEdit]);

  GroupDescendentsWith(TSynCustomHighlighter, TSynFMXEdit);
  GroupDescendentsWith(TSynEditSearchCustom, TSynFMXEdit);
  GroupDescendentsWith(TSynMultiSyn, TSynFMXEdit);
  GroupDescendentsWith(TSynFMXCompletionProposal, TSynFMXEdit);
  GroupDescendentsWith(TSynFMXEditPrint, TSynFMXEdit);

// SynEdit extra components
  RegisterComponents(SYNS_ComponentsPage + cPrefix, [TSynMultiSyn,
    TSynFMXCompletionProposal, TSynFMXMacroRecorder,
    TSynFMXEditPrint, TSynEditSearch, TSynEditRegexSearch]);
  RegisterComponents(SYNS_ComponentsPage + cPrefix, [TSynFMXPopupMenu]);
  RegisterComponents(SYNS_ComponentsPage + cPrefix, [TSynFMXSpellCheck]);

// SynEdit highlighters
  RegisterComponents(SYNS_HighlightersPage + cPrefix, [
    //classic
    TSynCppSyn, TSynEiffelSyn, TSynFortranSyn, TSynGeneralSyn, TSynJavaSyn,
    TSynM3Syn, TSynPasSyn, TSynDelphiSyn, TSynVBSyn, TSynCobolSyn, TSynCSSyn, TSynOmniSyn,
    TSynErlangSyn, TSynGoSyn, TSynKotlinSyn, TSynRustSyn, TSynSwiftSyn,
    // internet
    TSynCssSyn, TSynHTMLSyn, TSynJScriptSyn, TSynMarkdownSyn, TSynPHPSyn,
    TSynVBScriptSyn, TSynXMLSyn, TSynJSONSyn, TSynVrml97Syn, TSynTypeScriptSyn,
    TSynWebIDLSyn, TSynWebStencilsSyn,
    //interpreted
    TSynAWKSyn, TSynBATSyn,
    TSynDWSSyn,
    TSynKixSyn, TSynPerlSyn, TSynPythonSyn,
    TSynTclTkSyn, TSynGWScriptSyn, TSynRubySyn, TSynUNIXShellScriptSyn,
    TSynAutoItSyn, TSynLuaSyn, TSynMatlabSyn, TSynNSISSyn, TSynPowerShellSyn, TSynRexxSyn,
    //database
    TSynCACSyn, TSynCacheSyn, TSynFoxproSyn, TSynSQLSyn, TSynSDDSyn,
    //assembler
    TSynADSP21xxSyn, TSynAsmSyn, TSynAsmX86_64, TSynHC11Syn, TSynHP48Syn, TSynSTSyn,
    TSynLLVMIRSyn,
    //data modeling
    TSynDmlSyn, TSynModelicaSyn, TSynSMLSyn,
    //data
    TSynDfmSyn, TSynIniSyn, TSynInnoSyn, TSynDockerfileSyn, TSynENVSyn, TSynHCLSyn,
    TSynMakefileSyn, TSynRegistrySyn, TSynTOMLSyn,
    // other
    TSynBaanSyn, TSynGalaxySyn, TSynProgressSyn, TSynMsgSyn,
    TSynIdlSyn, TSynUnrealSyn, TSynCPMSyn, TSynTeXSyn, TSynYAMLSyn,
    TSynHaskellSyn, TSynLDRSyn, TSynURISyn, TSynDOTSyn, TSynRCSyn
  ]);

  // SynEdit Actions
  RegisterActions('Edit', [TSynFMXEditRedo], TSynFMXEditAction);
end;

end.
