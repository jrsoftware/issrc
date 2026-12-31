unit IDE.MainForm;

{
  Inno Setup
  Copyright (C) 1997-2026 Jordan Russell
  Portions by Martijn Laan
  For conditions of distribution and use, see LICENSE.TXT.

  Compiler form
}

{x$DEFINE STATICCOMPILER}
{ For debugging purposes, remove the 'x' to have it link the compiler code into
  this program and not depend on ISCmplr.dll. You will also need to add the
  ..\Components and Src folders to the Delphi Compiler Search path in the project
  options. Also see ISCC's STATICCOMPILER and Compiler.SetupCompiler's
  STATICPREPROC. }

{$IFDEF STATICCOMPILER}
{$R ..\Res\ISCmplr.images.res}
{$R ..\Res\ISCmplr.images.dark.res}
{$ENDIF}

interface

uses
  Windows, Messages, SysUtils, Classes, Contnrs, Graphics, Controls, Forms, Dialogs, CommDlg,
  Generics.Collections, UIStateForm, StdCtrls, ExtCtrls, Menus, Buttons, ComCtrls, CommCtrl,
  ScintInt, ScintEdit, IDE.ScintStylerInnoSetup, NewTabSet, ModernColors, IDE.IDEScintEdit,
  Shared.DebugStruct, Shared.CompilerInt.Struct, Shared.ConfigIniFile, NewUxTheme, ImageList, ImgList, ToolWin,
  IDE.HelperFunc, IDE.LocalizeFunc, IDE.Inspector, IDE.Navigator, IDE.Minimap, IDE.LiveScriptObjectFactory,
  VirtualImageList, BaseImageCollection, BitmapButton, NewStaticText;

const
  WM_StartCommandLineCompile = WM_USER + $1000;
  WM_StartCommandLineWizard = WM_USER + $1001;
  WM_StartNormally = WM_USER + $1002;

type
  PDebugEntryArray = ^TDebugEntryArray;
  TDebugEntryArray = array[0..0] of TDebugEntry;
  PVariableDebugEntryArray = ^TVariableDebugEntryArray;
  TVariableDebugEntryArray = array[0..0] of TVariableDebugEntry;
  TStepMode = (smRun, smStepInto, smStepOver, smStepOut, smRunToCursor);
  TDebugTarget = (dtSetup, dtUninstall);

const
  MRUListMaxCount = 10;

  { Status bar panel indexes }
  spCaretPos = 0;
  spModified = 1;
  spEditMode = 2;
  spFindRegEx = 3;
  spHiddenFilesCount = 4;
  spCompileIcon = 5;
  spCompileProgress = 6;
  spExtraStatus = 7;

  { Output tab set indexes }
  tiCompilerOutput = 0;
  tiDebugOutput = 1;
  tiDebugCallStack = 2;
  tiFindResults = 3;

type
  TStatusMessageKind = (smkStartEnd, smkNormal, smkWarning, smkError);

  TIncludedFile = class
    Filename: String;
    CompilerFileIndex: Integer;
    LastWriteTimeWhenAdded: TFileTime;
    HasLastWriteTimeWhenAdded: Boolean;
    LastWriteTimeWhenCompiled: TFileTime;
    HasLastWriteTimeWhenCompiled: Boolean;
    Memo: TIDEScintFileEdit; { nil if the amount of #include files (visible or hidden) is more than MaxMemos allows }
  end;

  TIncludedFiles = TObjectList<TIncludedFile>;

  TFindResult = class
    Filename: String;
    Line, LineStartPos: Integer;
    Range: TScintRange;
    StartIndex, EndIndex: Integer;
  end;

  TFindResults = TObjectList<TFindResult>;

  TMenuBitmaps = TDictionary<TMenuItem, HBITMAP>;
  TKeyMappedMenus = TDictionary<TShortCut, TToolButton>;

  TCallTipState = record
    StartCallTipWord: Integer;
    FunctionDefinition: AnsiString;
    BraceCount: Integer;
    LastPosCallTip: Integer;
    ClassOrRecordMember: Boolean;
    CurrentCallTipWord: TScintRawString;
    CurrentCallTip: Integer;
    MaxCallTips: Integer;
    ISPPExpressionContext: Boolean;
    CallInCommentOrString: Boolean;
  end;

  TUpdatePanelMessage = class
    Msg, ConfigIdent: String;
    ConfigValue: Integer;
    Color: TColor;
    HasLink: Boolean;
    constructor Create(const AMsg, AConfigIdent: String; const AConfigValue: Integer; const AColor: TColor; const AHasLink: Boolean);
  end;

  TUpdatePanelMessages = TObjectList<TUpdatePanelMessage>;

  TOptions = record
    ShowStartupForm: Boolean;
    UseWizard: Boolean;
    Autosave: Boolean;
    Autoreload: Boolean;
    MakeBackups: Boolean;
    FullPathInTitleBar: Boolean;
    UndoAfterSave: Boolean;
    UndoAfterReload: Boolean;
    PauseOnDebuggerExceptions: Boolean;
    RunAsDifferentUser: Boolean;
    AutoAutoComplete: Boolean;
    AutoCallTips: Boolean;
    UseSyntaxHighlighting: Boolean;
    ColorizeCompilerOutput: Boolean;
    UnderlineErrors: Boolean;
    HighlightWordAtCursorOccurrences: Boolean;
    HighlightSelTextOccurrences: Boolean;
    CursorPastEOL: Boolean;
    TabWidth: Integer;
    UseTabCharacter: Boolean;
    ShowWhiteSpace: Boolean;
    SmartHome: Boolean;
    UseFolding: Boolean;
    FindRegEx: Boolean;
    WordWrap: Boolean;
    AutoIndent: Boolean;
    IndentationGuides: Boolean;
    LowPriorityDuringCompile: Boolean;
    GutterLineNumbers: Boolean;
    KeyMappingType: TKeyMappingType;
    MemoKeyMappingType: TIDEScintKeyMappingType;
    ThemeType: TThemeType;
    Language: TIDELanguage;
    ShowPreprocessorOutput: Boolean;
    OpenIncludedFiles: Boolean;
    AutoHideNewIncludedFiles: Boolean;
    ShowCaretPosition: Boolean;
    InspectorShowAllKnownDirectives: Boolean;
    InspectorFollowCaret: Boolean;
    InspectorQuoteNewParameterValues: Boolean;
    InspectorQuoteNewDirectiveValues: Boolean;
    InspectorSortCodeDeclarations: Boolean;
    MinimapAlwaysShowSlider: Boolean;
    MinimapShowOnLeft: Boolean;
    NavigatorSortRoutines: Boolean;
  end;

  TMainForm = class(TUIStateForm)
    MainMenu1: TMainMenu;
    FMenu: TMenuItem;
    FNewMainFile: TMenuItem;
    FOpenMainFile: TMenuItem;
    FSave: TMenuItem;
    FSaveMainFileAs: TMenuItem;
    N1: TMenuItem;
    BCompile: TMenuItem;
    N2: TMenuItem;
    FExit: TMenuItem;
    EMenu: TMenuItem;
    EUndo: TMenuItem;
    N3: TMenuItem;
    ECut: TMenuItem;
    ECopy: TMenuItem;
    EPaste: TMenuItem;
    EDelete: TMenuItem;
    N4: TMenuItem;
    ESelectAll: TMenuItem;
    VMenu: TMenuItem;
    EFind: TMenuItem;
    EFindNext: TMenuItem;
    EReplace: TMenuItem;
    HMenu: TMenuItem;
    HDoc: TMenuItem;
    HAbout: TMenuItem;
    FRecent: TMenuItem;
    FClearRecent: TMenuItem;
    N6: TMenuItem;
    VCompilerOutput: TMenuItem;
    FindDialog: TFindDialog;
    ReplaceDialog: TReplaceDialog;
    StatusPanel: TPanel;
    CompilerOutputList: TListBox;
    StatusSplitPanel: TPanel;
    HWebsite: TMenuItem;
    VToolbar: TMenuItem;
    N7: TMenuItem;
    TOptions: TMenuItem;
    HFaq: TMenuItem;
    StatusBar: TStatusBar;
    BodyPanel: TPanel;
    VStatusBar: TMenuItem;
    ERedo: TMenuItem;
    RMenu: TMenuItem;
    RStepInto: TMenuItem;
    RStepOver: TMenuItem;
    N5: TMenuItem;
    RRun: TMenuItem;
    RRunToCursor: TMenuItem;
    N10: TMenuItem;
    REvaluate: TMenuItem;
    CheckIfTerminatedTimer: TTimer;
    RPause: TMenuItem;
    RParameters: TMenuItem;
    OutputListPopupMenu: TMenuItem;
    POutputListCopy: TMenuItem;
    HISPPSep: TMenuItem;
    N12: TMenuItem;
    BStopCompile: TMenuItem;
    HISPPDoc: TMenuItem;
    N13: TMenuItem;
    EGotoLine: TMenuItem;
    RTerminate: TMenuItem;
    BMenu: TMenuItem;
    BLowPriority: TMenuItem;
    BOutputDisabled: TMenuItem;
    BNoCompression: TMenuItem;
    BNoSigning: TMenuItem;
    BNoSignCheck: TMenuItem;
    HPurchase: TMenuItem;
    HRegister: TMenuItem;
    HUnregister: TMenuItem;
    HDonate: TMenuItem;
    N14: TMenuItem;
    N15: TMenuItem;
    RTargetSetup: TMenuItem;
    RTargetUninstall: TMenuItem;
    OutputTabSet: TNewTabSet;
    DebugOutputList: TListBox;
    VDebugOutput: TMenuItem;
    VHideStatusPanel: TMenuItem;
    N11: TMenuItem;
    TMenu: TMenuItem;
    TAddRemovePrograms: TMenuItem;
    RToggleBreakPoint: TMenuItem;
    RDeleteBreakPoints: TMenuItem;
    HWhatsNew: TMenuItem;
    TGenerateGUID: TMenuItem;
    TSignTools: TMenuItem;
    TRichEditor: TMenuItem;
    N16: TMenuItem;
    HExamples: TMenuItem;
    N17: TMenuItem;
    BOpenOutputFolder: TMenuItem;
    N8: TMenuItem;
    VInspector: TMenuItem;
    VNavigator: TMenuItem;
    VZoom: TMenuItem;
    VZoomIn: TMenuItem;
    VZoomOut: TMenuItem;
    N9: TMenuItem;
    VZoomReset: TMenuItem;
    N18: TMenuItem;
    N19: TMenuItem;
    FSaveEncoding: TMenuItem;
    FSaveEncodingAuto: TMenuItem;
    FSaveEncodingUTF8WithBOM: TMenuItem;
    ToolBar: TToolBar;
    BackNavButton: TToolButton;
    ForwardNavButton: TToolButton;
    ToolButton1: TToolButton;
    NewMainFileButton: TToolButton;
    OpenMainFileButton: TToolButton;
    SaveButton: TToolButton;
    ToolButton2: TToolButton;
    CompileButton: TToolButton;
    StopCompileButton: TToolButton;
    ToolButton3: TToolButton;
    RunButton: TToolButton;
    PauseButton: TToolButton;
    ToolButton4: TToolButton;
    TargetSetupButton: TToolButton;
    TargetUninstallButton: TToolButton;
    ToolButton5: TToolButton;
    HelpButton: TToolButton;
    Bevel1: TBevel;
    TerminateButton: TToolButton;
    ThemedToolbarVirtualImageList: TVirtualImageList;
    LightToolbarVirtualImageList: TVirtualImageList;
    POutputListSelectAll: TMenuItem;
    DebugCallStackList: TListBox;
    VDebugCallStack: TMenuItem;
    TMsgBoxDesigner: TMenuItem;
    TRegistryDesigner: TMenuItem;
    ToolBarPanel: TPanel;
    HMailingList: TMenuItem;
    MemosTabSet: TNewTabSet; { First tab is the main memo, last tab is the preprocessor output memo }
    FSaveAll: TMenuItem;
    RStepOut: TMenuItem;
    VNextTab: TMenuItem;
    VPreviousTab: TMenuItem;
    N20: TMenuItem;
    HShortcutsDoc: TMenuItem;
    HRegExDoc: TMenuItem;
    N21: TMenuItem;
    EFindPrevious: TMenuItem;
    FindResultsList: TListBox;
    VFindResults: TMenuItem;
    EFindInFiles: TMenuItem;
    FindInFilesDialog: TFindDialog;
    FPrint: TMenuItem;
    N22: TMenuItem;
    PrintDialog: TPrintDialog;
    FSaveEncodingUTF8WithoutBOM: TMenuItem;
    TFilesDesigner: TMenuItem;
    VCloseCurrentTab: TMenuItem;
    VReopenTab: TMenuItem;
    VReopenTabs: TMenuItem;
    MemosTabSetPopupMenu: TMenuItem;
    VCloseCurrentTab2: TMenuItem;
    VReopenTab2: TMenuItem;
    VReopenTabs2: TMenuItem;
    NavPopupMenu: TMenuItem;
    N23: TMenuItem;
    ThemedMarkersAndACVirtualImageList: TVirtualImageList;
    ESelectNextOccurrence: TMenuItem;
    ESelectAllOccurrences: TMenuItem;
    BreakPointsPopupMenu: TMenuItem;
    RToggleBreakPoint2: TMenuItem;
    RDeleteBreakPoints2: TMenuItem;
    N24: TMenuItem;
    VWordWrap: TMenuItem;
    N25: TMenuItem;
    ESelectAllFindMatches: TMenuItem;
    EToggleLinesComment: TMenuItem;
    EBraceMatch: TMenuItem;
    EFoldLine: TMenuItem;
    EUnfoldLine: TMenuItem;
    EFindRegEx: TMenuItem;
    UpdatePanel: TPanel;
    UpdateLinkLabel: TLinkLabel;
    UpdatePanelCloseBitBtn: TBitmapButton;
    UpdatePanelDonateBitBtn: TBitmapButton;
    EGotoFile: TMenuItem;
    InspectorSplitPanel: TPanel;
    InspectorPanel: TPanel;
    InspectorHeaderPanel: TPanel;
    InspectorCaptionText: TNewStaticText;
    InspectorFilterEdit: TEdit;
    InspectorPopupMenuBitBtn: TBitmapButton;
    InspectorNoteText: TNewStaticText;
    InspectorPopupMenu: TMenuItem;
    PInspectorGoTo: TMenuItem;
    PInspectorHelp: TMenuItem;
    PInspectorRemove: TMenuItem;
    N26: TMenuItem;
    PInspectorShowAllKnownDirectives: TMenuItem;
    PInspectorFollowCaret: TMenuItem;
    PInspectorQuoteNewDirectiveValues: TMenuItem;
    PInspectorQuoteNewParameterValues: TMenuItem;
    PInspectorSortCodeDeclarations: TMenuItem;
    N27: TMenuItem;
    MemoPanel: TPanel;
    NavigatorPanel: TPanel;
    NavigatorComboBox: TComboBox;
    NavigatorCaptionText: TNewStaticText;
    NavigatorComboBox2: TComboBox;
    VNavigatorFocus: TMenuItem;
    VNavigatorFocusAndSelect: TMenuItem;
    N28: TMenuItem;
    VMinimap: TMenuItem;
    MinimapPopupMenu: TMenuItem;
    PMinimapAlwaysShowSlider: TMenuItem;
    PMinimapShowOnLeft: TMenuItem;
    NavigatorPopupMenu: TMenuItem;
    PNavigatorSortRoutines: TMenuItem;
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure FExitClick(Sender: TObject);
    procedure FOpenMainFileClick(Sender: TObject);
    procedure EUndoClick(Sender: TObject);
    procedure EMenuClick(Sender: TObject);
    procedure ECutClick(Sender: TObject);
    procedure ECopyClick(Sender: TObject);
    procedure EPasteClick(Sender: TObject);
    procedure EDeleteClick(Sender: TObject);
    procedure FSaveClick(Sender: TObject);
    procedure ESelectAllClick(Sender: TObject);
    procedure FNewMainFileClick(Sender: TObject);
    procedure FNewMainFileUserWizardClick(Sender: TObject);
    procedure HDocClick(Sender: TObject);
    procedure BCompileClick(Sender: TObject);
    procedure FMenuClick(Sender: TObject);
    procedure FMRUClick(Sender: TObject);
    procedure VCompilerOutputClick(Sender: TObject);
    procedure HAboutClick(Sender: TObject);
    procedure EFindClick(Sender: TObject);
    procedure FindDialogFind(Sender: TObject);
    procedure EReplaceClick(Sender: TObject);
    procedure ReplaceDialogReplace(Sender: TObject);
    procedure EFindNextOrPreviousClick(Sender: TObject);
    procedure StatusSplitPanelMouseMove(Sender: TObject; Shift: TShiftState; X,
      Y: Integer);
    procedure VMenuClick(Sender: TObject);
    procedure HWebsiteClick(Sender: TObject);
    procedure VToolbarClick(Sender: TObject);
    procedure TOptionsClick(Sender: TObject);
    procedure HFaqClick(Sender: TObject);
    procedure HISPPDocClick(Sender: TObject);
    procedure VStatusBarClick(Sender: TObject);
    procedure ERedoClick(Sender: TObject);
    procedure StatusBarResize(Sender: TObject);
    procedure RStepIntoClick(Sender: TObject);
    procedure RStepOverClick(Sender: TObject);
    procedure RRunToCursorClick(Sender: TObject);
    procedure RRunClick(Sender: TObject);
    procedure REvaluateClick(Sender: TObject);
    procedure CheckIfTerminatedTimerTimer(Sender: TObject);
    procedure RPauseClick(Sender: TObject);
    procedure RParametersClick(Sender: TObject);
    procedure POutputListCopyClick(Sender: TObject);
    procedure BStopCompileClick(Sender: TObject);
    procedure EGotoLineClick(Sender: TObject);
    procedure RTerminateClick(Sender: TObject);
    procedure BMenuClick(Sender: TObject);
    procedure BLowPriorityClick(Sender: TObject);
    procedure BOutputDisabledClick(Sender: TObject);
    procedure BNoCompressionClick(Sender: TObject);
    procedure BNoSigningClick(Sender: TObject);
    procedure BNoSignCheckClick(Sender: TObject);
    procedure StatusBarDrawPanel(StatusBar: TStatusBar;
      Panel: TStatusPanel; const Rect: TRect);
    procedure HPurchaseClick(Sender: TObject);
    procedure HRegisterClick(Sender: TObject);
    procedure HUnregisterClick(Sender: TObject);
    procedure HDonateClick(Sender: TObject);
    procedure RTargetClick(Sender: TObject);
    procedure DebugOutputListDrawItem(Control: TWinControl; Index: Integer;
      Rect: TRect; State: TOwnerDrawState);
    procedure OutputTabSetClick(Sender: TObject);
    procedure VHideStatusPanelClick(Sender: TObject);
    procedure VDebugOutputClick(Sender: TObject);
    procedure FormResize(Sender: TObject);
    procedure TAddRemoveProgramsClick(Sender: TObject);
    procedure RToggleBreakPointClick(Sender: TObject);
    procedure RDeleteBreakPointsClick(Sender: TObject);
    procedure HWhatsNewClick(Sender: TObject);
    procedure TGenerateGUIDClick(Sender: TObject);
    procedure TSignToolsClick(Sender: TObject);
    procedure TRichEditorClick(Sender: TObject);
    procedure HExamplesClick(Sender: TObject);
    procedure BOpenOutputFolderClick(Sender: TObject);
    procedure FormKeyDown(Sender: TObject; var Key: Word;
      Shift: TShiftState);
    procedure VZoomInClick(Sender: TObject);
    procedure VZoomOutClick(Sender: TObject);
    procedure VZoomResetClick(Sender: TObject);
    procedure FSaveEncodingItemClick(Sender: TObject);
    procedure CompilerOutputListDrawItem(Control: TWinControl; Index: Integer;
      Rect: TRect; State: TOwnerDrawState);
    procedure FormAfterMonitorDpiChanged(Sender: TObject; OldDPI,
      NewDPI: Integer);
    procedure FormShow(Sender: TObject);
    procedure POutputListSelectAllClick(Sender: TObject);
    procedure DebugCallStackListDrawItem(Control: TWinControl; Index: Integer; Rect: TRect;
      State: TOwnerDrawState);
    procedure VDebugCallStackClick(Sender: TObject);
    procedure HMailingListClick(Sender: TObject);
    procedure TMsgBoxDesignerClick(Sender: TObject);
    procedure TRegistryDesignerClick(Sender: TObject);
    procedure MemosTabSetClick(Sender: TObject);
    procedure FSaveAllClick(Sender: TObject);
    procedure RStepOutClick(Sender: TObject);
    procedure TMenuClick(Sender: TObject);
    procedure VNextTabClick(Sender: TObject);
    procedure VPreviousTabClick(Sender: TObject);
    procedure HShortcutsDocClick(Sender: TObject);
    procedure HRegExDocClick(Sender: TObject);
    procedure VFindResultsClick(Sender: TObject);
    procedure EFindInFilesClick(Sender: TObject);
    procedure FindInFilesDialogFind(Sender: TObject);
    procedure FindResultsListDrawItem(Control: TWinControl; Index: Integer; Rect: TRect;
      State: TOwnerDrawState);
    procedure FindResultsListDblClick(Sender: TObject);
    procedure FPrintClick(Sender: TObject);
    procedure TFilesDesignerClick(Sender: TObject);
    procedure VCloseCurrentTabClick(Sender: TObject);
    procedure VReopenTabsClick(Sender: TObject);
    procedure MemosTabSetPopupMenuClick(Sender: TObject);
    procedure MemosTabSetOnCloseButtonClick(Sender: TObject; Index: Integer);
    procedure StatusBarClick(Sender: TObject);
    procedure SimpleMenuClick(Sender: TObject);
    procedure OutputListKeyDown(Sender: TObject; var Key: Word;
      Shift: TShiftState);
    procedure RMenuClick(Sender: TObject);
    procedure BackNavButtonClick(Sender: TObject);
    procedure ForwardNavButtonClick(Sender: TObject);
    procedure NavPopupMenuClick(Sender: TObject);
    procedure ESelectNextOccurrenceClick(Sender: TObject);
    procedure ESelectAllOccurrencesClick(Sender: TObject);
    procedure BreakPointsPopupMenuClick(Sender: TObject);
    procedure FClearRecentClick(Sender: TObject);
    procedure VWordWrapClick(Sender: TObject);
    procedure ESelectAllFindMatchesClick(Sender: TObject);
    procedure EToggleLinesCommentClick(Sender: TObject);
    procedure EBraceMatchClick(Sender: TObject);
    procedure EFoldOrUnfoldLineClick(Sender: TObject);
    procedure EFindRegExClick(Sender: TObject);
    procedure UpdateLinkLabelLinkClick(Sender: TObject; const Link: string;
      LinkType: TSysLinkType);
    procedure UpdatePanelCloseBitBtnPaint(Sender: TObject; Canvas: TCanvas; var ARect: TRect);
    procedure UpdatePanelCloseBitBtnClick(Sender: TObject);
    procedure UpdatePanelDonateBitBtnClick(Sender: TObject);
    procedure HMenuClick(Sender: TObject);
    procedure EGotoFileClick(Sender: TObject);
    procedure VInspectorClick(Sender: TObject);
    procedure InspectorSplitPanelMouseMove(Sender: TObject; Shift: TShiftState;
      X, Y: Integer);
    procedure InspectorHeaderPanelResize(Sender: TObject);
    procedure InspectorPanelResize(Sender: TObject);
    procedure InspectorFilterEditChange(Sender: TObject);
    procedure InspectorFilterEditKeyDown(Sender: TObject; var Key: Word;
      Shift: TShiftState);
    procedure InspectorPopupMenuBitBtnClick(Sender: TObject);
    procedure InspectorPopupMenuClick(Sender: TObject);
    procedure PInspectorGoToClick(Sender: TObject);
    procedure PInspectorHelpClick(Sender: TObject);
    procedure PInspectorRemoveClick(Sender: TObject);
    procedure PInspectorShowAllKnownDirectivesClick(Sender: TObject);
    procedure PInspectorFollowCaretClick(Sender: TObject);
    procedure PInspectorQuoteNewDirectiveValuesClick(Sender: TObject);
    procedure PInspectorQuoteNewParameterValuesClick(Sender: TObject);
    procedure PInspectorSortCodeDeclarationsClick(Sender: TObject);
    procedure VNavigatorClick(Sender: TObject);
    procedure VNavigatorFocusClick(Sender: TObject);
    procedure NavigatorPanelResizeOrCaretInCodeSectionChange(Sender: TObject);
    procedure VMinimapClick(Sender: TObject);
    procedure MinimapPopupMenuClick(Sender: TObject);
    procedure PMinimapAlwaysShowSliderClick(Sender: TObject);
    procedure PMinimapShowOnLeftClick(Sender: TObject);
    procedure NavigatorPopupMenuClick(Sender: TObject);
    procedure PNavigatorSortRoutinesClick(Sender: TObject);
  private
    FCompilerVersion: PCompilerVersionInfo;
    FOptionsLoaded: Boolean;
    FCompileWantAbort: Boolean;
    FBecameIdle: Boolean;
    FModifiedAnySinceLastCompile, FModifiedAnySinceLastCompileAndGo: Boolean;
    FCompilePreprocMemosUpdatePending: Boolean;
    FDebugEntries: PDebugEntryArray;
    FDebugEntriesCount: Integer;
    FVariableDebugEntries: PVariableDebugEntryArray;
    FVariableDebugEntriesCount: Integer;
    FCompiledCodeText: AnsiString;
    FCompiledCodeDebugInfo: AnsiString;
    FProcessHandle, FDebugClientProcessHandle: THandle;
    FUninstExe, FTempDir: String;
    FPreprocessorOutput: String;
    FIncludedFiles: TIncludedFiles; { All include files *including* hidden ones }
    FStepMode: TStepMode;
    FPausedAtCodeLine: Boolean;
    FRunToCursorPoint: TDebugEntry;
    FReplyString: String;
    FDebuggerException: String;
    FRunParameters: String;
    FLastEvaluateConstantText: String;
    FSavePriorityClass: DWORD;
    FBuildAnimationFrame: Integer;
    FLastAnimationTick: DWORD;
    FProgress, FProgressMax: Cardinal;
    FTaskbarProgressValue: Cardinal;
    FProgressThemeData: HTHEME;
    FToolbarThemeData: HTHEME;
    FStatusBarThemeData: HTHEME;
    FUncloakPending: Boolean;
    FStartupCloakingUsed, FStartupCloakingFinished: Boolean;
    FStartupClientAreaFilled: Boolean;
    FDebugLogListTimestampsWidth: Integer;
    FCallStackCount: Cardinal;
    FDevMode, FDevNames: HGLOBAL;
    FSynchingZoom: Boolean;
    FKeyMappedMenus: TKeyMappedMenus;
    FBackNavButtonShortCut, FForwardNavButtonShortCut: TShortCut;
    FBackNavButtonShortCut2, FForwardNavButtonShortCut2: TShortCut;
    FIgnoreTabSetClick: Boolean;
    FFirstTabSelectShortCut, FLastTabSelectShortCut: TShortCut;
    FCompileShortCut2: TShortCut;
    FUpdatePanelMessages: TUpdatePanelMessages;
    FHighContrastActive: Boolean;
    FDonateImageMenuItem: TMenuItem;
    FAllowUpdateInspectorPanelWidth: Boolean;
    FInAppOnActivate: Boolean;
    FLiveScriptObjectFactories: TObjectDictionary<TScintEdit, TLiveScriptObjectFactory>;
    FMinimap: TMinimap;
    procedure AppOnActivate(Sender: TObject);
    class procedure AppOnGetActiveFormHandle(var AHandle: HWND);
    procedure AppOnIdle(Sender: TObject; var Done: Boolean);
    function AskToDetachDebugger(const ReloadFilename: String = ''): Boolean;
    procedure BringToForeground;
    procedure BuildAndSaveBreakPointLines(const AMemo: TIDEScintFileEdit);
    procedure BuildAndSaveKnownIncludedAndHiddenFiles;
    procedure ClearBreakPoints(const AMemo: TIDEScintFileEdit; const AUpdateLineMarkers: Boolean);
    procedure CloseTab(const TabIndex: Integer);
    procedure CompileFile(AFilename: String; const ReadFromFile: Boolean);
    procedure CompileIfNecessary;
    function ConfirmCloseFile(const PromptToSave: Boolean;
      const ReloadFilename: String = ''): Boolean;
    procedure DebuggingStopped(const WaitForTermination: Boolean);
    procedure DebugLogMessage(const S: String);
    procedure DebugShowCallStack(const CallStack: String; const CallStackCount: Cardinal);
    function DestroyLineState(const AMemo: TIDEScintFileEdit): Boolean;
    procedure DestroyDebugInfo;
    procedure DetachDebugger;
    function EvaluateConstant(const S: String; out Output: String): Integer;
    function EvaluateVariableEntry(const DebugEntry: PVariableDebugEntry;
      out Output: String): Integer;
    function FindResultsListItemIsHeader(const Index: Integer): Boolean;
    procedure FinishLocalization;
    procedure FocusNavigator(const AOpenDropDown: Boolean);
    function GetBorderStyle: TFormBorderStyle;
    function GetMainFilename: String;
    function GetMainBaseDir: String;
    function GetMinimapWidths(const AMemo: TIDEScintEdit): TMinimapWidths;
    function GetSignTools: TStringList;
    procedure Go(const AStepMode: TStepMode);
    procedure HideError;
    function InitializeFileMemo(const Memo: TIDEScintFileEdit; const PopupMenu: TPopupMenu): TIDEScintFileEdit;
    function InitializeMainMemo(const Memo: TIDEScintFileEdit; const PopupMenu: TPopupMenu): TIDEScintFileEdit;
    function InitializeMemoBase(const Memo: TIDEScintEdit; const PopupMenu: TPopupMenu): TIDEScintEdit;
    function InitializeNonFileMemo(const Memo: TIDEScintEdit; const PopupMenu: TPopupMenu): TIDEScintEdit;
    procedure InvalidateStatusPanel(const Index: Integer);
    procedure LoadBreakPointLinesAndUpdateLineMarkers(const AMemo: TIDEScintFileEdit);
    procedure LoadKnownIncludedAndHiddenFilesAndUpdateMemos(const AFilename: String);
    procedure MemoCallTipArrowClick(Sender: TObject; const Up: Boolean);
    procedure MemoChange(Sender: TObject; const Info: TScintEditChangeInfo);
    procedure MemoCharAdded(Sender: TObject; Ch: AnsiChar);
    procedure MainMemoDropFiles(Sender: TObject; X, Y: Integer; AFiles: TStrings);
    procedure MemoHintShow(Sender: TObject; var Info: TScintHintInfo);
    procedure MemoKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure MemoKeyPress(Sender: TObject; var Key: Char);
    procedure MemoMarginClick(Sender: TObject; MarginNumber: Integer;
      Line: Integer);
    procedure MemoMarginRightClick(Sender: TObject; MarginNumber: Integer;
      Line: Integer);
    procedure MemoModifiedChange(Sender: TObject);
    procedure MemoPainted(Sender: TObject);
    procedure MemoResizeOrLineNumbersWidthChange(Sender: TObject);
    procedure MemoUpdateUI(Sender: TObject; Updated: TScintEditUpdates);
    procedure MemoZoom(Sender: TObject);
    class procedure MessageBoxCallback(const Flags: Cardinal; const After: Boolean;
      const Param: NativeInt); static;
    procedure NewMainFile(const IsReload: Boolean = False);
    procedure NewMainFileUsingWizard;
    procedure OpenFile(AMemo: TIDEScintFileEdit; AFilename: String; const MainMemoAddToRecentDocs: Boolean;
      const IsReload: Boolean = False);
    procedure OpenMRUMainFile(const AFilename: String);
    procedure ParseDebugInfo(DebugInfo: Pointer);
    function PromptToSaveIncludedFileMemos(const BeforeMainFileReload: Boolean = False): Boolean;
    function PromptToSaveMemo(const AMemo: TIDEScintFileEdit;
      const BeforeMainFileReload: Boolean = False): Boolean;
    procedure ReopenTabOrTabs(const HiddenFileIndex: Integer; const Activate: Boolean);
    procedure ResetAllMemosLineState;
    procedure ResetMemoHorizontalScroll(const AMemo: TIDEScintEdit; const IsReload: Boolean = False);
    function SaveFile(const AMemo: TIDEScintFileEdit; const SaveAs: Boolean): Boolean;
    procedure SetBorderStyle(Value: TFormBorderStyle);
    procedure SetErrorLine(const AMemo: TIDEScintFileEdit; const ALine: Integer);
    procedure SetInspectorActiveFactory;
    procedure SetInspectorVisible(const AVisible: Boolean);
    procedure SetMinimapVisible(const AVisible: Boolean);
    procedure NavigatorComboBoxItemsChanged(Sender: TObject;
      const AComboBox: TComboBox);
    procedure SetNavigatorActiveFactory;
    procedure SetNavigatorVisible(const AVisible: Boolean);
    procedure SetStepLine(const AMemo: TIDEScintFileEdit; ALine: Integer);
    procedure ShowOpenMainFileDialog(const Examples: Boolean);
    procedure StatusBarCanvasDrawPanel(Canvas: TCanvas;
      Panel: TStatusPanel; const Rect: TRect);
    procedure StatusMessage(const Kind: TStatusMessageKind; const S: String);
    procedure SyncEditorOptions;
    procedure SyncInspectorOptions;
    procedure SyncMinimapOptions;
    procedure SyncNavigatorOptions;
    function TabIndexToMemo(const ATabIndex, AMaxTabIndex: Integer): TIDEScintEdit;
    procedure ToggleBreakPoint(Line: Integer);
    procedure Uncloak;
    procedure UpdateAllMemoLineMarkers(const AMemo: TIDEScintFileEdit);
    procedure UpdateAllMemosLineMarkers;
    procedure UpdateBevel1Visibility;
    procedure UpdateCaption;
    procedure UpdateCaretPosPanelAndBackNavStack;
    procedure UpdateCompileStatusPanels(const AProgress, AProgressMax: Cardinal;
      const ASecondsRemaining: Integer; const ABytesCompressedPerSecond: Cardinal);
    procedure UpdateEditModeStatusPanel;
    procedure UpdateFindRegExUI;
    procedure UpdatePreprocMemos(const DontUpdateRelatedVisibilty: Boolean = False;
      const IncludedFilesJustAdded: Boolean = False);
    procedure UpdateLineMarkers(const AMemo: TIDEScintFileEdit; const Line: Integer);
    procedure UpdateImages;
    procedure UpdateMarginsAndAutoCompleteIcons;
    procedure UpdateMarginsAndSquigglyAndCaretWidths;
    procedure UpdateMemosTabSetVisibility;
    procedure UpdateMinimapLayout;
    procedure UpdateMinimapReservation(const AMemo: TIDEScintEdit);
    procedure UpdateMinimapReservationsAndLayout;
    procedure UpdateMinimapShadow;
    procedure UpdateModifiedStatusPanel;
    procedure UpdateOccurrenceIndicators(const AMemo: TIDEScintEdit);
    procedure UpdateOutputTabSetListsItemHeightAndDebugTimeWidth;
    procedure UpdateUpdatePanel;
    procedure UpdateKeyMapping;
    procedure UpdateTheme;
    procedure UpdateThemeData(const Open: Boolean);
    procedure UpdateStatusPanelHeight(H: Integer);
    procedure UpdateInspectorPanelWidth(W: Integer);
    procedure UpdateInspectorHeaderPanelLayout;
    procedure UpdateNavigatorPanelLayout;
    procedure WMAppCommand(var Message: TMessage); message WM_APPCOMMAND;
    procedure WMCopyData(var Message: TWMCopyData); message WM_COPYDATA;
    procedure WMDebuggerHello(var Message: TMessage); message WM_Debugger_Hello;
    procedure WMDebuggerGoodbye(var Message: TMessage); message WM_Debugger_Goodbye;
    procedure WMDebuggerQueryVersion(var Message: TMessage); message WM_Debugger_QueryVersion;
    procedure GetMemoAndDebugEntryFromMessage(Kind, Index: Integer; var Memo: TIDEScintFileEdit;
      var DebugEntry: PDebugEntry);
    procedure DebuggerStepped(var Message: TMessage; const Intermediate: Boolean);
    procedure WMDebuggerStepped(var Message: TMessage); message WM_Debugger_Stepped;
    procedure WMDebuggerSteppedIntermediate(var Message: TMessage); message WM_Debugger_SteppedIntermediate;
    procedure WMDebuggerException(var Message: TMessage); message WM_Debugger_Exception;
    procedure WMDebuggerSetForegroundWindow(var Message: TMessage); message WM_Debugger_SetForegroundWindow;
    procedure WMDebuggerCallStackCount(var Message: TMessage); message WM_Debugger_CallStackCount;
    procedure WMStartCommandLineCompile(var Message: TMessage); message WM_StartCommandLineCompile;
    procedure WMStartCommandLineWizard(var Message: TMessage); message WM_StartCommandLineWizard;
    procedure WMStartNormally(var Message: TMessage); message WM_StartNormally;
    procedure WMDPIChanged(var Message: TMessage); message WM_DPICHANGED;
    procedure WMSettingChange(var Message: TMessage); message WM_SETTINGCHANGE;
    procedure WMSysColorChange(var Message: TMessage); message WM_SYSCOLORCHANGE;
    procedure WMThemeChanged(var Message: TMessage); message WM_THEMECHANGED;
    procedure WMUAHDrawMenu(var Message: TMessage); message WM_UAHDRAWMENU;
    procedure WMUAHDrawMenuItem(var Message: TMessage); message WM_UAHDRAWMENUITEM;
    procedure WMNCActivate(var Message: TMessage); message WM_NCACTIVATE;
    procedure WMNCPaint(var Message: TMessage); message WM_NCPAINT;
    procedure WMWindowPosChanged(var Message: TWMWindowPosChanged); message WM_WINDOWPOSCHANGED;
    procedure WMMove(var Message: TWMMove); message WM_MOVE;
  protected
    { Main objects }
    FMemos: TList<TIDEScintEdit>;             { FMemos[0] is the main memo and FMemos[1] the preprocessor output memo - also see MemosTabSet comment above
                                                Note that hidden files also use a memo }
    FMainMemo: TIDEScintFileEdit;             { Doesn't change }
    FPreprocessorOutputMemo: TIDEScintEdit;   { Doesn't change and is the only memo which isn't a TIDEScint*File*Edit}
    FFileMemos: TList<TIDEScintFileEdit>;     { All memos except FPreprocessorOutputMemo, including those without a tab }
    FHiddenFiles: TStringList;                { List of files which *do* use a memo but are hidden by the user and have no tab }
    FActiveMemo: TIDEScintEdit;               { Changes depending on user input }
    FErrorMemo, FStepMemo: TIDEScintFileEdit; { These change depending on user input }
    FMemosStyler: TInnoSetupStyler;           { Single styler for all memos }
    { Used by class helpers }
    FAutoCompleteAndCallTipsLiveCodeSection: TLiveScriptCodeSection;
    FAutoCompleteExtraContinueChars: TSysCharSet;
    FCallTipState: TCallTipState;
    FCompiledExe: String;
    FCompiling: Boolean;
    FCurrentNavItem: TIDEScintEditNavItem;
    FDebugClientWnd: HWND;
    FDebugging: Boolean;
    FDebugTarget: TDebugTarget;
    FFindResults: TFindResults;
    FInspector: TInspector;
    FNavigator: TNavigator;
    FLastFindOptions: TFindOptions;
    FLastFindRegEx: Boolean;
    FLastFindText: String;
    FLastReplaceText: String;
    FMenuImageList: TVirtualImageList;
    FMenuBitmaps: TMenuBitmaps;
    FMenuBitmapsSize: TSize;
    FMenuBitmapsSourceImageCollection: TCustomImageCollection;
    FMRUMainFilesList: TStringList;
    FMRUMainFilesMenuItems: array[0..MRUListMaxCount-1] of TMenuItem;
    FMRUParametersList: TStringList;
    FMenuDarkBackgroundBrush: TBrush;
    FMenuDarkHotOrSelectedBrush: TBrush;
    FMenuThemeData: HTHEME;
    FNavStacks: TIDEScintEditNavStacks;
    FOptions: TOptions;
    FPaused: Boolean;
    FSignTools: TStringList;
    FTheme: TTheme;
    procedure CheckIfTerminated;
    function MemoToTabIndex(const AMemo: TIDEScintEdit): Integer;
    function MemoToTabName(const AMemo: TIDEScintEdit): String;
    procedure MoveCaretAndActivateMemo(AMemo: TIDEScintEdit; const LineNumberOrPosition: Integer;
      const AlwaysResetColumnEvenIfOnRequestedLineAlready: Boolean;
      const IsPosition: Boolean = False; const PositionVirtualSpace: Integer = 0);
    procedure ReopenTabClick(Sender: TObject);
    function LiveScriptObjectFactoryForMemo(const AMemo: TScintEdit): TLiveScriptObjectFactory;
    procedure ResetLiveScriptObjectFactoryForMemo(const AMemo: TScintEdit);
    procedure SetStatusPanelVisible(const AVisible: Boolean);
    procedure UpdateFindResultsListScrollWidth;
    { Other }
    procedure AlignControls(AControl: TControl; var Rect: TRect); override;
    procedure CreateWnd; override;
    procedure WndProc(var Message: TMessage); override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    function IsShortCut(var Message: TWMKey): Boolean; override;
    property FullPathInTitleBar: Boolean read FOptions.FullPathInTitleBar;
    function LiveScriptObjectFactoryForMainMemo: TLiveScriptObjectFactory;
    property MainFilename: String read GetMainFilename;
  published
    property BorderStyle: TFormBorderStyle read GetBorderStyle write SetBorderStyle;
  end;

var
  MainForm: TMainForm;
  CommandLineFilename, CommandLineWizardName: String;
  CommandLineCompile: Boolean;
  CommandLineWizard: Boolean;
  CommandLineLanguage: TIDELanguage;
  CommandLineLanguageSet: Boolean;
  CommandLineNoRecentlyOpened: Boolean;

implementation

uses
  ActiveX, Clipbrd, ShellApi, ShlObj, IniFiles, Registry, Consts, Types, UITypes, Themes, DateUtils,
  Math, StrUtils, WideStrUtils, TypInfo,
  PathFunc, TaskbarProgressFunc, NewUxTheme.TmSchema, BrowseFunc, UnsignedFunc, Toolbar.Accessibility, JvInspector, OleAccFunc,
  Shared.CommonFunc.Vcl, Shared.CommonFunc, Shared.FileClass, Shared.ScriptFunc,
  Shared.SignToolsFunc, Shared.CompilerInt, Shared.LicenseFunc,
  {$IFDEF STATICCOMPILER} Compiler.Compile, {$ENDIF}
  IDE.Messages, IDE.HtmlHelpFunc, IDE.ImagesModule, IDE.IDEForm,
  IDE.OptionsForm, IDE.StartupForm, IDE.Wizard.WizardForm, IDE.GotoFileForm,
  IDE.InputQueryForm, IDE.LicenseKeyForm, IDE.MainForm.FinalHelper, IDE.RichEditForm,
  {$IFDEF DEBUG} IDE.LiveScriptObjectFactory.Test, {$ENDIF} IDE.ScriptModel.Metadata.Extra,
  IDE.ScriptModel.Metadata.Extra.FunctionDefinitions,
  IDE.ScriptModel.Metadata.Extra.WordLists;

{$R *.DFM}

const
  DebugTargetStrings: array[TDebugTarget] of String = (SDebugTargetSetup, SDebugTargetUninstall);

  { Memos }
  MaxMemos = 52; { Includes the main and preprocessor output memos }
  FirstIncludedFilesMemoIndex = 1; { This is an index into FFileMemos }

  LineStateGrowAmount = 4000;

  { VS Code's default for its editor.minimap.maxColumn setting, see
    'maxColumn: 120' in src/vs/editor/common/config/editorOptions.ts. Note:
    Column is VS Code's term for one minimap character, so the minimap, its
    gutter included, is at most this many characters wide. VS Code added it to
    stop the minimap from getting too wide on wide windows, see
    https://github.com/microsoft/vscode/issues/20931. Unlike VS Code, ignored
    with word wrap on, see CalculateMinimapWidths. The minimap can then get as
    wide as the memo's text, when the memo is zoomed far out. }
  MinimapMaxColumn = 120;

procedure SaveBooleanOption(const OptionName: String; const Value: Boolean);
begin
  const Ini = TConfigIniFile.Create;
  try
    Ini.WriteBool('Options', OptionName, Value);
  finally
    Ini.Free;
  end;
end;

{ TUpdatePanelMessage }

constructor TUpdatePanelMessage.Create(const AMsg, AConfigIdent: String;
  const AConfigValue: Integer; const AColor: TColor; const AHasLink: Boolean);
begin
  Msg := AMsg;
  ConfigIdent := AConfigIdent;
  ConfigValue := AConfigValue;
  Color := AColor;
  HasLink := AHasLink;
end;

{ TMainFormPopupMenu }

type
  TMainFormPopupMenu = class(TPopupMenu)
  private
    FParentMenuItem: TMenuItem;
  public
    constructor Create(const AOwner: TComponent; const ParentMenuItem: TMenuItem); reintroduce; virtual;
    procedure Popup(X, Y: Integer); override;
  end;

constructor TMainFormPopupMenu.Create(const AOwner: TComponent; const ParentMenuItem: TMenuItem);
begin
  inherited Create(AOwner);
  FParentMenuItem := ParentMenuItem;
end;

procedure TMainFormPopupMenu.Popup(X, Y: Integer);
var
  Form: TMainForm;
begin
  { Show the existing main menu's submenu }
  Form := Owner as TMainForm;
  var OldVisible := FParentMenuItem.Visible; { See ApplyMenuBitmaps }
  FParentMenuItem.Visible := True;
  try
    { Update the items now, like TPopupMenu.Popup's DoPopup: changes to the
      Visible property of menu items made during the Click fired by TrackPopupMenu
      (via WM_INITMENUPOPUP, as explained by ApplyMenuBitmaps) don't stick.
      Calling Click now fixes that. }
    FParentMenuItem.Click;
    TrackPopupMenu(FParentMenuItem.Handle, TPM_RIGHTBUTTON, X, Y, 0, Form.Handle, nil);
  finally
    FParentMenuItem.Visible := OldVisible;
  end;
end;

{ TMainForm }

function TMainForm.InitializeMemoBase(const Memo: TIDEScintEdit; const PopupMenu: TPopupMenu): TIDEScintEdit;
begin
  Memo.Align := alClient;
  Memo.Margins.SetBounds(0, 0, 0, 0);
  Memo.AlignWithMargins := True; { See UpdateMinimapReservation }
  Memo.Font.Name := GetPreferredMemoFont; { Default font only, see ReadConfig }
  Memo.Font.Size := 10;
  Memo.ShowHint := True;
  Memo.Styler := FMemosStyler;
  Memo.PopupMenu := PopupMenu;
  Memo.OnCallTipArrowClick := MemoCallTipArrowClick;
  Memo.OnChange := MemoChange;
  Memo.OnCharAdded := MemoCharAdded;
  Memo.OnHintShow := MemoHintShow;
  Memo.OnKeyDown := MemoKeyDown;
  Memo.OnKeyPress := MemoKeyPress;
  Memo.OnLineNumbersWidthChange := MemoResizeOrLineNumbersWidthChange;
  Memo.OnMarginClick := MemoMarginClick;
  Memo.OnMarginRightClick := MemoMarginRightClick;
  Memo.OnModifiedChange := MemoModifiedChange;
  Memo.OnPainted := MemoPainted;
  Memo.OnResize := MemoResizeOrLineNumbersWidthChange;
  Memo.OnUpdateUI := MemoUpdateUI;
  Memo.OnZoom := MemoZoom;
  Memo.Parent := MemoPanel;
  Memo.SetAutoCompleteSeparators(AutoCompleteWordListSeparator, AutoCompleteWordListTypeSeparator);
  Memo.SetWordChars(Memo.GetDefaultWordChars+'#{}[]');
  Memo.Theme := FTheme;
  Memo.StyleName := 'Windows';
  Memo.Visible := False;
  Result := Memo;
end;

function TMainForm.InitializeFileMemo(const Memo: TIDEScintFileEdit; const PopupMenu: TPopupMenu): TIDEScintFileEdit;
begin
  InitializeMemoBase(Memo, PopupMenu);
  Memo.ChangeHistory := schMarkers;
  Memo.CompilerFileIndex := UnknownCompilerFileIndex;
  Memo.ErrorLine := -1;
  Memo.StepLine := -1;
  Result := Memo;
end;

function TMainForm.InitializeMainMemo(const Memo: TIDEScintFileEdit; const PopupMenu: TPopupMenu): TIDEScintFileEdit;
begin
  InitializeFileMemo(Memo, PopupMenu);
  Memo.AcceptDroppedFiles := True;
  Memo.CompilerFileIndex := -1;
  Memo.OnDropFiles := MainMemoDropFiles;
  Memo.Used := True;
  Result := Memo;
end;

function TMainForm.InitializeNonFileMemo(const Memo: TIDEScintEdit; const PopupMenu: TPopupMenu): TIDEScintEdit;
begin
  InitializeMemoBase(Memo, PopupMenu);
  Memo.ReadOnly := True;
  Result := Memo;
end;

function TMainForm.LiveScriptObjectFactoryForMemo(const AMemo: TScintEdit): TLiveScriptObjectFactory;
begin
  Result := nil;
  if FLiveScriptObjectFactories <> nil then
    FLiveScriptObjectFactories.TryGetValue(AMemo, Result);
end;

function TMainForm.LiveScriptObjectFactoryForMainMemo: TLiveScriptObjectFactory;
begin
  Result := LiveScriptObjectFactoryForMemo(FMainMemo);
end;

procedure TMainForm.ResetLiveScriptObjectFactoryForMemo(const AMemo: TScintEdit);
begin
  const Factory = LiveScriptObjectFactoryForMemo(AMemo);
  if Factory <> nil then
    Factory.Reset;
end;

constructor TMainForm.Create(AOwner: TComponent);

  procedure CheckUpdatePanelMessage(const Ini: TConfigIniFile; const ConfigIdent: String;
    const ConfigValueDefault, ConfigValueMinimum, ConfigValueNew: Integer; const Msg: String; const Color: TColor;
    const HasLink: Boolean); overload;
  begin
    var ConfigValue := Ini.ReadInteger('UpdatePanel', ConfigIdent, ConfigValueDefault); { Also see HUnregisterClick }
    if ConfigValue < ConfigValueMinimum then
      FUpdatePanelMessages.Add(TUpdatePanelMessage.Create(Msg, ConfigIdent, ConfigValueNew, Color,
        HasLink));
  end;

  procedure CheckUpdatePanelMessage(const Ini: TConfigIniFile; const ConfigIdent: String;
    const ConfigValueDefault, ConfigValueExpected: Integer; const Msg: String; const Color: TColor;
    const HasLink: Boolean); overload;
  begin
    CheckUpdatePanelMessage(Ini, ConfigIdent, ConfigValueDefault, ConfigValueExpected, ConfigValueExpected,
      Msg, Color, HasLink);
  end;

  procedure CreateInspector;
  begin
    const JvInspector = TJvInspector.Create(Self);
    JvInspector.AccessibleName := RemoveAccelChar(VInspector.Caption);
    JvInspector.ShowHint := True;
    JvInspector.PopupMenu := TMainFormPopupMenu.Create(Self, InspectorPopupMenu);
    JvInspector.Parent := InspectorPanel;
    JvInspector.Align := alClient;
    const Ini = TConfigIniFile.Create;
    try
      FOptions.InspectorShowAllKnownDirectives := Ini.ReadBool('Options', 'InspectorShowAllKnownDirectives', True);
      FOptions.InspectorFollowCaret := Ini.ReadBool('Options', 'InspectorFollowCaret', True);
    finally
      Ini.Free;
    end;
    FInspector := TInspector.Create(JvInspector, InspectorNoteText, ThemedMarkersAndACVirtualImageList,
      LiveScriptObjectFactoryForMemo(FActiveMemo),
      FOptions.InspectorShowAllKnownDirectives, { No main-memo check needed: FActiveMemo is FMainMemo at startup }
      FOptions.InspectorFollowCaret, GetMainBaseDir, GetSignTools, LiveScriptObjectFactoryForMainMemo);
  end;

  procedure CreateNavigator;
  begin
    NavigatorComboBox2.PopupMenu := TMainFormPopupMenu.Create(Self, NavigatorPopupMenu);
    FNavigator := TNavigator.Create(NavigatorComboBox, NavigatorComboBox2,
      LiveScriptObjectFactoryForMemo(FActiveMemo),
      NavigatorPanelResizeOrCaretInCodeSectionChange, NavigatorComboBoxItemsChanged);
  end;

  procedure CreateMinimap;
  begin
    FMinimap := TMinimap.Create(Self);
    FMinimap.Styler := FMemosStyler;
    { ^ Must come before the minimap has a window: otherwise this assignment
      clears the styling of the shared document, affecting the memo. See
      TScintEdit.SetStyler. }
    FMinimap.Theme := FTheme;
    FMinimap.StyleName := 'Windows';
    FMinimap.PopupMenu := TMainFormPopupMenu.Create(Self, MinimapPopupMenu);
    FMinimap.Visible := False;
    FMinimap.Parent := MemoPanel;
    FMinimap.UpdateFont(FMainMemo.Font);
    FMinimap.SetMemo(FActiveMemo);
  end;

  procedure ReadAndApplyConfig;
  var
    Ini: TConfigIniFile;
    I: Integer;
    Memo: TIDEScintEdit;
  begin
    Ini := TConfigIniFile.Create;
    try
      { Menu check boxes state }
      ToolbarPanel.Visible := Ini.ReadBool('Options', 'ShowToolbar', True);
      StatusBar.Visible := Ini.ReadBool('Options', 'ShowStatusBar', True);
      { ShowNavigator, ShowMinimap, and ShowInspector done below }
      FOptions.LowPriorityDuringCompile := Ini.ReadBool('Options', 'LowPriorityDuringCompile', False);

      { Configuration options - does not read ThemeType, see ReadAndUpdateTheme instead }
      FOptions.ShowStartupForm := Ini.ReadBool('Options', 'ShowStartupForm', True);
      FOptions.UseWizard := Ini.ReadBool('Options', 'UseWizard', True);
      FOptions.Autosave := Ini.ReadBool('Options', 'Autosave', False);
      FOptions.Autoreload := Ini.ReadBool('Options', 'Autoreload', True);
      FOptions.MakeBackups := Ini.ReadBool('Options', 'MakeBackups', False);
      FOptions.FullPathInTitleBar := Ini.ReadBool('Options', 'FullPathInTitleBar', False);
      FOptions.UndoAfterSave := Ini.ReadBool('Options', 'UndoAfterSave', True);
      FOptions.UndoAfterReload := Ini.ReadBool('Options', 'UndoAfterReload', True);
      FOptions.PauseOnDebuggerExceptions := Ini.ReadBool('Options', 'PauseOnDebuggerExceptions', True);
      FOptions.RunAsDifferentUser := Ini.ReadBool('Options', 'RunAsDifferentUser', False);
      FOptions.AutoAutoComplete := Ini.ReadBool('Options', 'AutoComplete', True);
      FOptions.AutoCallTips := Ini.ReadBool('Options', 'AutoCallTips', True);
      FOptions.UseSyntaxHighlighting := Ini.ReadBool('Options', 'UseSynHigh', True);
      FOptions.ColorizeCompilerOutput := Ini.ReadBool('Options', 'ColorizeCompilerOutput', True);
      FOptions.UnderlineErrors := Ini.ReadBool('Options', 'UnderlineErrors', True);
      FOptions.HighlightWordAtCursorOccurrences := Ini.ReadBool('Options', 'HighlightWordAtCursorOccurrences', False);
      FOptions.HighlightSelTextOccurrences := Ini.ReadBool('Options', 'HighlightSelTextOccurrences', True);
      FOptions.CursorPastEOL := Ini.ReadBool('Options', 'EditorCursorPastEOL', False);
      FOptions.TabWidth := Ini.ReadInteger('Options', 'TabWidth', 2);
      FOptions.UseTabCharacter := Ini.ReadBool('Options', 'UseTabCharacter', False);
      FOptions.ShowWhiteSpace := Ini.ReadBool('Options', 'ShowWhiteSpace', False);
      FOptions.SmartHome := Ini.ReadBool('Options', 'SmartHome', True);
      FOptions.UseFolding := Ini.ReadBool('Options', 'UseFolding', True);
      FOptions.FindRegEx := Ini.ReadBool('Options', 'FindRegEx', False);
      FOptions.WordWrap := Ini.ReadBool('Options', 'WordWrap', False);
      FOptions.AutoIndent := Ini.ReadBool('Options', 'AutoIndent', True);
      FOptions.IndentationGuides := Ini.ReadBool('Options', 'IndentationGuides', True);
      FOptions.GutterLineNumbers := Ini.ReadBool('Options', 'GutterLineNumbers', False);
      FOptions.ShowPreprocessorOutput := Ini.ReadBool('Options', 'ShowPreprocessorOutput', True);
      FOptions.OpenIncludedFiles := Ini.ReadBool('Options', 'OpenIncludedFiles', True);
      FOptions.AutoHideNewIncludedFiles := Ini.ReadBool('Options', 'AutoHideNewIncludedFiles', False);
      I := Ini.ReadInteger('Options', 'KeyMappingType', Ord(GetDefaultKeyMappingType));
      if (I >= 0) and (I <= Ord(High(TKeyMappingType))) then
        FOptions.KeyMappingType := TKeyMappingType(I);
      I := Ini.ReadInteger('Options', 'MemoKeyMappingType', Ord(GetDefaultMemoKeyMappingType));
      if (I >= 0) and (I <= Ord(High(TIDEScintKeyMappingType))) then
        FOptions.MemoKeyMappingType := TIDEScintKeyMappingType(I);
      { FOptions.InspectorShowAllKnownDirectives and InspectorFollowCaret already loaded }
      FOptions.InspectorQuoteNewParameterValues := Ini.ReadBool('Options', 'InspectorQuoteNewParameterValues', True);
      FOptions.InspectorQuoteNewDirectiveValues := Ini.ReadBool('Options', 'InspectorQuoteNewDirectiveValues', False);
      FOptions.InspectorSortCodeDeclarations := Ini.ReadBool('Options', 'InspectorSortCodeDeclarations', False);
      FOptions.MinimapAlwaysShowSlider := Ini.ReadBool('Options', 'MinimapAlwaysShowSlider', False);
      FOptions.MinimapShowOnLeft := Ini.ReadBool('Options', 'MinimapShowOnLeft', False);
      FOptions.NavigatorSortRoutines := Ini.ReadBool('Options', 'NavigatorSortRoutines', False);
      FMainMemo.Font.Name := Ini.ReadString('Options', 'EditorFontName', FMainMemo.Font.Name);
      FMainMemo.Font.Size := Ini.ReadInteger('Options', 'EditorFontSize', 10);
      FMainMemo.Font.Charset := TFontCharSet(Ini.ReadInteger('Options', 'EditorFontCharset', FMainMemo.Font.Charset));
      var EditorFontStyle: TFontStyles := [];
      if Ini.ReadBool('Options', 'EditorFontBold', False) then
        Include(EditorFontStyle, fsBold);
      if Ini.ReadBool('Options', 'EditorFontItalic', False) then
        Include(EditorFontStyle, fsItalic);
      FMainMemo.Font.Style := EditorFontStyle;
      FMainMemo.Zoom := Ini.ReadInteger('Options', 'Zoom', 0); { MemoZoom will zoom the other memos }
      for Memo in FMemos do
        if Memo <> FMainMemo then
          Memo.Font := FMainMemo.Font;
      FMinimap.UpdateFont(FMainMemo.Font);

      { UpdatePanel visibility }
      const BannerGreen = $ABE3AB; { MGreen with HSL lightness changed from 40% to 78% }
      const BannerBlue = $FFD399; { MBlue with HSL lightness changed from 42% to 80% }
      const BannerOrange = $9EB8F0; {MOrange with HSL lightness changed from 63% to 78% }
      const BannerRed = $BBB5EE; {MRed with HSL lightness changed from 58% to 82% }
      CheckUpdatePanelMessage(Ini, 'KnownVersion', 0, Integer(FCompilerVersion.BinVersion),
        LFmtMessage(SUpdatePanelVersionUpdated, ['hwhatsnew']), BannerGreen, True);
      CheckUpdatePanelMessage(Ini, 'VSCodeMemoKeyMap', 0, 1,
        LFmtMessage(SUpdatePanelVSCodeShortcutsAdded, ['toptions-vscode']), BannerBlue, True);
      CheckUpdatePanelMessage(Ini, 'RichEditor', 0, 1,
        LFmtMessage(SUpdatePanelRichEditorAdded, ['tricheditor']), BannerBlue, True);
      if (FOptions.Language = ilEnglish) and not CommandLineLanguageSet then begin
        const UILanguage = GetUILanguage;
        var MessageLanguage := ilEnglish;
        case PRIMARYLANGID(UILanguage) of
          LANG_CZECH: MessageLanguage := ilCzech;
          LANG_DUTCH: MessageLanguage := ilDutch;
          LANG_GERMAN: MessageLanguage := ilGerman;
          LANG_JAPANESE: MessageLanguage := ilJapanese;
          LANG_FRENCH: MessageLanguage := ilFrench;
          LANG_SPANISH: MessageLanguage := ilSpanish;
          LANG_ITALIAN: MessageLanguage := ilItalian;
          LANG_CHINESE:
            begin
              const SUBLANG_CHINESE_MACAU = $05; { Not defined by Windows.pas }
              const SubLanguage = SUBLANGID(UILanguage);
              if (SubLanguage = SUBLANG_CHINESE_SIMPLIFIED) or
                 (SubLanguage = SUBLANG_CHINESE_SINGAPORE) then
                MessageLanguage := ilChineseSimplified
              else if (SubLanguage = SUBLANG_CHINESE_TRADITIONAL) or
                      (SubLanguage = SUBLANG_CHINESE_HONGKONG) or
                      (SubLanguage = SUBLANG_CHINESE_MACAU) then
                MessageLanguage := ilChineseTraditional;
            end;
          LANG_KOREAN: MessageLanguage := ilKorean;
        end;
        if MessageLanguage <> ilEnglish then
          CheckUpdatePanelMessage(Ini, 'Language', 0, 1,
            LFmtMessage(MessageLanguage, SUpdatePanelLanguageAvailable, ['toptions-language']), BannerBlue, True);
      end;
      { if FormatDateTime('yyyymm', Date) = '202604' then
        CheckUpdatePanelMessage(Ini, 'Ideas202604', 0, 1,
          LFmtMessage(SUpdatePanelIdeasBoardOpen, ['ideas']), BannerBlue, True); }
      const LicenseState = GetLicenseState;
      if LicenseState = lsExpiredButUpdated then begin
        { Complain twice per day }
        const CurrentHourAsInt = FormatDateTime('yyyymmddhh', Now).ToInteger;
        const WarnAgainHourAsInt = FormatDateTime('yyyymmddhh', IncHour(Now, 12)).ToInteger;
        CheckUpdatePanelMessage(Ini, 'Purchase.ExpiredButUpdated', 0, CurrentHourAsInt, WarnAgainHourAsInt, { Also see UpdateUpdatePanel }
          LFmtMessage(SUpdatePanelRunningAfterEntitlementEnded, ['hpurchase', 'hunregister', 'fexit']), BannerRed, True);
      end else if LicenseState in [lsExpiring, lsExpired] then begin
        { Warn about expiry, once per week }
        const CurrentDateAsInt = FormatDateTime('yyyymmdd', Date).ToInteger;
        const WarnAgainDateAsInt = FormatDateTime('yyyymmdd', IncDay(Date, 7)).ToInteger;
        const Msg = LFmtMessage(IfThen(LicenseState = lsExpiring, SUpdatePanelEntitlementEndingSoon, SUpdatePanelEntitlementEnded), ['hpurchase']);
        CheckUpdatePanelMessage(Ini, 'Purchase.Renew', 0, CurrentDateAsInt, WarnAgainDateAsInt, { Also see UpdateUpdatePanel }
          Msg, BannerOrange, True);
      end else if LicenseState = lsNotLicensed then begin
        { Ask about current commercial use, once per six months }
        const CurrentDateAsInt = FormatDateTime('yyyymmdd', Date).ToInteger;
        const AskAgainDateAsInt = FormatDateTime('yyyymmdd', IncDay(IncMonth(Date, 6), -1)).ToInteger; { Also see HUnregisterClick }
        CheckUpdatePanelMessage(Ini, 'Purchase', 0, CurrentDateAsInt, AskAgainDateAsInt, { Also see UpdateUpdatePanel and HUnregisterClick }
          LFmtMessage(SUpdatePanelUsingCommercially, ['hpurchase']), BannerBlue, True);
      end;
      FUpdatePanelMessages.Add(TUpdatePanelMessage.Create('Do not use this preview to build installers you will use in production.', '', 0, BannerRed, False));
      UpdateUpdatePanel;

      { Debug options }
      FOptions.ShowCaretPosition := Ini.ReadBool('Options', 'ShowCaretPosition', False);
      if FOptions.ShowCaretPosition then begin
        StatusBar.Panels[spCaretPos].Width := 4 * StatusBar.Panels[spCaretPos].Width;
        StatusBar.Panels[spCaretPos].Alignment := taLeftJustify;
      end;

      SyncEditorOptions;
      UpdateNewMainFileButtons;
      UpdateKeyMapping;
      UpdateFindRegExUI;

      { Window state }
      LoadWindowState(Self, 'State', Ini);
      { Note: Don't call UpdateStatusPanelHeight here since it clips to the
        current form height, which hasn't been finalized yet }

      { StatusPanel height and navigator visibility }
      StatusPanel.Height := ToCurrentPPI(Ini.ReadInteger('State', 'StatusPanelHeight',
        (10 * FromCurrentPPI(DebugOutputList.ItemHeight) + 4) + FromCurrentPPI(OutputTabSet.Height)));
      SyncNavigatorOptions;
      SetNavigatorVisible(Ini.ReadBool('Options', 'ShowNavigator', True));

      { Minimap visibility }
      SyncMinimapOptions;
      SetMinimapVisible(Ini.ReadBool('Options', 'ShowMinimap', True));

      { Inspector widths and visibility }
      SyncInspectorOptions;
      InspectorPanel.Width := ToCurrentPPI(Ini.ReadInteger('State', 'InspectorWidth', 400));
      FInspector.DividerWidth := ToCurrentPPI(Ini.ReadInteger('State', 'InspectorDividerWidth', 200));
      SetInspectorVisible(Ini.ReadBool('Options', 'ShowInspector', True)); { This doesn't call UpdateInspectorPanelWidth yet, for the reasons explained above. Also see FormShow. }
    finally
      Ini.Free;
    end;
    FOptionsLoaded := True;
  end;

  procedure ReadAndApplyLanguage;
  begin
    const Ini = TConfigIniFile.Create;
    try
      const I = Ini.ReadInteger('Options', 'Language', Ord(GetDefaultLanguage));
      if (I >= 0) and (I <= Ord(High(TIDELanguage))) then
        FOptions.Language := TIDELanguage(I);
    finally
      Ini.Free
    end;
    if CommandLineLanguageSet then
      InitLocalization(CommandLineLanguage)
    else
      InitLocalization(FOptions.Language);
  end;

  procedure ReadAndApplyTheme;
  begin
    const Ini = TConfigIniFile.Create;
    try
      const I = Ini.ReadInteger('Options', 'ThemeType', Ord(GetDefaultThemeType));
      if (I >= 0) and (I <= Ord(High(TThemeType))) then
        FOptions.ThemeType := TThemeType(I);
    finally
      Ini.Free
    end;
    UpdateTheme;
  end;

var
  NewItem: TMenuItem;
  PopupMenu: TPopupMenu;
  Memo: TIDEScintEdit;
begin
  inherited;

  { Uncloak before any startup message box or task dialog is shown, otherwise it
    would inherit the main form's cloak and stay invisible while its modal loop
    prevents AppOnIdle from uncloaking }
  SetMessageBoxCallbackFunc(MessageBoxCallback, NativeInt(Self));

  {$IFNDEF STATICCOMPILER}
  FCompilerVersion := ISDllGetVersion;
  {$ELSE}
  FCompilerVersion := ISGetVersion;
  {$ENDIF}

  FModifiedAnySinceLastCompile := True;

  ReadAndApplyLanguage;
  LocalizeComponent(Self);
  InitFormFont(Self);
  FinishLocalization;

  FHighContrastActive := HighContrastActive; { Just checking once at startup }
  if FHighContrastActive then begin
    { If UseVisualStyle is False (LWS_USEVISUALSTYLE is off) the regular text of the label does not
      follow any high contrast theme but stays black instead, which is likely to be invisible.
      Setting it to True makes all text (regular and link) to get the COLOR_HOTLIGHT color. }
    UpdateLinkLabel.UseVisualStyle := True;
    { COLOR_WINDOW is documented as the associated background color of COLOR_HOTLIGHT }
    UpdatePanel.Color := clWindow;
    { UpdateTheme does not set Font.Color in this case, so re-add seFont }
    InspectorFilterEdit.StyleElements := InspectorFilterEdit.StyleElements + [seFont];
    NavigatorComboBox.StyleElements := NavigatorComboBox.StyleElements + [seFont];
    NavigatorComboBox2.StyleElements := NavigatorComboBox2.StyleElements + [seFont];
  end;

  { For some reason, if AutoScroll=False is set on the form Delphi ignores the
    'poDefault' Position setting }
  AutoScroll := False;

  { Append the shortcut key text to the Edit items. Don't actually set the
    ShortCut property because we don't want the key combinations having an
    effect when Memo doesn't have the focus. }
  SetFakeShortCut(EUndo, Ord('Z'), [ssCtrl]);
  SetFakeShortCut(ERedo, Ord('Y'), [ssCtrl]);
  SetFakeShortCut(ECut, Ord('X'), [ssCtrl]);
  SetFakeShortCut(ECopy, Ord('C'), [ssCtrl]);
  SetFakeShortCut(EPaste, Ord('V'), [ssCtrl]);
  SetFakeShortCut(ESelectAll, Ord('A'), [ssCtrl]);
  SetFakeShortCut(EDelete, VK_DELETE, []);
  { VZoom*: See FinishLocalization }
  { Use fake Esc shortcut for Stop Compile so it doesn't conflict with the
    editor's autocompletion list }
  SetFakeShortCut(BStopCompile, VK_ESCAPE, []);
  { Use fake Ctrl+F4 shortcut for VCloseCurrentTab2 because VCloseCurrentTab
    already has the real one }
  SetFakeShortCut(VCloseCurrentTab2, VK_F4, [ssCtrl]);
  { Use fake Ctrl+C and Ctrl+A shortcuts for OutputListPopupMenu's items so they
    don't conflict with the editor which also uses fake shortcuts for these }
  SetFakeShortCut(POutputListCopy, Ord('C'), [ssCtrl]);
  SetFakeShortCut(POutputListSelectAll, Ord('A'), [ssCtrl]);
  { Set real shortcut on TOptions which can't be set at design time }
  TOptions.ShortCut := ShortCut(VK_OEM_COMMA, [ssCtrl]);
  { F1 is handled by the memos and by the inspector }
  SetFakeShortCut(HDoc, VK_F1, []);
  SetFakeShortCut(PInspectorHelp, VK_F1, []);
  { Ctrl+Del is handled by the inspector }
  SetFakeShortCut(PInspectorRemove, VK_DELETE, [ssCtrl]);
  { Use fake Ctrl+G shortcut for PInspectorGoTo because EGotoLine already has
    the real one }
  SetFakeShortCut(PInspectorGoTo, Ord('G'), [ssCtrl]);
  { Fake shortcuts using OEM keys should be set just-in-time in UpdateMenuHelper,
    so do not add those here }

  PopupMenu := TMainFormPopupMenu.Create(Self, EMenu);

  FMemosStyler := TInnoSetupStyler.Create(Self);
  const ISPPIsInstalled = ISPPInstalled;
  FMemosStyler.ISPPInstalled := ISPPIsInstalled;
  InitializeFunctionDefinitions;
  InitializeWordLists(ISPPIsInstalled);

  FTheme := TTheme.Create;
  InitFormThemeInit(FTheme);
  MemosTabSet.Theme := FTheme;
  OutputTabSet.Theme := FTheme;

  TToolBarAccessibility.Create(ToolBar);
  ToolBarPanel.ParentBackground := False;
  UpdatePanel.ParentBackground := False;
  UpdatePanelDonateBitBtn.Hint := RemoveAccelChar(HDonate.Caption);

  FMemos := TList<TIDEScintEdit>.Create;
  FMainMemo := InitializeMainMemo(TIDEScintFileEdit.Create(Self), PopupMenu);
  FMemos.Add(FMainMemo);
  FPreprocessorOutputMemo := InitializeNonFileMemo(TIDEScintEdit.Create(Self), PopupMenu);
  FMemos.Add(FPreprocessorOutputMemo);
  for var I := FMemos.Count to MaxMemos-1 do
    FMemos.Add(InitializeFileMemo(TIDEScintFileEdit.Create(Self), PopupMenu));
  FFileMemos := TList<TIDEScintFileEdit>.Create;
  for Memo in FMemos do
    if Memo is TIDEScintFileEdit then
      FFileMemos.Add(TIDEScintFileEdit(Memo));
  FHiddenFiles := TStringList.Create(dupError, True, False);
  FHiddenFiles.UseLocale := False;
  FActiveMemo := FMainMemo;
  FActiveMemo.Visible := True;
  ActiveControl := FActiveMemo;
  FErrorMemo := FMainMemo;
  FStepMemo := FMainMemo;
  UpdateMarginsAndSquigglyAndCaretWidths;

  FLiveScriptObjectFactories := TObjectDictionary<TScintEdit, TLiveScriptObjectFactory>.Create([doOwnsValues]);
  for Memo in FMemos do
    FLiveScriptObjectFactories.Add(Memo, TLiveScriptObjectFactory.Create(Memo, FMemosStyler));

  CreateInspector;
  UpdateInspectorHeaderPanelLayout;
  TWinControlMSAANameHook.Create(InspectorFilterEdit, InspectorFilterEdit.TextHint);
  InspectorPopupMenuBitBtn.Hint := InspectorPopupMenuBitBtn.Caption;

  TWinControlMSAANameHook.Create(NavigatorComboBox, NavigatorComboBox.Hint);
  TWinControlMSAANameHook.Create(NavigatorComboBox2, NavigatorComboBox2.Hint);
  CreateNavigator; { Also hooks and must be after previous calls }

  CreateMinimap;
  TWinControlMSAANameHook.Create(FMinimap, RemoveAccelChar(VMinimap.Caption));

  FMemosStyler.Theme := FTheme;

  MemosTabSet.PopupMenu := TMainFormPopupMenu.Create(Self, MemosTabSetPopupMenu);
  FFirstTabSelectShortCut := ShortCut(Ord('1'), [ssCtrl]);
  FLastTabSelectShortCut := ShortCut(Ord('9'), [ssCtrl]);

  FNavStacks := TIDEScintEditNavStacks.Create;
  UpdateNavigationButtons;
  FCurrentNavItem.Clear;

  BackNavButton.Style := tbsDropDown;
  BackNavButton.DropdownMenu := TMainFormPopupMenu.Create(Self, NavPopupMenu);

  PopupMenu := TMainFormPopupMenu.Create(Self, OutputListPopupMenu);

  CompilerOutputList.PopupMenu := PopupMenu;
  DebugOutputList.PopupMenu := PopupMenu;
  DebugCallStackList.PopupMenu := PopupMenu;
  FindResultsList.PopupMenu := PopupMenu;

  UpdateOutputTabSetListsItemHeightAndDebugTimeWidth;

  Application.HintShortPause := 0;
  Application.OnException := AppOnException;
  Application.OnActivate := AppOnActivate;
  Application.OnIdle := AppOnIdle;

  FMRUMainFilesList := TStringList.Create;
  for var I := 0 to High(FMRUMainFilesMenuItems) do begin
    NewItem := TMenuItem.Create(Self);
    NewItem.OnClick := FMRUClick;
    FRecent.Insert(I, NewItem);
    FMRUMainFilesMenuItems[I] := NewItem;
  end;
  FMRUParametersList := TStringList.Create;

  FSignTools := TStringList.Create;
  FFindResults := TFindResults.Create;

  FIncludedFiles := TIncludedFiles.Create;
  UpdatePreprocMemos;

  FDebugTarget := dtSetup;
  UpdateTargetMenuItems;

  ReadLicense;
  UpdateCaption;

  FMenuDarkBackgroundBrush := TBrush.Create;
  FMenuDarkHotOrSelectedBrush := TBrush.Create;

  LightToolbarVirtualImageList.AutoFill := True;
  ThemedMarkersAndACVirtualImageList.AutoFill := True;

  UpdateThemeData(True);

  FMenuBitmaps := TMenuBitmaps.Create;
  FMenuBitmapsSize.cx := 0;
  FMenuBitmapsSize.cy := 0;

  FKeyMappedMenus := TKeyMappedMenus.Create;

  FCallTipState.MaxCallTips := 1; { Just like SciTE 5.50 }

  FUpdatePanelMessages := TUpdatePanelMessages.Create;

  if CommandLineCompile then begin
    ReadAndApplyTheme;
    ReadSignTools(FSignTools);
    PostMessage(Handle, WM_StartCommandLineCompile, 0, 0)
  end else if CommandLineWizard then begin
    { Stop Delphi from showing the compiler form }
    Application.ShowMainForm := False;
    { Show wizard form later }
    ReadAndApplyTheme;
    PostMessage(Handle, WM_StartCommandLineWizard, 0, 0);
  end else begin
    ReadAndApplyConfig;
    ReadAndApplyTheme;
    ReadSignTools(FSignTools);
    PostMessage(Handle, WM_StartNormally, 0, 0);
  end;
end;

destructor TMainForm.Destroy;

  procedure SaveConfig;
  var
    Ini: TConfigIniFile;
  begin
    Ini := TConfigIniFile.Create;
    try
      { Theme state - can change without opening the options }
      Ini.WriteInteger('Options', 'ThemeType', Ord(FOptions.ThemeType));  { Also see TOptionsClick }

      { Menu check boxes state }
      Ini.WriteBool('Options', 'ShowToolbar', ToolbarPanel.Visible);
      Ini.WriteBool('Options', 'ShowStatusBar', StatusBar.Visible);
      Ini.WriteBool('Options', 'ShowNavigator', NavigatorPanel.Visible);
      Ini.WriteBool('Options', 'ShowMinimap', FMinimap.Visible);
      Ini.WriteBool('Options', 'ShowInspector', InspectorPanel.Visible);
      Ini.WriteBool('Options', 'LowPriorityDuringCompile', FOptions.LowPriorityDuringCompile);

      { Window state }
      SaveWindowState(Self, 'State', Ini);
      Ini.WriteInteger('State', 'StatusPanelHeight', FromCurrentPPI(StatusPanel.Height));
      Ini.WriteInteger('State', 'InspectorWidth', FromCurrentPPI(InspectorPanel.Width));
      Ini.WriteInteger('State', 'InspectorDividerWidth', FromCurrentPPI(FInspector.DividerWidth));

      { Zoom state }
      Ini.WriteInteger('Options', 'Zoom', FMainMemo.Zoom); { Only saves the main memo's zoom }
    finally
      Ini.Free;
    end;
  end;

begin
  SetMessageBoxCallbackFunc(nil, 0);

  UpdateThemeData(False);

  Application.OnActivate := nil;
  Application.OnIdle := nil;

  if FOptionsLoaded and not (CommandLineCompile or CommandLineWizard) then
    SaveConfig;

  if FDevMode <> 0 then
    GlobalFree(FDevMode);
  if FDevNames <> 0 then
    GlobalFree(FDevNames);

  FUpdatePanelMessages.Free;
  FInspector.Free;
  FNavigator.Free;
  FNavStacks.Free;
  FKeyMappedMenus.Free;
  FMenuBitmaps.Free;
  FMenuDarkBackgroundBrush.Free;
  FMenuDarkHotOrSelectedBrush.Free;
  FTheme.Free;
  DestroyDebugInfo;
  FIncludedFiles.Free;
  FFindResults.Free;
  FSignTools.Free;
  FMRUParametersList.Free;
  FMRUMainFilesList.Free;
  TLiveScriptObjectFactory.ReleaseAndNil(FAutoCompleteAndCallTipsLiveCodeSection);
  FLiveScriptObjectFactories.Free;
  FFileMemos.Free;
  FHiddenFiles.Free;
  FMemos.Free;

  inherited;
end;

function TMainForm.GetBorderStyle: TFormBorderStyle;
begin
  Result := inherited BorderStyle;
end;

function TMainForm.GetMainFilename: String;
begin
  Result := FMainMemo.Filename;
end;

function TMainForm.GetMainBaseDir: String;
{ Returns '' for an unsaved script }
begin
  Result := PathExtractDir(GetMainFilename);
end;

function TMainForm.GetSignTools: TStringList;
begin
  Result := FSignTools;
end;

procedure TMainForm.SetBorderStyle(Value: TFormBorderStyle);
begin
  { Hack: To stop the Delphi IDE from adding Explicit* properties to the .dfm
    file every time the unit is saved, we set BorderStyle=bsNone on the form.
    At run-time, ignore that setting so that BorderStyle stays at the default
    value, bsSizeable.
    It would be simpler to change BorderStyle from bsNone to bsSizeable in the
    form's constructor, but it doesn't quite work: when a form's handle is
    created while BorderStyle=bsNone, Position=poDefault behaves like
    poDefaultPosOnly (see TCustomForm.CreateParams). }

  if Value <> bsNone then
    inherited BorderStyle := Value;
end;

class procedure TMainForm.AppOnGetActiveFormHandle(var AHandle: HWND);
begin
  { As of Delphi 11.3, the default code in TApplication.GetActiveFormHandle
    (which runs after this handler) calls GetActiveWindow, and if that returns
    0, it calls GetLastActivePopup(Application.Handle).
    The problem is that when the application isn't in the foreground,
    GetActiveWindow returns 0, and when MainFormOnTaskBar=True, the
    GetLastActivePopup call normally just returns Application.Handle (since
    there are no popups owned by the application window).
    So if the application calls Application.MessageBox while it isn't in the
    foreground, that message box will be owned by Application.Handle, not by
    the last-active window as it should be. That can lead to the message box
    falling behind the main form in z-order.
    To rectify that, when no window is active and MainFormOnTaskBar=True, we
    fall back to returning the handle of the main form's last active popup,
    which is the window that would be activated if the main form's taskbar
    button were clicked. (If Application.Handle is active, we treat that the
    same as no active window because Application.Handle shouldn't be the owner
    of any windows when MainFormOnTaskBar=True.)
    If there is no assigned main form or if MainFormOnTaskBar=False, then we
    fall back to the default handling. }

  if Application.MainFormOnTaskBar then begin
    AHandle := GetActiveWindow;
    if ((AHandle = 0) or (AHandle = Application.Handle)) and
       Assigned(Application.MainForm) and
       Application.MainForm.HandleAllocated then
      AHandle := GetLastActivePopup(Application.MainFormHandle);
  end;
end;

procedure TMainForm.FormShow(Sender: TObject);
begin
  { Having AutoSize on True in the .dfm doesn't trigger auto sizing (for
    toolbar wrapping) during form creation. A delay until the form shows is
    needed to make it work. }
  ToolBarPanel.AutoSize := True;

  { The form's width is final now, except when maximized: the maximize
    happens right after this event and fires FormResize with the final
    width }
  FAllowUpdateInspectorPanelWidth := True;
  if InspectorPanel.Visible and (WindowState <> wsMaximized) then
    UpdateInspectorPanelWidth(InspectorPanel.Width);
end;

procedure TMainForm.FormAfterMonitorDpiChanged(Sender: TObject; OldDPI,
  NewDPI: Integer);
begin
  UpdateImages;
  UpdateMarginsAndAutoCompleteIcons;
  UpdateMarginsAndSquigglyAndCaretWidths;
  UpdateOutputTabSetListsItemHeightAndDebugTimeWidth;
  UpdateAddedLinesScrollWidth(CompilerOutputList, alpNone, 0);
  UpdateAddedLinesScrollWidth(DebugOutputList, alpTimestamp, FDebugLogListTimestampsWidth);
  UpdateAddedLinesScrollWidth(DebugCallStackList, alpCountdown, 0);
  UpdateFindResultsListScrollWidth;
  UpdateStatusPanelHeight(StatusPanel.Height);
  UpdateInspectorPanelWidth(InspectorPanel.Width);
  UpdateInspectorHeaderPanelLayout; { Also calls UpdateNavigatorPanelLayout }
  if InspectorNoteText.Visible then
    InspectorNoteText.AdjustHeight;
end;

procedure TMainForm.FormCloseQuery(Sender: TObject;
  var CanClose: Boolean);
begin
  if IsWindowEnabled(Handle) then
    CanClose := ConfirmCloseFile(True) and
      ((RichEditForm = nil) or RichEditForm.ConfirmCloseFile)
  else
    { CloseQuery is also called by the VCL when a WM_QUERYENDSESSION message
      is received. Don't display message box if a modal dialog is already
      displayed. }
    CanClose := False;
end;

procedure TMainForm.FormKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);

  procedure AddControlToArray(const ControlToAdd, RegionControl: TWinControl;
    var Controls, RegionControls: TArray<TWinControl>; var NControls: NativeInt);
  begin
    Inc(NControls);
    SetLength(Controls, NControls);
    SetLength(RegionControls, NControls);
    Controls[NControls-1] := ControlToAdd;
    RegionControls[NControls-1] := RegionControl;
  end;

  function ShouldFocusActiveMemo(const AShortCut: TShortCut): Boolean;
  begin
    if AShortCut = VK_ESCAPE then begin
      if (ActiveControl = NavigatorComboBox) or (ActiveControl = NavigatorComboBox2) then
        Result := True { Returns to the memo even with the list open, just like VSCode }
      else if ActiveControl = InspectorFilterEdit then
        Result := InspectorFilterEdit.Text = '' { Otherwise Esc clears the filter }
      else if FInspector.JvInspector.ContainsControl(ActiveControl) then
        Result := (ActiveControl = FInspector.JvInspector) or
          FInspector.JvInspector.EditorActiveWithNothingToUndo { Otherwise Esc restores the value in the in-place editor }
      else
        Result := UpdatePanel.ContainsControl(ActiveControl) or
                  InspectorHeaderPanel.ContainsControl(ActiveControl) or
                  (ActiveControl = CompilerOutputList) or (ActiveControl = DebugOutputList) or
                  (ActiveControl = DebugCallStackList) or (ActiveControl = FindResultsList);
    end else if AShortCut = VK_RETURN then begin
      { Only the navigator comboboxes, and only with the list closed: with it open
        the combobox needs Enter to accept the pick, and then IDE.Navigator will
        move focus itself }
      Result := ((ActiveControl = NavigatorComboBox) and not NavigatorComboBox.DroppedDown) or
                ((ActiveControl = NavigatorComboBox2) and not NavigatorComboBox2.DroppedDown);
    end else
      Result := False;
  end;

begin
  var AShortCut := ShortCut(Key, Shift);
  if (AShortCut = VK_ESCAPE) and BStopCompile.Enabled then begin
    Key := 0; { Intentionally only done when BStopCompile is enabled to allow the memo to process it instead }
    BStopCompileClick(Self)
  end else if ShouldFocusActiveMemo(AShortCut) then begin
    Key := 0;
    ActiveControl := FActiveMemo;
  end else if (AShortCut = FBackNavButtonShortCut) or
              ((FBackNavButtonShortCut2 <> 0) and (AShortCut = FBackNavButtonShortCut2)) then begin
    Key := 0;
    if BackNavButton.Enabled then
      BackNavButtonClick(Self);
  end else if (AShortCut = FForwardNavButtonShortCut) or
              ((FForwardNavButtonShortCut2 <> 0) and (AShortCut = FForwardNavButtonShortCut2)) then begin
    Key := 0;
    if ForwardNavButton.Enabled then
      ForwardNavButtonClick(Self);
  end else if (AShortCut >= FFirstTabSelectShortCut) and (AShortCut <= FLastTabSelectShortCut) then begin
    Key := 0;
    if MemosTabSet.Visible then begin
      var TabIndex := AShortCut - FFirstTabSelectShortCut;
      if TabIndex < 8 then begin
        if TabIndex < MemosTabSet.Tabs.Count then
          MemosTabSet.TabIndex := TabIndex;
      end else { Ctrl+9 = Select last tab }
        MemosTabSet.TabIndex := MemosTabSet.Tabs.Count-1;
    end;
  end else if AShortCut = FCompileShortCut2 then begin
    Key := 0;
    if BCompile.Enabled then
      BCompileClick(Self);
  end else if (Key = Ord('W')) and (Shift * [ssShift, ssAlt, ssCtrl] = [ssCtrl]) then begin
    Key := 0;
    UpdateViewMenu(VMenu); { VCloseCurrentTab.Enabled is not kept updated }
    if VCloseCurrentTab.Enabled then
      VCloseCurrentTabClick(Self);
  end else if ((Key = VK_OEM_1) or (Key = VK_OEM_PERIOD)) and
              (Shift * [ssShift, ssAlt, ssCtrl] = [ssShift, ssCtrl]) then begin
    { Ctrl+Shift+; = Focus and Ctrl+Shift+. = Focus and select, just like VSCode }
    const OpenDropDown = Key = VK_OEM_PERIOD;
    Key := 0;
    FocusNavigator(OpenDropDown);
  end else if (Key = VK_F6) and not (ssAlt in Shift) then begin
    { Move focus between the active memo, the inspector, the active bottom
      pane, the active banner, and the navigator, backward if Shift is held }
    Key := 0;

    { First get the list of controls to toggle between, only one per 'major region':
      https://learn.microsoft.com/en-us/windows/apps/design/accessibility/keyboard-accessibility#optimize-for-f6 }
    var Controls: TArray<TWinControl> := [FActiveMemo];
    var RegionControls: TArray<TWinControl> := [FActiveMemo];
    var NControls: NativeInt := Length(Controls); { Explicit type for Delphi 10.4 }
    if InspectorPanel.Visible then
      AddControlToArray(FInspector.JvInspector, InspectorPanel, Controls, RegionControls, NControls);
    if StatusPanel.Visible then begin
      var ControlToAdd: TWinControl := nil;
      case OutputTabSet.TabIndex of
        tiCompilerOutput: ControlToAdd := CompilerOutputList;
        tiDebugOutput: ControlToAdd := DebugOutputList;
        tiDebugCallStack: ControlToAdd := DebugCallStackList;
        tiFindResults: ControlToAdd := FindResultsList;
      end;
      if ControlToAdd <> nil then
        AddControlToArray(ControlToAdd, StatusPanel, Controls, RegionControls, NControls);
    end;
    if UpdatePanel.Visible then begin
      if UpdateLinkLabel.TabStop then
        AddControlToArray(UpdateLinkLabel, UpdatePanel, Controls, RegionControls, NControls)
      else
        AddControlToArray(UpdatePanelDonateBitBtn, UpdatePanel, Controls, RegionControls, NControls);
    end;
    if NavigatorPanel.Visible then
      AddControlToArray(NavigatorComboBox, NavigatorPanel, Controls, RegionControls, NControls);

    { Show focus rectangles if they're hidden }
    SendMessage(Handle, WM_CHANGEUISTATE, UIS_CLEAR or (UISF_HIDEFOCUS shl 16), 0);

    { Now move focus to next or previous }
    if NControls > 1 then begin
      const Delta = IfThen(ssShift in Shift, -1, 1);
      for var I := 0 to NControls-1 do begin
        if RegionControls[I].ContainsControl(ActiveControl) then begin
          ActiveControl := Controls[(I+Delta+NControls) mod NControls];
          Exit;
        end;
      end;
    end;

    { Didn't move }
    if ActiveControl <> FActiveMemo then
      ActiveControl := FActiveMemo;
  end;
end;

procedure TMainForm.MemoKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  if (Key in [VK_LEFT, VK_RIGHT, VK_UP, VK_DOWN, VK_HOME, VK_END]) then begin
    var Memo := Sender as TIDEScintEdit;
     { Make sure we don't break the special rectangular select shortcuts }
    if Shift * [ssShift, ssAlt, ssCtrl] <> Memo.GetRectExtendShiftState then begin
      if Memo.SelectionMode in [ssmRectangular, ssmThinRectangular] then begin
         { Allow left/right/etc. navigation with rectangular selection, see
           https://sourceforge.net/p/scintilla/feature-requests/1275/ and
           https://sourceforge.net/p/scintilla/bugs/2412/#cb37
           Notepad++ calls this "Enable Column Selection to Multi-editing" which
           is on by default and in VSCode and VS it's also on by default. }
        Memo.SelectionMode := ssmStream;
      end;
    end;
    { Key is not cleared to allow Scintilla to do the actual handling }
  end;

  if (Key = VK_F1) and (Shift * [ssShift, ssAlt, ssCtrl] = []) then begin
    Key := 0;
    ShowHelp(FActiveMemo.WordAtCaret);
  end else if ((Key = Ord('V')) and (Shift * [ssShift, ssAlt, ssCtrl] = [ssCtrl])) or
              ((Key = VK_INSERT) and (Shift * [ssShift, ssAlt, ssCtrl] = [ssShift])) then begin
    if FActiveMemo.CanPaste then
      if MultipleSelectionPasteFromClipboard(FActiveMemo) then
        Key := 0;
  end else if (Key = VK_SPACE) and (Shift * [ssShift, ssAlt, ssCtrl] = [ssShift, ssCtrl]) then begin
    Key := 0;
    CallTipsHandleCtrlSpace(FActiveMemo);
  end else begin
    var AShortCut := ShortCut(Key, Shift);
    { Check if the memo keymap wants us to handle the shortcut but first check
      the menu keymap didn't already claim the same shortcut. Other shortcuts
      (which are always same and not set by the menu keymap) are assumed to
      never conflict. }
    if not FKeyMappedMenus.ContainsKey(AShortCut) then begin
      var ComplexCommand := FActiveMemo.GetComplexCommand(AShortCut);
      if ComplexCommand <> ccNone then begin
        if Key <> VK_ESCAPE then { Allow Scintilla to see Esc }
          Key := 0;
        case ComplexCommand of
          ccSelectNextOccurrence:
            ESelectNextOccurrenceClick(Self);
          ccSelectAllOccurrences:
            ESelectAllOccurrencesClick(Self);
          ccSelectAllFindMatches:
            ESelectAllFindMatchesClick(Self);
          ccFoldLine:
            EFoldOrUnfoldLineClick(EFoldLine);
          ccUnfoldLine:
            EFoldOrUnfoldLineClick(EUnfoldLine);
          ccSimplifySelection:
            SimplifySelection(FActiveMemo);
          ccToggleLinesComment:
            EToggleLinesCommentClick(Self); //GetComplexCommand already checked ReadOnly for us
          ccAddCursorUp, ccAddCursorDown:
            AddCursorUpOrDown(FActiveMemo, ComplexCommand = ccAddCursorUp);
          ccBraceMatch:
            EBraceMatchClick(Self);
          ccAddCursorsToLineEnds:
            AddCursorsToLineEnds(FActiveMemo);
          else
            raise Exception.Create('Unknown ComplexCommand');
        end;
      end;
    end;
  end;
end;

procedure TMainForm.MemoKeyPress(Sender: TObject; var Key: Char);
begin
  if ((Key = #9) or (Key = ' ')) and (GetKeyState(VK_CONTROL) < 0) then begin
    { About #9, as Wikipedia explains: "The most known and common tab is a
      horizontal tabulation <..> and may be referred to as Ctrl+I." Ctrl+I is
      (just like in Visual Studio Code) our alternative code completion character
      because Ctrl+Space is used by the Chinese IME and Alt+Right is used for the
      forward button. So that's why we handle #9 here. Doesn't mean Ctrl+Tab
      doesn't work: it doesn't trigger KeyPress, even if it wasn't a menu
      shortcut for Next Tab (which it is). }
    InitiateAutoComplete(FActiveMemo, #0);
    Key := #0;
  end else if (Key <= #31) or (Key = #127) then begin
    { Prevent "control characters" from being entered in text. Don't need to be
      concerned about #9 or #10 or #13 etc here. Based on Notepad++'s WM_CHAR
      handling in ScintillaEditView.cpp.
      Also don't need to be concerned about shortcuts like Ctrl+Shift+- which
      equals #31. }
    Key := #0
  end;
end;

procedure TMainForm.AlignControls(AControl: TControl; var Rect: TRect);
begin
  { While the form aligns its controls, VCL delays the wrapping of the toolbar.
    So set the panel's width first: this gives the panel its final height before
    the form places the controls below it. }
  if ToolBarPanel <> nil then
    ToolBarPanel.Width := Rect.Width;
  inherited;
end;

procedure TMainForm.FormResize(Sender: TObject);
begin
  { Make sure the status panel's height is decreased if necessary in response
    to the form's height decreasing }
  if StatusPanel.Visible then
    UpdateStatusPanelHeight(StatusPanel.Height);
  { Same for the inspector's width in response to the form's width decreasing,
    once FormShow allowed it. StatusPanel doesn't need this because it always
    starts invisible. }
  if InspectorPanel.Visible and FAllowUpdateInspectorPanelWidth then
    UpdateInspectorPanelWidth(InspectorPanel.Width);
end;

procedure TMainForm.WndProc(var Message: TMessage);
begin
  { Without this, the status bar's owner drawn panels sometimes get corrupted and show
    menu items instead. See:
    http://groups.google.com/group/borland.public.delphi.vcl.components.using/browse_thread/thread/e4cb6c3444c70714 }
  with Message do
    case Msg of
      WM_DRAWITEM:
        with PDrawItemStruct(Message.LParam)^ do
          if (CtlType = ODT_MENU) and not IsMenu(hwndItem) then
            CtlType := ODT_STATIC;
    end;
  inherited
end;

function TMainForm.IsShortCut(var Message: TWMKey): Boolean;
begin
  { Key messages are forwarded by the VCL to the main form for ShortCut
    processing. In Delphi 5+, however, this happens even when a TFindDialog
    is active, causing Ctrl+V/Esc/etc. to be intercepted by the main form.
    Work around this by always returning False when not Active. }
  if not Active then
    Exit(False);

  { The inspector handles F4 itself, except Alt+F4 }
  if (Message.CharCode = VK_F4) and
     not (ssAlt in KeyDataToShiftState(Message.KeyData)) and
     FInspector.JvInspector.ContainsControl(ActiveControl) then
    Exit(False);

  { The navigator's comboboxes handle F4 themselves, except Alt+F4 }
  if (Message.CharCode = VK_F4) and
     not (ssAlt in KeyDataToShiftState(Message.KeyData)) and
     ((ActiveControl = NavigatorComboBox) or (ActiveControl = NavigatorComboBox2)) then
    Exit(False);

  { If EFindRegEx uses Alt+R as the shortcut just like VSCode then also handle it like VSCode:
    when the memo does not have the focus open the Run menu (also Alt+R) instead. Only done
    here for the key: a mouse click on the menu item must always toggle }
  const AltR = ShortCut(Ord('R'), [ssAlt]);
  if (EFindRegEx.ShortCut = AltR) and
     (ShortCut(Message.CharCode, KeyDataToShiftState(Message.KeyData)) = AltR) and
     not FActiveMemo.Focused then begin
    SendMessage(Handle, WM_SYSCOMMAND, SC_KEYMENU, Ord('r')); { Just beeps if no menu uses R, which is ok }
    Exit(True);
  end;

  Result := inherited;
end;

procedure TMainForm.FinishLocalization;
begin
  { LocalizeComponent translated every property, but some still contain an
    unfilled %1 etc., which we now replace }
  NewMainFileButton.Hint := LFmtMessage(NewMainFileButton.Hint, [NewShortCutToText(FNewMainFile.ShortCut)]);
  OpenMainFileButton.Hint := LFmtMessage(OpenMainFileButton.Hint, [NewShortCutToText(FOpenMainFile.ShortCut)]);
  SaveButton.Hint := LFmtMessage(SaveButton.Hint, [NewShortCutToText(FSave.ShortCut)]);
  StopCompileButton.Hint := LFmtMessage(StopCompileButton.Hint, [NewShortCutToText(ShortCut(VK_ESCAPE, []))]);
  TargetSetupButton.Hint := LFmtMessage(TargetSetupButton.Hint, [NewShortCutToText(RTargetSetup.ShortCut)]);
  TargetUninstallButton.Hint := LFmtMessage(TargetUninstallButton.Hint, [NewShortCutToText(RTargetUninstall.ShortCut)]);
  HelpButton.Hint := LFmtMessage(HelpButton.Hint, [NewShortCutToText(ShortCut(VK_F1, []))]);
  TFilesDesigner.Caption := LFmtMessage(TFilesDesigner.Caption, ['[F&iles]']);
  TRegistryDesigner.Caption := LFmtMessage(TRegistryDesigner.Caption, ['[&Registry]']);
  TMsgBoxDesigner.Caption := LFmtMessage(TMsgBoxDesigner.Caption, ['&MsgBox/TaskDialogMsgBox']);
  { These are not set in the .dfm because that would duplicate a message,
    one with and one without the accel char }
  PauseButton.Hint := RemoveAccelChar(RPause.Caption);
  UpdatePanelDonateBitBtn.Caption := RemoveAccelChar(HDonate.Caption);
  OutputTabSet.Tabs[tiCompilerOutput] := RemoveAccelChar(VCompilerOutput.Caption);
  OutputTabSet.Tabs[tiDebugOutput] := RemoveAccelChar(VDebugOutput.Caption);
  OutputTabSet.Tabs[tiDebugCallStack] := RemoveAccelChar(VDebugCallStack.Caption);
  OutputTabSet.Tabs[tiFindResults] := RemoveAccelChar(VFindResults.Caption);
  InspectorCaptionText.Caption := RemoveAccelChar(VInspector.Caption);

  { Not displayed, for TToolBarAccessibility }
  BackNavButton.Caption := LFmtMessage(SToolBarBack);
  ForwardNavButton.Caption := LFmtMessage(SToolBarForward);
  NewMainFileButton.Caption := RemoveAccelChar(FNewMainFile.Caption);
  OpenMainFileButton.Caption := LFmtMessage(SToolBarOpen);
  SaveButton.Caption := RemoveAccelChar(FSave.Caption);
  CompileButton.Caption := RemoveAccelChar(BCompile.Caption);
  StopCompileButton.Caption := RemoveAccelChar(BStopCompile.Caption);
  RunButton.Caption := LFmtMessage(SToolBarRun);
  PauseButton.Caption := RemoveAccelChar(RPause.Caption);
  TerminateButton.Caption := RemoveAccelChar(RTerminate.Caption);
  TargetSetupButton.Caption := RemoveAccelChar(RTargetSetup.Caption);
  TargetUninstallButton.Caption := RemoveAccelChar(RTargetUninstall.Caption);
  HelpButton.Caption := RemoveAccelChar(HDoc.Caption);

  SetFakeShortCutText(VZoomIn, LFmtMessage(SShortCutCtrl) + LFmtMessage(SShortCutNumpad, ['+'])); { These zoom shortcuts are handled by Scintilla and only support the active memo, unlike the menu items which work on all memos }
  SetFakeShortCutText(VZoomOut, LFmtMessage(SShortCutCtrl) + LFmtMessage(SShortCutNumpad, ['-']));
  SetFakeShortCutText(VZoomReset, LFmtMessage(SShortCutCtrl) + LFmtMessage(SShortCutNumpad, ['/']));
end;

procedure TMainForm.UpdateCaption;

  function GetCaptionFilename: String;
  begin
    var Filename: String;
    if CommandLineCompile then
      Filename := CommandLineFilename
    else
      Filename := FMainMemo.Filename;
    if Filename = '' then
      Result := GetFileTitle(Filename)
    else begin
      if FOptions.FullPathInTitleBar then
        Result := Filename
      else
        Result := GetDisplayFilename(Filename);
    end;
  end;

begin
  var NewCaption := GetCaptionFilename + ' '#$2013' ' + LFmtMessage(SCompilerFormCaption) + ' ' +
    String(FCompilerVersion.Version) {$IFNDEF WIN64} + ' ' + LFmtMessage(SCompilerCaption32Bit) {$ENDIF} +
    ' '#$2013' ' + GetLicenseeDescription;
  if FCompiling then
    NewCaption := NewCaption + ' '#$2013' ' + LFmtMessage(SCompilerCaptionCompiling)
  else if FDebugging then begin
    if not FPaused then
      NewCaption := NewCaption + ' '#$2013' ' + LFmtMessage(SCompilerCaptionRunning)
    else
      NewCaption := NewCaption + ' '#$2013' ' + LFmtMessage(SCompilerCaptionPaused);
  end;
  Caption := NewCaption;
  if not CommandLineWizard then
    Application.Title := NewCaption;
end;

procedure TMainForm.ResetMemoHorizontalScroll(const AMemo: TIDEScintEdit; const IsReload: Boolean);
begin
  if not IsReload then
    AMemo.XOffset := 0; { Lets ResetScrollWidth shrink to the new text }
  if AMemo = FActiveMemo then begin { MemosTabSetClick handles the other memos }
    AMemo.ResetScrollWidth;
    UpdateMinimapShadow;
  end;
end;

procedure TMainForm.NewMainFile(const IsReload: Boolean);
var
  Memo: TIDEScintFileEdit;
begin
  HideError;
  FUninstExe := '';
  if FDebugTarget <> dtSetup then begin
    FDebugTarget := dtSetup;
    UpdateTargetMenuItems;
  end;
  FHiddenFiles.Clear;
  InvalidateStatusPanel(spHiddenFilesCount);
  for Memo in FFileMemos do
    if Memo.Used then
      ClearBreakPoints(Memo, IsReload and (Memo = FMainMemo));
  DestroyDebugInfo;

  FMainMemo.Filename := '';
  UpdateCaption;
  FMainMemo.SaveEncoding := seUTF8WithoutBOM;
  if not IsReload then
    FMainMemo.Lines.Clear;
  FModifiedAnySinceLastCompile := True;
  FPreprocessorOutput := '';
  FIncludedFiles.Clear;
  ResetLiveScriptObjectFactoryForMemo(FMainMemo);
  UpdatePreprocMemos(IsReload);
  if not IsReload then
    FMainMemo.ClearUndo;

  FNavStacks.Clear;
  UpdateNavigationButtons;
  FCurrentNavItem.Clear;
end;

{ Breakpoints are preserved on a per-file basis }
procedure TMainForm.LoadBreakPointLinesAndUpdateLineMarkers(const AMemo: TIDEScintFileEdit);
begin
  if AMemo.BreakPoints.Count <> 0 then
    raise Exception.Create('AMemo.BreakPoints.Count <> 0'); { NewMainFile or OpenFile should have cleared these }

  try
    var HadSkippedBreakPoint := False;
    var Strings := TStringList.Create;
    try
      LoadBreakPointLines(AMemo.FileName, Strings);
      for var LineAsString in Strings do begin
        var Line := LineAsString.ToInteger;
        if Line < AMemo.Lines.Count then
          AMemo.BreakPoints.Add(Line)
        else
          HadSkippedBreakPoint := True;
      end;
    finally
      Strings.Free;
    end;
    for var Line in AMemo.BreakPoints do
      UpdateLineMarkers(AMemo, Line);

    { If there were breakpoints beyond the end of file get rid of them so they
      don't magically reappear on a reload of an externally edited and grown
      file }
    if HadSkippedBreakPoint then
      BuildAndSaveBreakPointLines(AMemo);
  except
    { Ignore any exceptions }
  end;
end;

procedure TMainForm.BuildAndSaveBreakPointLines(const AMemo: TIDEScintFileEdit);
begin
  try
    if AMemo.FileName <> '' then begin
      var Strings := TStringList.Create;
      try
        for var Line in AMemo.BreakPoints do
          Strings.Add(Line.ToString);
        SaveBreakPointLines(AMemo.FileName, Strings);
      finally
        Strings.Free;
      end;
    end;
  except
    { Handle exceptions locally; failure to save the breakpoint lines list should not be
      a fatal error }
    Application.HandleException(Self);
  end;
end;

procedure TMainForm.ClearBreakPoints(const AMemo: TIDEScintFileEdit; const AUpdateLineMarkers: Boolean);
{ AUpdateLineMarkers is only needed if the markers will stay, such as on a reload
  using SCI_REPLACETARGETMINIMAL }
begin
  if AUpdateLineMarkers then begin
    for var I := AMemo.BreakPoints.Count-1 downto 0 do begin
      const Line = AMemo.BreakPoints[I];
      AMemo.BreakPoints.Delete(I);
      UpdateLineMarkers(AMemo, Line);
    end;
  end else
    AMemo.BreakPoints.Clear;
end;

{ Known included and hidden files are preserved on a per-main-file basis }
procedure TMainForm.LoadKnownIncludedAndHiddenFilesAndUpdateMemos;
begin
  if FIncludedFiles.Count <> 0 then
    raise Exception.Create('FIncludedFiles.Count <> 0'); { NewMainFile should have cleared these }

  try
    if AFilename <> '' then begin
      var Strings := TStringList.Create;
      try
        LoadKnownIncludedAndHiddenFiles(FMainMemo.FileName, Strings, FHiddenFiles);
        if Strings.Count > 0 then begin
          try
            for var Filename in Strings do begin
              var IncludedFile := TIncludedFile.Create;
              IncludedFile.Filename := Filename;
              IncludedFile.CompilerFileIndex := UnknownCompilerFileIndex;
              IncludedFile.HasLastWriteTimeWhenAdded := GetLastWriteTimeOfFile(IncludedFile.Filename,
                @IncludedFile.LastWriteTimeWhenAdded);
              FIncludedFiles.Add(IncludedFile);
            end;
          finally
            UpdatePreprocMemos(False, True);
          end;
        end;
      finally
        Strings.Free;
      end;
    end;
  except
    { Ignore any exceptions }
  end;
end;

procedure TMainForm.BuildAndSaveKnownIncludedAndHiddenFiles;
begin
  try
    if FMainMemo.FileName <> '' then begin
      var Strings := TStringList.Create;
      try
        for var IncludedFile in FIncludedFiles do
          Strings.Add(IncludedFile.Filename);
        SaveKnownIncludedAndHiddenFiles(FMainMemo.FileName, Strings, FHiddenFiles);
      finally
        Strings.Free;
      end;
    end;
  except
    { Handle exceptions locally; failure to save the includes list should not be
      a fatal error }
    Application.HandleException(Self);
  end;
end;

procedure TMainForm.NewMainFileUsingWizard;
var
  WizardForm: TWizardForm;
  SaveEnabled: Boolean;
begin
  WizardForm := TWizardForm.Create(Application);
  try
    SaveEnabled := Enabled;
    if CommandLineWizard then begin
      WizardForm.WizardName := CommandLineWizardName;
      { Must disable MainForm even though it isn't shown, otherwise
        menu keyboard shortcuts (such as Ctrl+O) still work }
      Enabled := False;
    end;
    try
      if WizardForm.ShowModal <> mrOk then
        Exit;
    finally
      Enabled := SaveEnabled;
    end;

    if CommandLineWizard then begin
      SaveTextToFile(CommandLineFileName, WizardForm.ResultScript, seUTF8WithoutBOM);
    end else begin
      NewMainFile;
      FMainMemo.Lines.Text := WizardForm.ResultScript;
      FMainMemo.ClearUndo;
      ResetMemoHorizontalScroll(FMainMemo);
      if WizardForm.Result = wrComplete then begin
        FMainMemo.ForceModifiedState;
        if MsgBox(LFmtMessage(SWizardCompileNewScriptPrompt), LFmtMessage(SCompilerFormCaption), mbConfirmation, MB_YESNO) = IDYES then
          BCompileClick(Self);
      end;
    end;
  finally
    WizardForm.Free;
  end;
end;

procedure TMainForm.OpenFile(AMemo: TIDEScintFileEdit; AFilename: String;
  const MainMemoAddToRecentDocs, IsReload: Boolean);

  function GetStreamSaveEncoding(const Stream: TStream): TSaveEncoding;
  var
    Buf: array[0..2] of Byte;
  begin
    Result := seAuto;
    var StreamSize := Stream.Size;
    var CappedSize: Integer;
    if StreamSize > High(Integer) then
      CappedSize := High(Integer)
    else
      CappedSize := Integer(StreamSize);
    if (CappedSize >= SizeOf(Buf)) and (Stream.Read(Buf, SizeOf(Buf)) = SizeOf(Buf)) and
       (Buf[0] = $EF) and (Buf[1] = $BB) and (Buf[2] = $BF) then
      Result := seUTF8WithBOM
    else begin
      Stream.Seek(0, soFromBeginning);
      var S: AnsiString;
      SetLength(S, CappedSize);
      SetLength(S, Stream.Read(S[1], CappedSize));
      if DetectUTF8Encoding(S) in [etUSASCII, etUTF8] then
        Result := seUTF8WithoutBOM;
    end;
  end;

  function GetEncoding(const SaveEncoding: TSaveEncoding): TEncoding;
  begin
    if SaveEncoding in [seUTF8WithBOM, seUTF8WithoutBOM] then
      Result := TEncoding.UTF8
    else
      Result := nil;
  end;

  { Same as TStrings.LoadFromStream, except that it returns the loaded string and that
    it caps the size same as GetStreamSaveEncoding }
  function LoadFromStream(const Stream: TStream; const Encoding: TEncoding): String;
  begin
    const SizeLeft = Stream.Size - Stream.Position;
    var CappedSize: Integer;
    if SizeLeft > High(Integer) then
      CappedSize := High(Integer)
    else
      CappedSize := Integer(SizeLeft);
    var Buffer: TBytes;
    SetLength(Buffer, CappedSize);
    Stream.Read(Buffer, 0, CappedSize);
    var BufferEncoding := Encoding;
    const PreambleSize = TEncoding.GetBufferEncoding(Buffer, BufferEncoding, TEncoding.Default);
    Result := BufferEncoding.GetString(Buffer, PreambleSize, CappedSize - PreambleSize);
  end;

  type
    TFilePosition = record
      Selection: TScintCaretAndAnchor;
      ScrollPosition: Integer;
    end;

  { See SciTEBase::CheckReload }
  function GetFilePosition(const AMemo: TScintEdit): TFilePosition;
  begin
    Result.Selection.CaretPos := AMemo.CaretPosition;
    Result.Selection.AnchorPos := AMemo.AnchorPosition;
    Result.ScrollPosition := AMemo.GetDocLineFromVisibleLine(AMemo.TopLine);
  end;

  { See SciTEBase::CheckReload }
  procedure DisplayAround(const AMemo: TScintEdit; const FilePosition: TFilePosition);
  begin
    AMemo.Call(SCI_SETSEL, FilePosition.Selection.AnchorPos, FilePosition.Selection.CaretPos);
    const CurTop = AMemo.TopLine;
    { The reloaded file may have fewer lines. SciTE does not clamp because SCI_VISIBLEFROMDOCLINE
      clamps, but our GetVisibleLineFromDocLine raises on an out-of-range line. }
    const ScrollPosition = Min(FilePosition.ScrollPosition, AMemo.Lines.Count - 1);
    const LineTop = AMemo.GetVisibleLineFromDocLine(ScrollPosition);
    AMemo.Call(SCI_LINESCROLL, 0, LineTop - CurTop);
    AMemo.ChooseCaretX;
  end;

var
  Stream: TFileStream;
begin
  var TextChanged := False;
  AMemo.OpeningFile := True;
  try
    AFilename := PathExpand(AFilename);
    const FilePosition = GetFilePosition(AMemo);

    Stream := TFileStream.Create(AFilename, fmOpenRead or fmShareDenyNone);
    try
      if IsReload then
        AMemo.BeginUndoAction;
      TextChanged := True;
      if AMemo = FMainMemo then
        NewMainFile(IsReload)
      else begin
        ResetLiveScriptObjectFactoryForMemo(AMemo);
        if IsReload and (AMemo = FErrorMemo) then
          HideError;
        ClearBreakPoints(AMemo, IsReload);
        if DestroyLineState(AMemo) then
          UpdateAllMemoLineMarkers(AMemo);
      end;
      AMemo.HasFileLastWriteTime := GetFileTime(Stream.Handle, nil, nil, @AMemo.FileLastWriteTime);
      AMemo.SaveEncoding := GetStreamSaveEncoding(Stream);
      Stream.Seek(0, soFromBeginning);
      const TextStr = LoadFromStream(Stream, GetEncoding(AMemo.SaveEncoding));
      const WasReadOnly = AMemo.ReadOnly; { True during a compile }
      AMemo.ReadOnly := False;
      try
        if IsReload and (AMemo.ChangeHistory <> schDisabled) then begin
          { Workaround to minimize change history on reload }
          AMemo.Call(SCI_TARGETWHOLEDOCUMENT, 0, 0);
          const RawTextStr = AMemo.ConvertStringToRawString(TextStr);
          AMemo.Call(SCI_REPLACETARGETMINIMAL, Length(RawTextStr), RawTextStr);
        end else
          AMemo.Lines.Text := TextStr;
      finally
        AMemo.ReadOnly := WasReadOnly;
      end;
      if AMemo <> FMainMemo then
        RemoveMemoBadLinesFromNavigation(AMemo);
    finally
      if IsReload then
        AMemo.EndUndoAction;
      Stream.Free;
    end;
    if IsReload then begin
      DisplayAround(AMemo, FilePosition);
      AMemo.SetSavePoint;
    end else
      AMemo.ClearUndo;
    if AMemo = FMainMemo then begin
      AMemo.Filename := AFilename;
      UpdateCaption;
      ModifyMRUMainFilesList(AFilename, True);
      if MainMemoAddToRecentDocs then
        AddFileToRecentDocs(AFilename);
      LoadKnownIncludedAndHiddenFilesAndUpdateMemos(AFilename);
      if IsReload and (FIncludedFiles.Count = 0) then begin
        { On a reload NewMainFile passes DontUpdateRelatedVisibilty=True to UpdatePreprocMemos.
          LoadKnownIncludedAndHiddenFilesAndUpdateMemos only calls UpdatePreprocMemos again,
          with DontUpdateRelatedVisibilty=False, when it adds included files. So on reload, with
          no included files, we must still update visibility. }
        UpdateMemosTabSetVisibility;
        UpdateBevel1Visibility;
      end;
      InvalidateStatusPanel(spHiddenFilesCount);
    end;
    LoadBreakPointLinesAndUpdateLineMarkers(AMemo);
  finally
    AMemo.OpeningFile := False;
    if TextChanged then
      ResetMemoHorizontalScroll(AMemo, IsReload);
  end;
end;

procedure TMainForm.OpenMRUMainFile(const AFilename: String);
{ Same as OpenFile, but offers to remove the file from the MRU list if it
  cannot be opened }
begin
  try
    OpenFile(FMainMemo, AFilename, True);
  except
    Application.HandleException(Self);
    if MsgBox(LFmtMessage(SCompilerOpenFileErrorRemoveFromMRU), LFmtMessage(SCompilerFormCaption), mbError, MB_YESNO) = IDYES then begin
      ModifyMRUMainFilesList(AFilename, False);
      DeleteBreakPointLines(AFilename);
      DeleteKnownIncludedHiddenAndRichEditFiles(AFilename);
    end;
  end;
end;

function TMainForm.SaveFile(const AMemo: TIDEScintFileEdit; const SaveAs: Boolean): Boolean;

  procedure SaveMemoTo(const FN: String);
  var
    TempFN, BackupFN: String;
    Buf: array[0..4095] of Char;
  begin
    { Save to a temporary file; don't overwrite existing files in place. This
      way, if the system crashes or the disk runs out of space during the save,
      the existing file will still be intact. }
    if GetTempFileName(PChar(PathExtractDir(FN)), 'iss', 0, Buf) = 0 then
      raise Exception.Create(LFmtMessage(SCompilerSaveErrorCreateFile,
        [GetLastError]));
    TempFN := Buf;
    try
      SaveTextToFile(TempFN, AMemo.Lines.Text, AMemo.SaveEncoding);

      { Back up existing file if needed }
      if FOptions.MakeBackups and NewFileExists(FN) then begin
        BackupFN := PathChangeExt(FN, '.~is');
        DeleteFile(BackupFN);
        if not RenameFile(FN, BackupFN) then
          raise Exception.Create(LFmtMessage(SCompilerSaveErrorCreateBackup));
      end;

      { Delete existing file }
      if not DeleteFile(FN) and (GetLastError <> ERROR_FILE_NOT_FOUND) then
        raise Exception.Create(LFmtMessage(SCompilerSaveErrorRemoveExisting,
          [GetLastError]));
    except
      DeleteFile(TempFN);
      raise;
    end;
    { Rename temporary file.
      Note: This is outside the try..except because we already deleted the
      existing file, and don't want the temp file also deleted in the unlikely
      event that the rename fails. }
    if not RenameFile(TempFN, FN) then
      raise Exception.Create(LFmtMessage(SCompilerSaveErrorRenameTemp,
        [GetLastError]));
    AMemo.HasFileLastWriteTime := GetLastWriteTimeOfFile(FN, @AMemo.FileLastWriteTime);
  end;

begin
  Result := False;
  var OldName := AMemo.Filename;
  if SaveAs or (AMemo.Filename = '') then begin
    if AMemo <> FMainMemo then
      raise Exception.Create('Internal error: AMemo <> FMainMemo');
    var FN := AMemo.Filename;
    if not NewGetSaveFileName('', FN, '',
             FormatFileFilter(SIssFiles, [SLitIssExt]),
             SLitIssExt, Handle) then
      Exit;
    FN := PathExpand(FN);
    SaveMemoTo(FN);
    AMemo.Filename := FN;
    UpdateCaption;
  end else
    SaveMemoTo(AMemo.Filename);
  AMemo.SetSavePoint;
  if not FOptions.UndoAfterSave then
    AMemo.ClearUndo(False);
  Result := True;
  if AMemo = FMainMemo then begin
    ModifyMRUMainFilesList(AMemo.Filename, True);
    if not PathSame(AMemo.Filename, OldName) then begin
      if OldName <> '' then begin
        const OldKnownRichEditFile = LoadKnownRichEditFile(OldName);
        DeleteBreakPointLines(OldName);
        DeleteKnownIncludedHiddenAndRichEditFiles(OldName);
        SaveKnownRichEditFile(AMemo.Filename, OldKnownRichEditFile);
      end;
      BuildAndSaveBreakPointLines(AMemo);
      BuildAndSaveKnownIncludedAndHiddenFiles;
      if RichEditForm <> nil then
        RichEditForm.NotifyMainScriptRenamed(OldName, AMemo.Filename);
    end;
  end;
end;

function TMainForm.PromptToSaveMemo(const AMemo: TIDEScintFileEdit;
  const BeforeMainFileReload: Boolean): Boolean;
begin
  Result := True;
  if AMemo.Modified then begin
    const FileTitle = GetFileTitle(AMemo.Filename);
    var Prompt: String;
    if BeforeMainFileReload then
      Prompt := LFmtMessage(SCompilerFileChangedSavePromptBeforeReload, [FMainMemo.Filename, FileTitle, '#include'])
    else
      Prompt := LFmtMessage(SCompilerFileChangedSavePrompt, [FileTitle]);
    case MsgBox(Prompt,
       LFmtMessage(SCompilerFormCaption), mbError,
       MB_YESNOCANCEL) of
      IDYES: Result := SaveFile(AMemo, False);
      IDNO: ;
    else
      Result := False;
    end;
  end;
end;

function TMainForm.PromptToSaveIncludedFileMemos(const BeforeMainFileReload: Boolean): Boolean;
begin
  for var I := FirstIncludedFilesMemoIndex to FFileMemos.Count-1 do
    if FFileMemos[I].Used and not PromptToSaveMemo(FFileMemos[I], BeforeMainFileReload) then
      Exit(False);
  Result := True;
end;

function TMainForm.ConfirmCloseFile(const PromptToSave: Boolean;
  const ReloadFilename: String): Boolean;
const
  StopCompileMessages: array[Boolean] of String = (
    SCompilerStopCompileBeforeCommand,
    SCompilerStopCompileBeforeReload);
var
  Memo: TIDEScintFileEdit;
begin
  if FCompiling then begin
    MsgBox(LFmtMessage(StopCompileMessages[ReloadFilename <> ''], [ReloadFilename]),
      LFmtMessage(SCompilerFormCaption), mbError, MB_OK);
    Result := False;
    Exit;
  end;
  if FDebugging and not AskToDetachDebugger(ReloadFilename) then begin
    Result := False;
    Exit;
  end;
  Result := True;
  if PromptToSave then begin
    for Memo in FFileMemos do begin
      if Memo.Used then begin
        Result := PromptToSaveMemo(Memo);
        if not Result then
          Exit;
      end;
    end;
  end;
end;

procedure TMainForm.StatusMessage(const Kind: TStatusMessageKind; const S: String);
begin
  AddLines(CompilerOutputList, S, TObject(Kind), False, alpNone, 0);
  CompilerOutputList.Update;
end;

procedure TMainForm.DebugLogMessage(const S: String);
begin
  AddLines(DebugOutputList, S, nil, True, alpTimestamp, FDebugLogListTimestampsWidth);
  DebugOutputList.Update;
end;

procedure TMainForm.DebugShowCallStack(const CallStack: String; const CallStackCount: Cardinal);
begin
  DebugCallStackList.Clear;
  AddLines(DebugCallStackList, CallStack, nil, True, alpCountdown, Integer(CallStackCount-1));
  DebugCallStackList.Items.Insert(0, SLitStatusEventPrefix + LFmtMessage(SDebugCodeCallStack, ['[Code]']));
  UpdateAddedLinesScrollWidth(DebugCallStackList, alpCountdown, 0);
  DebugCallStackList.Update;
end;

type
  PAppData = ^TAppData;
  TAppData = record
    Form: TMainForm;
    Filename: String;
    Lines: TStringList;
    CurLineNumber: Integer;
    CurLine: String;
    OutputExe: String;
    DebugInfo: Pointer;
    ErrorMsg: String;
    ErrorFilename: String;
    ErrorLine: Integer;
    Aborted: Boolean;
    IncludedFilesJustAdded: Boolean;
  end;

function CompilerCallbackProc(Code: Integer; var Data: TCompilerCallbackData;
  AppData: NativeInt): Integer; stdcall;

  procedure DecodeIncludedFilenames(P: PChar; LastWriteTime: PFileTime;
    const IncludedFiles: TIncludedFiles; const AutoHideNew: Boolean;
    const HiddenFiles: TStringList);
  begin
    if P <> nil then begin
      var PrevIncludedFiles: TStringList := nil;
      try
        if AutoHideNew then begin
          PrevIncludedFiles := TStringList.Create;
          for var IncludedFile in IncludedFiles do
            PrevIncludedFiles.Add(IncludedFile.Filename);
          PrevIncludedFiles.UseLocale := False;
          PrevIncludedFiles.Sorted := True; { Just for lookup performance }
        end;

        IncludedFiles.Clear;

        var I := 0;
        while P^ <> #0 do begin
          if not IsISPPBuiltins(P) then begin
            const IncludedFile = TIncludedFile.Create;
            IncludedFile.Filename := GetCleanFileNameOfFile(P);
            IncludedFile.CompilerFileIndex := I;
            IncludedFile.HasLastWriteTimeWhenAdded := GetLastWriteTimeOfFile(IncludedFile.Filename,
              @IncludedFile.LastWriteTimeWhenAdded);
            if (LastWriteTime <> nil) and ((LastWriteTime.dwLowDateTime <> 0) or
               (LastWriteTime.dwHighDateTime <> 0)) then begin
              IncludedFile.LastWriteTimeWhenCompiled := LastWriteTime^;
              IncludedFile.HasLastWriteTimeWhenCompiled := True;
            end else begin
              IncludedFile.LastWriteTimeWhenCompiled := IncludedFile.LastWriteTimeWhenAdded;
              IncludedFile.HasLastWriteTimeWhenCompiled := IncludedFile.HasLastWriteTimeWhenAdded;
            end;
            IncludedFiles.Add(IncludedFile);

            if AutoHideNew and (PrevIncludedFiles.IndexOf(IncludedFile.Filename) = -1) then begin
              { This is a new include file we didn't know about yet }
              if HiddenFiles.IndexOf(IncludedFile.Filename) = -1 then { Should always be True }
                HiddenFiles.Add(IncludedFile.Filename);
            end;
          end;

          Inc(P, StrLen(P) + 1);
          if LastWriteTime <> nil then
            Inc(LastWriteTime);
          Inc(I);
        end;
      finally
        PrevIncludedFiles.Free;
      end;
    end else
      IncludedFiles.Clear;
  end;

  procedure CleanHiddenFiles(const IncludedFiles: TIncludedFiles; const HiddenFiles: TStringList);
  var
    HiddenFileIncluded: array of Boolean;
  begin
    if HiddenFiles.Count > 0 then begin
      { Clean previously hidden files which are no longer included }
      if IncludedFiles.Count > 0 then begin
        SetLength(HiddenFileIncluded, HiddenFiles.Count);
        for var I := 0 to HiddenFiles.Count-1 do
          HiddenFileIncluded[I] := False;
        for var I := 0 to IncludedFiles.Count-1 do begin
          var IncludedFile := IncludedFiles[I];
          var HiddenFileIndex := HiddenFiles.IndexOf(IncludedFile.Filename);
          if HiddenFileIndex <> -1 then
            HiddenFileIncluded[HiddenFileIndex] := True;
        end;
        for var I := HiddenFiles.Count-1 downto 0 do
          if not HiddenFileIncluded[I] then
            HiddenFiles.Delete(I);
      end else
        HiddenFiles.Clear;
    end;
  end;

begin
  Result := iscrSuccess;
  with PAppData(AppData)^ do
    case Code of
      iscbReadScript:
        begin
          if Data.Reset then
            CurLineNumber := 0;
          if CurLineNumber < Lines.Count then begin
            CurLine := Lines[CurLineNumber];
            Data.LineRead := PChar(CurLine);
            Inc(CurLineNumber);
          end;
        end;
      iscbNotifyStatus:
        if Data.Warning then
          Form.StatusMessage(smkWarning, Data.StatusMsg)
        else
          Form.StatusMessage(smkNormal, Data.StatusMsg);
      iscbNotifyIdle:
        begin
          Form.UpdateCompileStatusPanels(Data.CompressProgress,
            Data.CompressProgressMax, Data.SecondsRemaining,
            Data.BytesCompressedPerSecond);
          { We have to use HandleMessage instead of ProcessMessages so that
            Application.Idle is called. Otherwise, Flat TSpeedButton's don't
            react to the mouse being moved over them.
            Unfortunately, HandleMessage by default calls WaitMessage. To avoid
            this we have an Application.OnIdle handler which sets Done to False
            while compiling is in progress - see AppOnIdle.
            The GetQueueStatus check below is just an optimization; calling
            HandleMessage when there are no messages to process wastes CPU. }
          if GetQueueStatus(QS_ALLINPUT) <> 0 then begin
            Form.FBecameIdle := False;
            repeat
              Application.HandleMessage;
              { AppOnIdle sets FBecameIdle to True when it's called, which
                indicates HandleMessage didn't find any message to process }
            until Form.FBecameIdle;
          end;
          if Form.FCompileWantAbort then
            Result := iscrRequestAbort;
        end;
      iscbNotifyPreproc:
        begin
          Form.FPreprocessorOutput := TrimRight(Data.PreprocessedScript);
          var LastWriteTimes: PFileTime;
          if Form.FCompilerVersion.BinVersion >= $7010100 then
            LastWriteTimes := Data.IncludedFilesLastWriteTimes
          else
            LastWriteTimes := nil;
          DecodeIncludedFilenames(Data.IncludedFilenames, LastWriteTimes,
            Form.FIncludedFiles, Form.FOptions.AutoHideNewIncludedFiles, Form.FHiddenFiles);
          IncludedFilesJustAdded := True;
          CleanHiddenFiles(Form.FIncludedFiles, Form.FHiddenFiles);
          Form.InvalidateStatusPanel(spHiddenFilesCount);
          Form.BuildAndSaveKnownIncludedAndHiddenFiles;
        end;
      iscbNotifySuccess:
        begin
          OutputExe := Data.OutputExeFilename;
          if Form.FCompilerVersion.BinVersion >= $3000001 then begin
            {$IFNDEF WIN64}
            if Data.DebugInfoSize > Cardinal(High(Integer)) then
              raise Exception.Create('Unexpected Data.DebugInfoSize value');
            {$ENDIF}
            DebugInfo := AllocMem(NativeInt(Data.DebugInfoSize));
            UMove(Data.DebugInfo^, DebugInfo^, Data.DebugInfoSize);
          end else
            DebugInfo := nil;
        end;
      iscbNotifyError:
        begin
          if Assigned(Data.ErrorMsg) then
            ErrorMsg := Data.ErrorMsg
          else
            Aborted := True;
          ErrorFilename := Data.ErrorFilename;
          ErrorLine := Data.ErrorLine;
        end;
    end;
end;

procedure TMainForm.CompileFile(AFilename: String; const ReadFromFile: Boolean);

  function GetMemoFromErrorFilename(const ErrorFilename: String): TIDEScintFileEdit;
  var
    Memo: TIDEScintFileEdit;
  begin
    if ErrorFilename = '' then
      Result := FMainMemo
    else begin
      if FOptions.OpenIncludedFiles then begin
        for Memo in FFileMemos do begin
          if Memo.Used and PathSame(Memo.Filename, ErrorFilename) then begin
            Result := Memo;
            Exit;
          end;
        end;
      end;
      Result := nil;
    end;
  end;

  { Call after UpdatePreprocMemos }
  function IncludedFileMemoDiffersFromCompiledFile: Boolean;
  begin
    for var IncludedFile in FIncludedFiles do
      if (IncludedFile.Memo <> nil) and IncludedFile.HasLastWriteTimeWhenCompiled and
         (not IncludedFile.Memo.HasFileLastWriteTime or
          (CompareFileTime(IncludedFile.Memo.FileLastWriteTime, IncludedFile.LastWriteTimeWhenCompiled) <> 0)) then
        Exit(True);
    Result := False;
  end;

var
  SourcePath, S, Options: String;
  Params: TCompileScriptParamsEx;
  AppData: TAppData;
  StartTime, ElapsedTime, ElapsedSeconds: DWORD;
  I: Integer;
  Memo: TIDEScintFileEdit;
  OldActiveMemo: TIDEScintEdit;
begin
  if FCompiling then begin
    { Shouldn't get here, but just in case... }
    MsgBox(LFmtMessage(SCompilerCompileAlreadyInProgress), LFmtMessage(SCompilerFormCaption), mbError, MB_OK);
    Abort;
  end;

  if not ReadFromFile then begin
    if FOptions.OpenIncludedFiles then begin
      { Included files must always be saved since they're not read from the editor by the compiler }
      for Memo in FFileMemos do begin
        if (Memo <> FMainMemo) and Memo.Used and Memo.Modified then begin
          if FOptions.Autosave then begin
            if not SaveFile(Memo, False) then
              Abort;
          end else begin
            case MsgBox(LFmtMessage(SCompilerIncludedFileChangedSavePrompt, [Memo.Filename]),
               LFmtMessage(SCompilerFormCaption), mbError,
               MB_YESNO) of
              IDYES:
                if not SaveFile(Memo, False) then
                  Abort;
            else
              Abort;
            end;
          end;
        end;
      end;
    end;
    { Save main file if requested }
    if FOptions.Autosave and FMainMemo.Modified then begin
      if not SaveFile(FMainMemo, False) then
        Abort;
    end else if FMainMemo.Filename = '' then begin
      case MsgBox(LFmtMessage(SCompilerSaveScriptBeforeCompile),
         LFmtMessage(SCompilerFormCaption), mbConfirmation, MB_YESNOCANCEL) of
        IDYES:
          if not SaveFile(FMainMemo, False) then
            Abort;
        IDNO: ;
      else
        Abort;
      end;
    end;
    AFilename := FMainMemo.Filename;
  end; {else: Command-line compile, AFilename already set. }

  DestroyDebugInfo;
  OldActiveMemo := FActiveMemo;
  AppData := Default(TAppData);
  AppData.Lines := TStringList.Create;
  FCompilePreprocMemosUpdatePending := True;
  try
    FBuildAnimationFrame := 0;
    FProgress := 0;
    FProgressMax := 0;
    FTaskbarProgressValue := 0;

    FActiveMemo.CancelAutoCompleteAndCallTip;
    FActiveMemo.Cursor := crAppStart;
    FActiveMemo.SetCursorID(999);  { hack to keep it from overriding Cursor }
    CompilerOutputList.Cursor := crAppStart;
    for Memo in FFileMemos do
      Memo.ReadOnly := True;
    UpdateEditModeStatusPanel;
    FInspector.UpdateReadOnly;
    HideError;
    CompilerOutputList.Clear;
    CompilerOutputList.ScrollWidth := 0;
    DebugOutputList.Clear;
    DebugOutputList.ScrollWidth := 0;
    DebugCallStackList.Clear;
    DebugCallStackList.ScrollWidth := 0;
    OutputTabSet.TabIndex := tiCompilerOutput;
    SetStatusPanelVisible(True);

    SourcePath := GetSourcePath(AFilename);

    FillChar(Params, SizeOf(Params), 0);
    Params.Size := SizeOf(Params);
    Params.CompilerPath := nil;
    Params.SourcePath := PChar(SourcePath);
    Params.CallbackProc := CompilerCallbackProc;
    Params.AppData := NativeInt(@AppData);
    Options := '';
    for I := 0 to FSignTools.Count-1 do
      Options := Options + AddSignToolParam(FSignTools[I]);
    if BOutputDisabled.Checked then
      Options := Options + 'Output=no' + #0;
    if BNoCompression.Checked then
      Options := Options + 'NoCompression=true' + #0;
    if BNoSigning.Checked then
      Options := Options + 'NoSigning=true' + #0;
    if BNoSignCheck.Checked then
      Options := Options + 'NoSignCheck=true' + #0;
    Params.Options := PChar(Options);

    AppData.Form := Self;
    AppData.CurLineNumber := 0;
    AppData.Aborted := False;
    I := ReadScriptLines(AppData.Lines, ReadFromFile, AFilename, FMainMemo);
    if I <> -1 then begin
      if not ReadFromFile then begin
        MoveCaretAndActivateMemo(FMainMemo, I, False);
        SetErrorLine(FMainMemo, I);
      end;
      raise Exception.Create(LFmtMessage(SCompilerIllegalNullChar, [I + 1]));
    end;

    StartTime := GetTickCount;
    StatusMessage(smkStartEnd, SLitStatusEventPrefix + LFmtMessage(SCompilerStatusStarting, ['  ', TimeToStr(Time)]));
    StatusMessage(smkStartEnd, '');
    FCompiling := True;
    FCompileWantAbort := False;
    UpdateRunMenuItems;
    UpdateCaption;
    SetLowPriority(FOptions.LowPriorityDuringCompile, FSavePriorityClass);

    AppData.Filename := AFilename;

    {$IFNDEF STATICCOMPILER}
    if ISDllCompileScript(Params) <> isceNoError then begin
    {$ELSE}
    if ISCompileScript(Params, False) <> isceNoError then begin
    {$ENDIF}
      if not ReadFromFile and (AppData.ErrorLine > 0) then begin
        { The included files may have changed, so first reassign the memos }
        UpdatePreprocMemos(False, AppData.IncludedFilesJustAdded);
        FCompilePreprocMemosUpdatePending := False;
        Memo := GetMemoFromErrorFilename(AppData.ErrorFilename);
        if Memo <> nil then begin
          { Move the caret to the line number the error occurred on }
          MoveCaretAndActivateMemo(Memo, AppData.ErrorLine - 1, False);
          SetErrorLine(Memo, AppData.ErrorLine - 1);
        end;
      end;
      if not AppData.Aborted then begin
        S := '';
        if AppData.ErrorFilename <> '' then
          S := LFmtMessage(SCompilerErrorFilePrefix, [PathExtractName(AppData.ErrorFilename)]) + SNewLine;
        if AppData.ErrorLine > 0 then
          S := S + LFmtMessage(SCompilerErrorLinePrefix, [AppData.ErrorLine]) + SNewLine;
        S := S + AppData.ErrorMsg;
        StatusMessage(smkError, StringReplace(StringReplace(S, #13, '', [rfReplaceAll]), #10, ' ', [rfReplaceAll]));
        StatusMessage(smkError, SLitStatusEventPrefix + LFmtMessage(SCompilerStatusErrorAborted));
        SetAppTaskbarProgressState(tpsError);
        MsgBox(S, LFmtMessage(SCompilerErrorTitle), mbCriticalError, MB_OK)
      end else
        StatusMessage(smkError, SLitStatusEventPrefix + LFmtMessage(SCompilerStatusErrorAborted));
      Abort;
    end;
    ElapsedTime := GetTickCount - StartTime;
    ElapsedSeconds := ElapsedTime div 1000;
    StatusMessage(smkStartEnd, SLitStatusEventPrefix + LFmtMessage(SCompilerStatusFinished, ['  ', TimeToStr(Time),
      Format('%.2u%s%.2u%s%.3u', [ElapsedSeconds div 60, FormatSettings.TimeSeparator,
        ElapsedSeconds mod 60, FormatSettings.DecimalSeparator, ElapsedTime mod 1000])]));
  finally
    AppData.Lines.Free;
    FCompiling := False;
    SetLowPriority(False, FSavePriorityClass);
    OldActiveMemo.Cursor := crDefault;
    OldActiveMemo.SetCursorID(SC_CURSORNORMAL);
    CompilerOutputList.Cursor := crDefault;
    for Memo in FFileMemos do
      Memo.ReadOnly := False;
    UpdateEditModeStatusPanel;
    FInspector.UpdateReadOnly;
    UpdateRunMenuItems;
    UpdateCaption;
    if FCompilePreprocMemosUpdatePending then begin
      FCompilePreprocMemosUpdatePending := False;
      UpdatePreprocMemos(False, AppData.IncludedFilesJustAdded);
    end;
    if AppData.DebugInfo <> nil then begin
      try
        ParseDebugInfo(AppData.DebugInfo); { Must be called after UpdateIncludedFilesMemos }
      finally
        FreeMem(AppData.DebugInfo);
      end;
    end;
    InvalidateStatusPanel(spCompileIcon);
    InvalidateStatusPanel(spCompileProgress);
    SetAppTaskbarProgressState(tpsNoProgress);
    StatusBar.Panels[spExtraStatus].Text := '';
  end;
  FCompiledExe := AppData.OutputExe;
  FModifiedAnySinceLastCompile := IncludedFileMemoDiffersFromCompiledFile;
  FModifiedAnySinceLastCompileAndGo := False;
end;

procedure TMainForm.SyncEditorOptions;
const
  SquigglyStyles: array[Boolean] of TScintIndicatorStyle = (sisHidden, sisSquiggle);
  MinimapSquigglyStyles: array[Boolean] of TScintIndicatorStyle = (sisHidden, sisFullBox); { Also see TMinimap.CreateWnd for occurrence boxes }
  WhiteSpaceStyles: array[Boolean] of Integer = (SCWS_INVISIBLE, SCWS_VISIBLEALWAYS);
var
  Memo: TIDEScintEdit;
begin
  for Memo in FMemos do begin
    Memo.UseStyleAttributes := FOptions.UseSyntaxHighlighting;
    Memo.IndicatorStyle[minSquiggly] := SquigglyStyles[FOptions.UnderlineErrors];
    Memo.Call(SCI_SETVIEWWS, WhiteSpaceStyles[FOptions.ShowWhiteSpace], 0);

    if FOptions.CursorPastEOL then
      Memo.VirtualSpaceOptions := [svsRectangularSelection, svsUserAccessible, svsNoWrapLineStart]
    else
      Memo.VirtualSpaceOptions := [];
    Memo.FillSelectionToEdge := FOptions.CursorPastEOL;

    Memo.TabWidth := FOptions.TabWidth;
    Memo.UseTabCharacter := FOptions.UseTabCharacter;

    Memo.KeyMappingType := FOptions.MemoKeyMappingType;
    if Memo = FMainMemo then
      SetComplexCommandFakeShortCuts(False);

    Memo.SmartHome := FOptions.SmartHome;
    Memo.UseFolding := FOptions.UseFolding;
    Memo.WordWrap := FOptions.WordWrap;

    if FOptions.IndentationGuides then
      Memo.IndentationGuides := sigLookBoth
    else
      Memo.IndentationGuides := sigNone;

    Memo.LineNumbers := FOptions.GutterLineNumbers;
  end;

  { Only view-level options, and no document-level ones: the minimap shares the
    active memo's document }
  FMinimap.UseStyleAttributes := FOptions.UseSyntaxHighlighting;
  FMinimap.IndicatorStyle[minSquiggly] := MinimapSquigglyStyles[FOptions.UnderlineErrors]; { Over the text by default, like VS Code }
  { Not WordWrap: setting it sets document-level options too, see the comment
    of TScintEdit.SetDocumentPointer }
  FMinimap.Call(SCI_SETWRAPMODE, Ord(FOptions.WordWrap), 0);
end;

procedure TMainForm.SyncInspectorOptions;
begin
  { Also see SetInspectorActiveFactory }
  const ActiveMemoIsMainMemo = (FActiveMemo = FMainMemo);
  FInspector.ShowAllKnownDirectives := FOptions.InspectorShowAllKnownDirectives and ActiveMemoIsMainMemo;
  FInspector.ShowAllKnownDirectivesSuppressedNote := FOptions.InspectorShowAllKnownDirectives and not ActiveMemoIsMainMemo;
  FInspector.FollowCaret := FOptions.InspectorFollowCaret;
  FInspector.QuoteNewDirectiveValues := FOptions.InspectorQuoteNewDirectiveValues;
  FInspector.QuoteNewParameterValues := FOptions.InspectorQuoteNewParameterValues;
  FInspector.SortCodeDeclarations := FOptions.InspectorSortCodeDeclarations;
end;

procedure TMainForm.SyncMinimapOptions;
begin
  FMinimap.AlwaysShowSlider := FOptions.MinimapAlwaysShowSlider;
end;

procedure TMainForm.SyncNavigatorOptions;
begin
  FNavigator.SortRoutines := FOptions.NavigatorSortRoutines;
end;

procedure TMainForm.FMenuClick(Sender: TObject);
begin
  UpdateFileMenu(Sender as TMenuItem);
end;

procedure TMainForm.FNewMainFileClick(Sender: TObject);
begin
  if ConfirmCloseFile(True) then begin
    NewMainFile;
    ResetMemoHorizontalScroll(FMainMemo);
  end;
end;

procedure TMainForm.FNewMainFileUserWizardClick(Sender: TObject);
begin
  if ConfirmCloseFile(True) then
    NewMainFileUsingWizard;
end;

procedure TMainForm.ShowOpenMainFileDialog(const Examples: Boolean);
begin
  var InitialDir, Filename: String;
  if Examples then begin
    InitialDir := PathExtractPath(NewParamStr(0)) + 'Examples';
    Filename := PathExtractPath(NewParamStr(0)) + 'Examples\Example1.iss';
  end
  else begin
    InitialDir := PathExtractDir(FMainMemo.Filename);
    Filename := '';
  end;
  if ConfirmCloseFile(True) then
    if NewGetOpenFileName('', Filename, InitialDir,
         FormatFileFilter(SIssFiles, [SLitIssExt]),
         SLitIssExt, Handle) then begin
      { Check if user actually wants to open tab for an included file }
      if FOptions.OpenIncludedFiles then begin
        for var IncludedFile in FIncludedFiles do begin
          if PathSame(IncludedFile.Filename, Filename) and
             (MsgBox(LFmtMessage(SCompilerIncludedFileOpenAsTab, ['#include']),
                LFmtMessage(SCompilerFormCaption), mbConfirmation, MB_YESNO) = IDYES) then begin
            if IncludedFile.Memo <> nil then begin
              const HiddenFileIndex = FHiddenFiles.IndexOf(Filename);
              if HiddenFileIndex <> -1 then
                ReopenTabOrTabs(HiddenFileIndex, True)
              else
                MemosTabSet.TabIndex := MemoToTabIndex(IncludedFile.Memo);
              Exit;
            end else { We know about this file but it has no memo because MaxMemos was reached (or there was some error loading the file) }
              if MsgBox(LFmtMessage(SCompilerIncludedFileNotAvailableAsTab),
                   LFmtMessage(SCompilerFormCaption), mbError, MB_OKCANCEL) = IDCANCEL then
                Exit;
          end;
        end;
      end;
      { Not an included file, or user said no: open as main file }
      OpenFile(FMainMemo, Filename, False);
    end;
end;

procedure TMainForm.FOpenMainFileClick(Sender: TObject);
begin
  ShowOpenMainFileDialog(False);
end;

procedure TMainForm.FSaveClick(Sender: TObject);
begin
  SaveFile((FActiveMemo as TIDEScintFileEdit), Sender = FSaveMainFileAs);
end;

procedure TMainForm.FSaveEncodingItemClick(Sender: TObject);
begin
  var Memo := (FActiveMemo as TIDEScintFileEdit);

  var OldSaveEncoding := Memo.SaveEncoding;

  if Sender = FSaveEncodingUTF8WithBOM  then
    Memo.SaveEncoding := seUTF8WithBOM
  else if Sender = FSaveEncodingUTF8WithoutBOM  then
    Memo.SaveEncoding := seUTF8WithoutBOM
  else
    Memo.SaveEncoding := seAuto;

  if Memo.SaveEncoding <> OldSaveEncoding then
    Memo.ForceModifiedState;
end;

procedure TMainForm.FSaveAllClick(Sender: TObject);
var
  Memo: TIDEScintFileEdit;
begin
  for Memo in FFileMemos do
    if Memo.Used and Memo.Modified then
      SaveFile(Memo, False);
end;

procedure TMainForm.FPrintClick(Sender: TObject);

  procedure SetupNonDarkPrintStyler(var PrintStyler: TInnoSetupStyler; var PrintTheme: TTheme;
    var OldStyler: TScintCustomStyler; var OldTheme: TTheme);
  begin
    { Not the most pretty code, would ideally make a copy of FActiveMemo and print that instead or
      somehow convince Scintilla to use different print styles but don't know of a good way to do
      either. Using SC_PRINT_COLOURONWHITE doesn't help, this gives white on white in dark mode. }
    PrintStyler := TInnoSetupStyler.Create(nil);
    PrintTheme := TTheme.Create;
    PrintStyler.ISPPInstalled := ISPPInstalled;
    PrintStyler.Theme := PrintTheme;
    if not FTheme.Dark then
      PrintTheme.Typ := FTheme.Typ
    else
      PrintTheme.Typ := ttModernLight;
    OldStyler := FActiveMemo.Styler;
    OldTheme := FActiveMemo.Theme;
    FActiveMemo.Styler := PrintStyler;
    FActiveMemo.Theme := PrintTheme;
    FActiveMemo.UpdateThemeColorsAndStyleAttributes;
  end;

  procedure DeinitPrintStyler(const PrintStyler: TInnoSetupStyler; const PrintTheme: TTheme;
    const OldStyler: TScintCustomStyler; const OldTheme: TTheme);
  begin
    if (OldStyler <> nil) or (OldTheme <> nil) then begin
      if OldStyler <> nil then
        FActiveMemo.Styler := OldStyler;
      if OldTheme <> nil then
        FActiveMemo.Theme := OldTheme;
      FActiveMemo.UpdateThemeColorsAndStyleAttributes;
    end;
    if PrintTheme <> FTheme then
      PrintTheme.Free;
    PrintStyler.Free;
  end;

var
  PrintStyler: TInnoSetupStyler;
  OldStyler: TScintCustomStyler;
  PrintTheme, OldTheme: TTheme;
  HeaderMemo: TIDEScintFileEdit;
  FileTitle, S: String;
  pdlg: TPrintDlg;
  hdc: Windows.HDC;
  rectMargins, rectPhysMargins, rectSetup, rcw: TRect;
  ptPage, ptDpi: TPoint;
  headerLineHeight, footerLineHeight: Integer;
  fontHeader, fontFooter: HFONT;
  tm: TTextMetric;
  di: TDocInfo;
  lengthDoc, lengthDocMax, lengthPrinted: Integer;
  frPrint: TScintRangeToFormat;
  pageNum: Integer;
  printPage: Boolean;
  ta: UINT;
  sHeader, sFooter: String;
  pen, penOld: HPEN;
begin
  if FActiveMemo is TIDEScintFileEdit then
    HeaderMemo := TIDEScintFileEdit(FActiveMemo)
  else
    HeaderMemo := FMainMemo;
  sHeader := HeaderMemo.Filename;
  FileTitle := GetFileTitle(HeaderMemo.Filename);
  if HeaderMemo <> FActiveMemo then begin
    S := ' - ' + MemosTabSet.Tabs[MemoToTabIndex(FActiveMemo)];
    sHeader := Format('%s  %s', [sHeader, S]);
    FileTitle := Format('%s %s', [FileTitle, S]);
  end;
  sHeader := Format('%s - %s', [sHeader, DateTimeToStr(Now())]);

  { Based on SciTE 5.50's SciTEWin::Print }
  
  ZeroMemory(@pdlg, SizeOf(pdlg));
  pdlg.lStructSize := SizeOf(pdlg);
  pdlg.hwndOwner := Handle;
  pdlg.hInstance := hInstance;
  pdlg.Flags := PD_USEDEVMODECOPIES or PD_ALLPAGES or PD_RETURNDC;
  pdlg.nFromPage := 1;
  pdlg.nToPage := 1;
  pdlg.nMinPage := 1;
  pdlg.nMaxPage := $ffff; // We do not know how many pages in the document until the printer is selected and the paper size is known.
  pdlg.nCopies := 1;
  pdlg.hDC := 0;
  pdlg.hDevMode := FDevMode;
  pdlg.hDevNames := FDevNames;

  // See if a range has been selected
  var rangeSelection := FActiveMemo.Selection;
  if rangeSelection.StartPos = rangeSelection.EndPos then
    pdlg.Flags := pdlg.Flags or PD_NOSELECTION
  else
    pdlg.Flags := pdlg.Flags or PD_SELECTION;

  if not PrintDlg(pdlg) then
    Exit;

  PrintStyler := nil;
  PrintTheme := nil;
  OldStyler := nil;
  OldTheme := nil;
  try
    if FTheme.Dark then
      SetupNonDarkPrintStyler(PrintStyler, PrintTheme, OldStyler, OldTheme)
    else
      PrintTheme := FTheme;

    FDevMode := pdlg.hDevMode;
    FDevNames := pdlg.hDevNames;

    hdc := pdlg.hDC;

    // Get printer resolution
    ptDpi.x := GetDeviceCaps(hdc, LOGPIXELSX);    // dpi in X direction
    ptDpi.y := GetDeviceCaps(hdc, LOGPIXELSY);    // dpi in Y direction

    // Start by getting the physical page size (in device units).
    ptPage.x := GetDeviceCaps(hdc, PHYSICALWIDTH);   // device units
    ptPage.y := GetDeviceCaps(hdc, PHYSICALHEIGHT);  // device units

    // Get the dimensions of the unprintable
    // part of the page (in device units).
    rectPhysMargins.left := GetDeviceCaps(hdc, PHYSICALOFFSETX);
    rectPhysMargins.top := GetDeviceCaps(hdc, PHYSICALOFFSETY);

    // To get the right and lower unprintable area,
    // we take the entire width and height of the paper and
    // subtract everything else.
    rectPhysMargins.right := ptPage.x                       // total paper width
                             - GetDeviceCaps(hdc, HORZRES)  // printable width
                             - rectPhysMargins.left;        // left unprintable margin

    rectPhysMargins.bottom := ptPage.y                      // total paper height
                              - GetDeviceCaps(hdc, VERTRES) // printable height
                              - rectPhysMargins.top;        // right unprintable margin

    // At this point, rectPhysMargins contains the widths of the
    // unprintable regions on all four sides of the page in device units.

  (*
    // Take in account the page setup given by the user (if one value is not null)
    if (pagesetupMargin.left != 0 || pagesetupMargin.right != 0 ||
            pagesetupMargin.top != 0 || pagesetupMargin.bottom != 0) {
      GUI::Rectangle rectSetup;

      // Convert the hundredths of millimeters (HiMetric) or
      // thousandths of inches (HiEnglish) margin values
      // from the Page Setup dialog to device units.
      // (There are 2540 hundredths of a mm in an inch.)

      TCHAR localeInfo[3];
      GetLocaleInfo(LOCALE_USER_DEFAULT, LOCALE_IMEASURE, localeInfo, 3);

      if (localeInfo[0] == '0') { // Metric system. '1' is US System   *)
        rectSetup.left := MulDiv(500 {pagesetupMargin.left}, ptDpi.x, 2540);
        rectSetup.top := MulDiv(500 {pagesetupMargin.top}, ptDpi.y, 2540);
        rectSetup.right := MulDiv(500 {pagesetupMargin.right}, ptDpi.x, 2540);
        rectSetup.bottom  := MulDiv(500 {pagesetupMargin.bottom}, ptDpi.y, 2540);
      (* } else {
        rectSetup.left  = MulDiv(pagesetupMargin.left, ptDpi.x, 1000);
        rectSetup.top = MulDiv(pagesetupMargin.top, ptDpi.y, 1000);
        rectSetup.right = MulDiv(pagesetupMargin.right, ptDpi.x, 1000);
        rectSetup.bottom  = MulDiv(pagesetupMargin.bottom, ptDpi.y, 1000);
      } *)

      // Don't reduce margins below the minimum printable area
      rectMargins.left := Max(rectPhysMargins.left, rectSetup.left);
      rectMargins.top := Max(rectPhysMargins.top, rectSetup.top);
      rectMargins.right := Max(rectPhysMargins.right, rectSetup.right);
      rectMargins.bottom := Max(rectPhysMargins.bottom, rectSetup.bottom);
  (*
    } else {
      rectMargins := rectPhysMargins;
    }
  *)

    // rectMargins now contains the values used to shrink the printable
    // area of the page.

    // Convert device coordinates into logical coordinates
    DPtoLP(hdc, rectMargins, 2);
    DPtoLP(hdc, rectPhysMargins, 2);

    // Convert page size to logical units and we're done!
    DPtoLP(hdc, ptPage, 1);

    headerLineHeight := MulDiv(9, ptDpi.y, 72);
    fontHeader := CreateFont(headerLineHeight, 0, 0, 0, FW_REGULAR, 1, 0, 0, 0, 0, 0, 0, 0, PChar(FActiveMemo.Font.Name));
    SelectObject(hdc, fontHeader);
    GetTextMetrics(hdc, &tm);
    headerLineHeight := tm.tmHeight + tm.tmExternalLeading;

    footerLineHeight := MulDiv(9, ptDpi.y, 72);
    fontFooter := CreateFont(footerLineHeight, 0, 0, 0, FW_REGULAR, 0, 0, 0, 0, 0, 0, 0, 0, PChar(FActiveMemo.Font.Name));
    SelectObject(hdc, fontFooter);
    GetTextMetrics(hdc, &tm);
    footerLineHeight := tm.tmHeight + tm.tmExternalLeading;

    ZeroMemory(@di, SizeOf(di));
    di.cbSize := SizeOf(di);
    di.lpszDocName  := PChar(FileTitle);
    di.lpszOutput := nil;
    di.lpszDatatype := nil;
    di.fwType := 0;

    if StartDoc(hdc, &di) < 0 then begin
      DeleteDC(hdc);
      DeleteObject(fontHeader);
      DeleteObject(fontFooter);
      MsgBox(LFmtMessage(SCompilerPrinterDocumentStartError), LFmtMessage(SCompilerFormCaption), mbError, MB_OK);
      Exit;
    end;

    lengthDocMax := FActiveMemo.GetRawTextLength;
    // PD_SELECTION -> requested to print selection.
    lengthDoc := IfThen((pdlg.Flags and PD_SELECTION) <> 0, rangeSelection.EndPos, lengthDocMax);
    lengthPrinted := IfThen((pdlg.Flags and PD_SELECTION) <> 0, rangeSelection.StartPos, 0);

    // We must subtract the physical margins from the printable area
    frPrint.hdc := hdc;
    frPrint.hdcTarget := hdc;
    frPrint.rc.left := rectMargins.left - rectPhysMargins.left;
    frPrint.rc.top := rectMargins.top - rectPhysMargins.top;
    frPrint.rc.right := ptPage.x - rectMargins.right - rectPhysMargins.left;
    frPrint.rc.bottom := ptPage.y - rectMargins.bottom - rectPhysMargins.top;
    frPrint.rcPage.left := 0;
    frPrint.rcPage.top := 0;
    frPrint.rcPage.right := ptPage.x - rectPhysMargins.left - rectPhysMargins.right - 1;
    frPrint.rcPage.bottom := ptPage.y - rectPhysMargins.top - rectPhysMargins.bottom - 1;
    frPrint.rc.top := frPrint.rc.top + headerLineHeight + headerLineHeight div 2;
    frPrint.rc.bottom := frPrint.rc.bottom - (footerLineHeight + footerLineHeight div 2);

    // Print each page
    pageNum := 1;

    while lengthPrinted < lengthDoc do begin
      printPage := ((pdlg.Flags and PD_PAGENUMS) = 0) or
                   ((pageNum >= pdlg.nFromPage) and (pageNum <= pdlg.nToPage));

      sFooter := Format('- %d -', [pageNum]);

      if printPage then begin
        StartPage(hdc);

        SetTextColor(hdc, TColorRef(ColorToRGB(PrintTheme.Colors[tcFore])));
        SetBkColor(hdc, TColorRef(ColorToRGB(PrintTheme.Colors[tcBack])));
        SelectObject(hdc, fontHeader);
        ta := SetTextAlign(hdc, TA_BOTTOM);
        rcw := Rect(frPrint.rc.left, frPrint.rc.top - headerLineHeight - headerLineHeight div 2,
                    frPrint.rc.right, frPrint.rc.top - headerLineHeight div 2);
        rcw.bottom := rcw.top + headerLineHeight;
        ExtTextOut(hdc, frPrint.rc.left + 5, frPrint.rc.top - headerLineHeight div 2,
                   ETO_OPAQUE, rcw, sHeader, Length(sHeader), nil);
        SetTextAlign(hdc, ta);
        pen := CreatePen(0, 1, GetTextColor(hdc));
        penOld := SelectObject(hdc, pen);
        MoveToEx(hdc, frPrint.rc.left, frPrint.rc.top - headerLineHeight div 4, nil);
        LineTo(hdc, frPrint.rc.right, frPrint.rc.top - headerLineHeight div 4);
        SelectObject(hdc, penOld);
        DeleteObject(pen);
      end;

      frPrint.chrg.StartPos := lengthPrinted;
      frPrint.chrg.EndPos := lengthDoc;

      lengthPrinted := FActiveMemo.FormatRange(printPage, @frPrint);

      if printPage then begin
        SetTextColor(hdc, TColorRef(ColorToRGB(PrintTheme.Colors[tcFore])));
        SetBkColor(hdc, TColorRef(ColorToRGB(PrintTheme.Colors[tcBack])));
        SelectObject(hdc, fontFooter);
        ta := SetTextAlign(hdc, TA_TOP);
        rcw := Rect(frPrint.rc.left, frPrint.rc.bottom + footerLineHeight div 2,
                    frPrint.rc.right, frPrint.rc.bottom + footerLineHeight + footerLineHeight div 2);
        ExtTextOut(hdc, frPrint.rc.left + 5, frPrint.rc.bottom + footerLineHeight div 2,
                   ETO_OPAQUE, rcw, sFooter, Length(sFooter), nil);
        SetTextAlign(hdc, ta);
        pen := CreatePen(0, 1, GetTextColor(hdc));
        penOld := SelectObject(hdc, pen);
        MoveToEx(hdc, frPrint.rc.left, frPrint.rc.bottom + footerLineHeight div 4, nil);
        LineTo(hdc, frPrint.rc.right, frPrint.rc.bottom + footerLineHeight div 4);
        SelectObject(hdc, penOld);
        DeleteObject(pen);

        EndPage(hdc);
      end;
      Inc(pageNum);

      if ((pdlg.Flags and PD_PAGENUMS) <> 0) and (pageNum > pdlg.nToPage) then
        Break;
    end;

    FActiveMemo.FormatRange(False, nil);

    EndDoc(hdc);
    DeleteDC(hdc);
    DeleteObject(fontHeader);
    DeleteObject(fontFooter);
  finally
    DeinitPrintStyler(PrintStyler, PrintTheme, OldStyler, OldTheme);
  end;
end;

procedure TMainForm.FClearRecentClick(Sender: TObject);
begin
  if MsgBox(LFmtMessage(SCompilerClearRecentFilesConfirm),
    LFmtMessage(SCompilerFormCaption), mbConfirmation, MB_YESNO or MB_DEFBUTTON2) <> IDNO then
      ClearMRUMainFilesList;
end;

procedure TMainForm.FMRUClick(Sender: TObject);
var
  I: Integer;
begin
  if ConfirmCloseFile(True) then
    for I := 0 to High(FMRUMainFilesMenuItems) do
      if FMRUMainFilesMenuItems[I] = Sender then begin
        OpenMRUMainFile(FMRUMainFilesList[I]);
        Break;
      end;
end;

procedure TMainForm.FExitClick(Sender: TObject);
begin
  Close;
end;

procedure TMainForm.EMenuClick(Sender: TObject);
begin
  UpdateEditMenu(Sender as TMenuItem);
end;

procedure TMainForm.EUndoClick(Sender: TObject);
begin
  FActiveMemo.Undo;
end;

procedure TMainForm.ERedoClick(Sender: TObject);
begin
  FActiveMemo.Redo;
end;

procedure TMainForm.ECutClick(Sender: TObject);
begin
  FActiveMemo.CutToClipboard;
end;

procedure TMainForm.ECopyClick(Sender: TObject);
begin
  FActiveMemo.CopyToClipboard;
end;

procedure TMainForm.EPasteClick(Sender: TObject);
begin
  if not MultipleSelectionPasteFromClipboard(FActiveMemo) then
    FActiveMemo.PasteFromClipboard;
end;

procedure TMainForm.EDeleteClick(Sender: TObject);
begin
  FActiveMemo.ClearSelection;
end;

procedure TMainForm.ESelectAllClick(Sender: TObject);
begin
  FActiveMemo.SelectAll;
end;

procedure TMainForm.ESelectAllOccurrencesClick(Sender: TObject);
begin
  { Might be called even if ESelectAllOccurrences.Enabled would be False in EMenuClick }
  FActiveMemo.SelectionMode := ssmStream; { Also see AddCursorsToLineEnds }
  if FActiveMemo.SelEmpty then begin
    { If the selection is empty then SelectAllOccurrences will actually just select
      the word at caret which is not what we want, so preselect this word ourselves }
    var Range := FActiveMemo.WordAtCaretRange;
    if Range.StartPos <> Range.EndPos then
      FActiveMemo.SetSingleSelection(Range.EndPos, Range.StartPos);
  end;
  FActiveMemo.SelectAllOccurrences([sfoMatchCase]);
end;

procedure TMainForm.ESelectNextOccurrenceClick(Sender: TObject);
begin
  { Might be called even if ESelectNextOccurrence.Enabled would be False in EMenuClick }
  FActiveMemo.SelectionMode := ssmStream; { Also see AddCursorsToLineEnds }
  FActiveMemo.SelectNextOccurrence([sfoMatchCase]);
end;

procedure TMainForm.EToggleLinesCommentClick(Sender: TObject);
begin
  ToggleLinesComment(FActiveMemo);
end;

procedure TMainForm.EBraceMatchClick(Sender: TObject);
begin
  FActiveMemo.BraceMatch;
end;

procedure TMainForm.ESelectAllFindMatchesClick(Sender: TObject);
begin
  { Might be called even if ESelectAllFindMatches.Enabled would be False in EMenuClick }
  if FLastFindText <> '' then begin
    FLastFindRegEx := FOptions.FindRegEx;
    if TestLastFindOptions then
      SelectAllFindMatches(FActiveMemo);
  end;
end;

procedure TMainForm.VMenuClick(Sender: TObject);
begin
  UpdateViewMenu(Sender as TMenuItem);
end;

procedure TMainForm.VNextTabClick(Sender: TObject);
var
  NewTabIndex: Integer;
begin
  NewTabIndex := MemosTabSet.TabIndex+1;
  if NewTabIndex >= MemosTabSet.Tabs.Count then
    NewTabIndex := 0;
  MemosTabSet.TabIndex := NewTabIndex;
end;

procedure TMainForm.VPreviousTabClick(Sender: TObject);
var
  NewTabIndex: Integer;
begin
  NewTabIndex := MemosTabSet.TabIndex-1;
  if NewTabIndex < 0 then
    NewTabIndex := MemosTabSet.Tabs.Count-1;
  MemosTabSet.TabIndex := NewTabIndex;
end;

procedure TMainForm.CloseTab(const TabIndex: Integer);
begin
  var Memo := TabIndexToMemo(TabIndex, MemosTabSet.Tabs.Count-1);
  var MemoWasActiveMemo := Memo = FActiveMemo;

  MemosTabSet.Tabs.Delete(TabIndex); { This will not change MemosTabset.TabIndex }
  MemosTabSet.Hints.Delete(TabIndex);
  MemosTabSet.CloseButtons.Delete(TabIndex);

  FHiddenFiles.Add((Memo as TIDEScintFileEdit).Filename);
  InvalidateStatusPanel(spHiddenFilesCount);
  BuildAndSaveKnownIncludedAndHiddenFiles;

  { Because MemosTabSet.Tabs and FHiddenFiles have both been updated now,
    hereafter setting TabIndex will not select the memo we're closing
    even if it's not hidden yet because TabIndexToMemo as called by
    MemosTabSetClick will skip it }

  if MemoWasActiveMemo then begin
    if MemosTabSet.Tabs.Count > 1 then begin
      { Select next tab, except when we're already at the end. Avoiding flicker by
        doing this before hiding old active memo. We do this in a dirty way by
        clicking two tabs while making sure TabSetClick doesn't see the first
        'fake' one. }
      FIgnoreTabSetClick := True;
      try
        VNextTabClick(Self);
      finally
        FIgnoreTabSetClick := False;
      end;
      VPreviousTabClick(Self);
    end else
      MemosTabSet.TabIndex := 0;
    Memo.CancelAutoCompleteAndCallTip;
    Memo.Visible := False;
  end else if TabIndex < MemosTabset.TabIndex then
    MemosTabSet.TabIndex := MemosTabset.TabIndex-1; { Reselect old selected tab }
end;

procedure TMainForm.VCloseCurrentTabClick(Sender: TObject);
begin
  CloseTab(MemosTabSet.TabIndex);
end;

procedure TMainForm.ReopenTabOrTabs(const HiddenFileIndex: Integer;
  const Activate: Boolean);
begin
  var ReopenFilename: String;
  if HiddenFileIndex >= 0 then begin
    ReopenFilename := FHiddenFiles[HiddenFileIndex];
    FHiddenFiles.Delete(HiddenFileIndex);
  end else begin
    ReopenFilename := FHiddenFiles[0];
    FHiddenFiles.Clear;
  end;
  InvalidateStatusPanel(spHiddenFilesCount);

  UpdatePreprocMemos;
  BuildAndSaveKnownIncludedAndHiddenFiles;

  { Activate the memo if requested }
  if Activate then begin
    for var Memo in FFileMemos do begin
      if Memo.Used and PathSame(Memo.Filename, ReopenFilename) then begin
        MemosTabSet.TabIndex := MemoToTabIndex(memo);
        Break;
      end;
    end
  end;
end;

procedure TMainForm.ReopenTabClick(Sender: TObject);
begin
  ReopenTabOrTabs(Integer((Sender as TMenuItem).Tag), True);
end;

procedure TMainForm.VReopenTabsClick(Sender: TObject);
begin
  ReopenTabOrTabs(-1, True);
end;

procedure TMainForm.VZoomInClick(Sender: TObject);
begin
  FActiveMemo.ZoomIn; { MemoZoom will zoom the other memos }
end;

procedure TMainForm.VZoomOutClick(Sender: TObject);
begin
  FActiveMemo.ZoomOut;
end;

procedure TMainForm.VZoomResetClick(Sender: TObject);
begin
  FActiveMemo.Zoom := 0;
end;

procedure TMainForm.VToolbarClick(Sender: TObject);
begin
  ToolbarPanel.Visible := not ToolbarPanel.Visible;
end;

procedure TMainForm.VStatusBarClick(Sender: TObject);
begin
  StatusBar.Visible := not StatusBar.Visible;
end;

procedure TMainForm.VWordWrapClick(Sender: TObject);
begin
  { Scintilla keeps widening the scroll width while word wrap is on, and uses it
    again once word wrap is off. Resetting it while word wrap is still on sets it
    to 1, and the next paint then widens it to fit the lines in view. Resetting it
    afterwards would measure lines which are still wrapped, because Scintilla only
    unwraps on the paint. }
  if FOptions.WordWrap then
    FActiveMemo.ResetScrollWidth;
  FOptions.WordWrap := not FOptions.WordWrap;
  SyncEditorOptions;
  UpdateMinimapReservationsAndLayout; { See CalculateMinimapWidths }
  SaveBooleanOption('WordWrap', FOptions.WordWrap);
end;

procedure TMainForm.SetStatusPanelVisible(const AVisible: Boolean);
begin
  if StatusPanel.Visible <> AVisible then begin
    const CaretWasInView =
      FActiveMemo.IsPositionInViewVertically(FActiveMemo.CaretPosition);
    if AVisible then begin
      { Ensure the status panel height isn't out of range before showing }
      UpdateStatusPanelHeight(StatusPanel.Height);
      StatusSplitPanel.Top := ClientHeight;
      StatusPanel.Top := ClientHeight;
    end else begin
      if StatusPanel.ContainsControl(ActiveControl) then
        ActiveControl := FActiveMemo;
    end;
    StatusSplitPanel.Visible := AVisible;
    StatusPanel.Visible := AVisible;
    if AVisible and CaretWasInView then begin
      { If the caret was in view, make sure it still is }
      FActiveMemo.ScrollCaretIntoView;
    end;
  end;
end;

procedure TMainForm.SetInspectorActiveFactory;
begin
  { Also see SyncInspectorOptions }
  FInspector.SetActiveFactory(LiveScriptObjectFactoryForMemo(FActiveMemo),
    FOptions.InspectorShowAllKnownDirectives and (FActiveMemo = FMainMemo),
    FOptions.InspectorShowAllKnownDirectives and (FActiveMemo <> FMainMemo));
end;

procedure TMainForm.SetInspectorVisible(const AVisible: Boolean);
begin
  if InspectorPanel.Visible <> AVisible then begin
    { With word wrap on, the width change can move the caret vertically through
      rewrapping, both when showing and when hiding. With word wrap off, the
      horizontal scrollbar can appear over the caret's line, which
      TIDEScintEdit.Resize handles. Horizontal changes with word wrap off are
      left alone: restoring those would scroll the line starts out of view,
      which is just as bad or even worse. Also the code for it would require
      recomputing virtual space positioning. }
    const KeepCaretInView = FOptions.WordWrap and
      FActiveMemo.IsPositionInViewVertically(FActiveMemo.CaretPosition);
    if AVisible then begin
      { Ensure the inspector width isn't out of range before showing }
      if FAllowUpdateInspectorPanelWidth then
        UpdateInspectorPanelWidth(InspectorPanel.Width);
      InspectorSplitPanel.Left := ClientWidth;
      InspectorPanel.Left := ClientWidth;
      { Update contents }
      SetInspectorActiveFactory;
    end else begin
      { If an in-place editor is active it will lose focus after the next
        focus change, which causes it to show an error on bad input.
        Call ForceFinishEdit to accept good input and reject bad input. }
      FInspector.ForceFinishEdit;
      if InspectorPanel.ContainsControl(ActiveControl) then
        ActiveControl := FActiveMemo;
    end;
    InspectorSplitPanel.Visible := AVisible;
    InspectorPanel.Visible := AVisible;
    if KeepCaretInView then
      FActiveMemo.ScrollCaretIntoView;
  end;
  VInspector.Checked := AVisible;
end;

procedure TMainForm.VInspectorClick(Sender: TObject);
begin
  SetInspectorVisible(not InspectorPanel.Visible);
end;

procedure TMainForm.SetNavigatorActiveFactory;
begin
  FNavigator.SetActiveFactory(LiveScriptObjectFactoryForMemo(FActiveMemo));
end;

procedure TMainForm.SetNavigatorVisible(const AVisible: Boolean);
begin
  if NavigatorPanel.Visible <> AVisible then begin
    const CaretWasInView =
      FActiveMemo.IsPositionInViewVertically(FActiveMemo.CaretPosition);
    if AVisible then
      SetNavigatorActiveFactory { Update contents }
    else if NavigatorPanel.ContainsControl(ActiveControl) then
      ActiveControl := FActiveMemo;
    NavigatorPanel.Visible := AVisible;
    if StatusPanel.Visible then begin { Note: Still False when called by ReadAndApplyConfig }
      { The navigator changed the room left for the memo, so reclamp an
        output pane at maximum height. When the pane is shown later,
        SetStatusPanelVisible reclamps. }
      UpdateStatusPanelHeight(StatusPanel.Height);
    end;
    if AVisible and CaretWasInView then begin
      { If the caret was in view, make sure it still is }
      FActiveMemo.ScrollCaretIntoView;
    end;
  end;
  VNavigator.Checked := AVisible;
end;

procedure TMainForm.VNavigatorClick(Sender: TObject);
begin
  SetNavigatorVisible(not NavigatorPanel.Visible);
end;

procedure TMainForm.NavigatorPopupMenuClick(Sender: TObject);
begin
  UpdateNavigatorPopupMenu(Sender as TMenuItem);
end;

procedure TMainForm.PNavigatorSortRoutinesClick(Sender: TObject);
begin
  FOptions.NavigatorSortRoutines := not FOptions.NavigatorSortRoutines;
  SyncNavigatorOptions;
  SaveBooleanOption('NavigatorSortRoutines', FOptions.NavigatorSortRoutines);
end;

procedure TMainForm.SetMinimapVisible(const AVisible: Boolean);
begin
  if FMinimap.Visible <> AVisible then begin
    { Showing or hiding the minimap changes the width of the memos' text. See
      SetInspectorVisible for why this keeps the caret in view only with word
      wrap on. }
    const KeepCaretInView = FOptions.WordWrap and
      FActiveMemo.IsPositionInViewVertically(FActiveMemo.CaretPosition);
    if AVisible then
      FMinimap.SetMemo(FActiveMemo);
    FMinimap.Visible := AVisible;
    UpdateMinimapReservationsAndLayout;
    if not AVisible and not FActiveMemo.WordWrap then begin
      { Hide the horizontal scrollbar if no line is too wide anymore. Resets only if
        all lines fit vertically, because otherwise a line out of view can still be
        too wide. }
      FActiveMemo.ResetScrollWidth(True);
    end;
    if KeepCaretInView then
      FActiveMemo.ScrollCaretIntoView;
  end;
  VMinimap.Checked := AVisible;
end;

procedure TMainForm.VMinimapClick(Sender: TObject);
begin
  SetMinimapVisible(not FMinimap.Visible);
end;

procedure TMainForm.MinimapPopupMenuClick(Sender: TObject);
begin
  UpdateMinimapPopupMenu(Sender as TMenuItem);
end;

procedure TMainForm.PMinimapAlwaysShowSliderClick(Sender: TObject);
begin
  FOptions.MinimapAlwaysShowSlider := not FOptions.MinimapAlwaysShowSlider;
  SyncMinimapOptions;
  SaveBooleanOption('MinimapAlwaysShowSlider', FOptions.MinimapAlwaysShowSlider);
end;

procedure TMainForm.PMinimapShowOnLeftClick(Sender: TObject);
begin
  FOptions.MinimapShowOnLeft := not FOptions.MinimapShowOnLeft;
  UpdateMinimapReservationsAndLayout;
  SaveBooleanOption('MinimapShowOnLeft', FOptions.MinimapShowOnLeft);
end;

function GetVScrollWidthIfHidden(const Memo: TScintEdit): Integer;
begin
  { See the explanation in GetMinimapReservation below }
  if GetWindowLong(Memo.Handle, GWL_STYLE) and WS_VSCROLL = 0 then
    Result := Memo.GetSystemMetrics(SM_CXVSCROLL)
  else
    Result := 0;
end;

function TMainForm.GetMinimapWidths(const AMemo: TIDEScintEdit): TMinimapWidths;

  function GetTypicalHalfwidthCharWidth(const Edit: TScintEdit): Double;
  begin
    { Like VS Code, measures 'n' repeated 256 times, see
      FontMeasurementsImpl._actualReadFontInfo, and DomCharWidthReader._render
      and _readFromDomElements. This only matters for fractional character
      widths, which GDI doesn't have. Currently GDI is used, so the repeat has
      no effect. }
    const RepeatCount = 256;
    Result := Edit.GetTextWidth(STYLE_DEFAULT,
      AnsiString(StringOfChar('n', RepeatCount))) / RepeatCount;
  end;

begin
  var MemoAndMinimapWidth: Integer;
  if FOptions.MinimapShowOnLeft then
    MemoAndMinimapWidth := MemoPanel.ClientWidth { Minimap and memo are side-by-side }
  else
    MemoAndMinimapWidth := AMemo.Width; { Minimap is inside memo }

  var MemoGutterWidth := AMemo.LeftBlankMarginWidth;
  for var Margin := 0 to AMemo.MarginCount-1 do
    Inc(MemoGutterWidth, AMemo.MarginWidth[Margin]);

  { Always passes the vertical scrollbar's width, even while it's hidden:
    otherwise the reservation could show or hide it through rewrapping }
  Result := CalculateMinimapWidths(MemoAndMinimapWidth, MemoGutterWidth,
    AMemo.GetSystemMetrics(SM_CXVSCROLL), GetTypicalHalfwidthCharWidth(AMemo),
    GetTypicalHalfwidthCharWidth(FMinimap), fsItalic in AMemo.Font.Style, FOptions.WordWrap,
    MinimapMaxColumn, MinimapGutterWidth);
end;

procedure TMainForm.UpdateMinimapReservation(const AMemo: TIDEScintEdit);

  function GetMinimapReservation(const MinimapWidths: TMinimapWidths): Integer;
  { Returns the width AMemo should reserve right of its text, inside its client area.
    A shown vertical scrollbar already makes the client area smaller, so the
    reservation leaves it out. A hidden one leaves its space to the client area,
    so then the reservation includes that space. This keeps the memo's text width
    the same when the scrollbar shows or hides, so word wrap never rewraps the
    text, which could show or hide the scrollbar again. }
  begin
    Result := MinimapWidths.BlankWidth + GetVScrollWidthIfHidden(AMemo);
    if not FOptions.MinimapShowOnLeft then
      Inc(Result, MinimapWidths.MinimapWidth);
  end;

begin
  var Reservation := 0;
  var LeftMargin := 0;
  const MinimapVisible = (FMinimap <> nil) and FMinimap.Visible;
  if MinimapVisible then begin
    const MinimapWidths = GetMinimapWidths(AMemo);
    Reservation := GetMinimapReservation(MinimapWidths);
    if FOptions.MinimapShowOnLeft then
      LeftMargin := MinimapWidths.MinimapWidth; { See below: VCL margin, not Scintilla }
  end;

  { The check avoids rewrapping all text when it's not needed, like when only
    the height changes: setting RightBlankMarginWidth always invalidates the
    layout, and with word wrap on that rewraps all text }
  if AMemo.RightBlankMarginWidth <> Reservation then
    AMemo.RightBlankMarginWidth := Reservation; { Scintilla margin }
  AMemo.VerticalScrollBarWidthReserved := MinimapVisible; { See GetMinimapReservation }

  AMemo.Margins.Left := TMarginSize(LeftMargin);
end;

procedure TMainForm.UpdateMinimapReservationsAndLayout;
begin
  for var Memo in FMemos do
    UpdateMinimapReservation(Memo);
  UpdateMinimapLayout;
end;

procedure TMainForm.UpdateMinimapLayout;
begin
  if (FMinimap <> nil) and FMinimap.Visible then begin
    const MinimapWidth = GetMinimapWidths(FActiveMemo).MinimapWidth;
    if FOptions.MinimapShowOnLeft then
      FMinimap.SetBounds(FActiveMemo.Left - MinimapWidth, FActiveMemo.Top,
        MinimapWidth, FActiveMemo.Height)
    else
      FMinimap.SetBounds(FActiveMemo.Left + FActiveMemo.ClientWidth -
        GetVScrollWidthIfHidden(FActiveMemo) - MinimapWidth, FActiveMemo.Top,
          MinimapWidth, FActiveMemo.ClientHeight);
    UpdateMinimapShadow;
    FMinimap.SyncScrollPosition;
  end;
end;

procedure TMainForm.UpdateMinimapShadow;
begin
  if (FMinimap <> nil) and FMinimap.Visible then begin
    { Like VS Code, only show the shadow while the memo can scroll further right,
      see render in its minimap.ts }
    FMinimap.ShowShadow := not FOptions.MinimapShowOnLeft and not FOptions.WordWrap and
      FActiveMemo.IsHorizontalScrollBarShown and
      (FActiveMemo.XOffset + FActiveMemo.GetTextAreaWidth < FActiveMemo.ScrollWidth);
  end;
end;

procedure TMainForm.FocusNavigator(const AOpenDropDown: Boolean);
begin
  if NavigatorPanel.Visible then begin
    var ComboBox := NavigatorComboBox;
    if NavigatorComboBox2.Visible then
      ComboBox := NavigatorComboBox2;
    ActiveControl := ComboBox;
    if AOpenDropDown then
      ComboBox.DroppedDown := True;
  end;
end;

procedure TMainForm.VNavigatorFocusClick(Sender: TObject);
begin
  FocusNavigator(Sender = VNavigatorFocusAndSelect);
end;

procedure TMainForm.VHideStatusPanelClick(Sender: TObject);
begin
  SetStatusPanelVisible(False);
end;

procedure TMainForm.VCompilerOutputClick(Sender: TObject);
begin
  OutputTabSet.TabIndex := tiCompilerOutput;
  SetStatusPanelVisible(True);
end;

procedure TMainForm.VDebugOutputClick(Sender: TObject);
begin
  OutputTabSet.TabIndex := tiDebugOutput;
  SetStatusPanelVisible(True);
end;

procedure TMainForm.VDebugCallStackClick(Sender: TObject);
begin
  OutputTabSet.TabIndex := tiDebugCallStack;
  SetStatusPanelVisible(True);
end;

procedure TMainForm.VFindResultsClick(Sender: TObject);
begin
  OutputTabSet.TabIndex := tiFindResults;
  SetStatusPanelVisible(True);
end;

procedure TMainForm.BMenuClick(Sender: TObject);
begin
  UpdateBuildMenu(Sender as TMenuItem);
end;

procedure TMainForm.BCompileClick(Sender: TObject);
begin
  CompileFile('', False);
end;

procedure TMainForm.BStopCompileClick(Sender: TObject);
begin
  SetAppTaskbarProgressState(tpsPaused);
  try
    if MsgBox(LFmtMessage(SCompilerAbortCompileConfirm), LFmtMessage(SCompilerFormCaption),
       mbConfirmation, MB_YESNO or MB_DEFBUTTON2) <> IDNO then
      FCompileWantAbort := True;
  finally
    SetAppTaskbarProgressState(tpsNormal);
  end;
end;

procedure TMainForm.BLowPriorityClick(Sender: TObject);
begin
  FOptions.LowPriorityDuringCompile := not FOptions.LowPriorityDuringCompile;
  { If a compile is already in progress, change the priority now }
  if FCompiling then
    SetLowPriority(FOptions.LowPriorityDuringCompile, FSavePriorityClass);
end;

procedure TMainForm.BOutputDisabledClick(Sender: TObject);
begin
  BOutputDisabled.Checked := not BOutputDisabled.Checked;
end;

procedure TMainForm.BNoCompressionClick(Sender: TObject);
begin
  BNoCompression.Checked := not BNoCompression.Checked;
end;

procedure TMainForm.BNoSigningClick(Sender: TObject);
begin
  BNoSigning.Checked := not BNoSigning.Checked;
end;

procedure TMainForm.BNoSignCheckClick(Sender: TObject);
begin
  BNoSignCheck.Checked := not BNoSignCheck.Checked;
end;

procedure TMainForm.BOpenOutputFolderClick(Sender: TObject);
begin
  LaunchFileOrURL(AddBackslash(GetSystemWinDir) + 'explorer.exe',
    Format('/select,"%s"', [FCompiledExe]));
end;

procedure TMainForm.HMenuClick(Sender: TObject);
begin
  UpdateHelpMenu(Sender as TMenuItem);
end;

procedure TMainForm.HPurchaseClick(Sender: TObject);
begin
  if IsLicensed then
    if MsgBox(LFmtMessage(SCompilerCopyLicenseKeyBeforePurchase),
       LFmtMessage(SCompilerFormCaption), mbConfirmation, MB_YESNO) = IDYES then
      ClipBoard.AsText := GetChunkedLicenseKey;
  LaunchFileOrURL('https://jrsoftware.org/inno-setup/purchase');
end;

procedure TMainForm.HRegisterClick(Sender: TObject);
begin
  const LicenseKeyForm = TLicenseKeyForm.Create(Application);
  try
    if LicenseKeyForm.ShowModal = mrOk then begin

      WriteLicense;
      UpdateCaption;

      MsgBox(LFmtMessage(SCompilerLicenseRegisterSuccess, [GetLicenseDescription('', SNewLine2)]),
        LFmtMessage(SCompilerFormCaption), mbInformation, MB_OK);
    end;
  finally
    LicenseKeyForm.Free;
  end;
end;

procedure TMainForm.HUnregisterClick(Sender: TObject);
begin
  if MsgBox(LFmtMessage(SCompilerRemoveLicenseConfirm),
    LFmtMessage(SCompilerFormCaption), mbConfirmation, MB_YESNO or MB_DEFBUTTON2) <> IDNO then begin

    RemoveLicense;
    UpdateCaption;

    const Ini = TConfigIniFile.Create;
    try
      const AskAgainDateAsInt = FormatDateTime('yyyymmdd', IncDay(IncMonth(Date, 6), -1)).ToInteger;
      Ini.WriteInteger('UpdatePanel', 'Purchase', AskAgainDateAsInt);
    finally
      Ini.Free;
    end;
 
    MsgBox(LFmtMessage(SCompilerLicenseKeyRemoved), LFmtMessage(SCompilerFormCaption), mbInformation, MB_OK);
  end;
end;

procedure TMainForm.HDonateClick(Sender: TObject);
begin
  OpenDonateSite;
end;

procedure TMainForm.HShortcutsDocClick(Sender: TObject);
begin
  if Assigned(HtmlHelp) then
    HtmlHelp(GetDesktopWindow, PChar(GetHelpFile), HH_DISPLAY_TOPIC, DWORD_PTR(PChar('topic_compformshortcuts.htm')));
end;

procedure TMainForm.HRegExDocClick(Sender: TObject);
begin
  if Assigned(HtmlHelp) then
    HtmlHelp(GetDesktopWindow, PChar(GetHelpFile), HH_DISPLAY_TOPIC, DWORD_PTR(PChar('topic_compformregex.htm')));
end;

procedure TMainForm.HDocClick(Sender: TObject);
begin
  if Assigned(HtmlHelp) then
    HtmlHelp(GetDesktopWindow, PChar(GetHelpFile), HH_DISPLAY_TOPIC, 0);
end;

procedure TMainForm.HExamplesClick(Sender: TObject);
begin
  LaunchFileOrURL(PathExtractPath(NewParamStr(0)) + 'Examples');
end;

procedure TMainForm.HFaqClick(Sender: TObject);
begin
  LaunchFileOrURL(PathExtractPath(NewParamStr(0)) + 'isfaq.url');
end;

procedure TMainForm.HWhatsNewClick(Sender: TObject);
begin
  LaunchFileOrURL(PathExtractPath(NewParamStr(0)) + {$IFDEF DEBUG} '..\..\' + {$ENDIF} 'whatsnew.htm');
end;

procedure TMainForm.HWebsiteClick(Sender: TObject);
begin
  LaunchFileOrURL('https://jrsoftware.org/inno-setup');
end;

procedure TMainForm.HMailingListClick(Sender: TObject);
begin
  OpenMailingListSite;
end;

procedure TMainForm.HISPPDocClick(Sender: TObject);
begin
  if Assigned(HtmlHelp) then
    HtmlHelp(GetDesktopWindow, PChar(GetHelpFile), HH_DISPLAY_TOPIC, DWORD_PTR(PChar('topic_isppoverview.htm')));
end;

procedure TMainForm.HAboutClick(Sender: TObject);
var
  S: String;
begin
  { Removing the About box or modifying any existing text inside it is a
    violation of the Inno Setup license agreement; see LICENSE.TXT.
    However, adding additional lines to the About box is permitted, as long as
    they are placed below the original copyright notice. }
  S := FCompilerVersion.Title + ' Compiler version ' +
    String(FCompilerVersion.Version) + SNewLine;
  if FCompilerVersion.Title <> 'Inno Setup' then
    S := S + (SNewLine + 'Based on Inno Setup' + SNewLine);
  S := S + ('Copyright (C) 1997-2026 Jordan Russell' + SNewLine +
    'Portions Copyright (C) 2000-2026 Martijn Laan' + SNewLine +
    'All rights reserved.' + SNewLine2 +
    'Inno Setup home page:' + SNewLine +
    'https://www.innosetup.com/' + SNewLine2 +
    'Refer to LICENSE.TXT for conditions of distribution and use.');
  S := S + SNewLine2 + GetLicenseDescription('Registered commercial license:' + SNewLine, SNewLine);
  MsgBox(S, 'About ' + FCompilerVersion.Title, mbInformation, MB_OK);
end;

procedure TMainForm.WMStartCommandLineCompile(var Message: TMessage);
var
  Code: Integer;
begin
  UpdateStatusPanelHeight(ClientHeight);
  Code := 0;
  try
    try
      CompileFile(CommandLineFilename, True);
    except
      Code := 2;
      Application.HandleException(Self);
    end;
  finally
    System.ExitCode := Code;
    Halt;
  end;
end;

procedure TMainForm.WMStartCommandLineWizard(var Message: TMessage);
var
  Code: Integer;
begin
  Code := 0;
  try
    try
      NewMainFileUsingWizard;
    except
      Code := 2;
      Application.HandleException(Self);
    end;
  finally
    System.ExitCode := Code;
    Halt;
  end;
end;

procedure TMainForm.WMStartNormally(var Message: TMessage);

  {$IFDEF DEBUG}
  { Run the live script object factory self-test now that the form is up (it
    needs a live, VCL-parented memo, so unlike the model test it cannot run at
    unit initialization). It runs against the preprocessor output memo, which is
    empty scratch at startup: this keeps the test clear of the main memo, so its
    edits can neither mask a real main-memo bug nor disturb the user's script.
    Silent on success, surfacing only on failure }
  procedure RunLiveScriptObjectFactorySelfTest;
  begin
    try
      IDELiveScriptObjectFactoryRunTests(FPreprocessorOutputMemo, FMemosStyler);
    except
      on E: Exception do
        MessageBox(Handle, PChar(E.Message), 'Live Script Object Factory Self-Test Failed',
          MB_OK or MB_ICONSTOP);
    end;
  end;
  {$ENDIF}

  procedure ShowStartupForm;
  var
    StartupForm: TStartupForm;
  begin
    ReadMRUMainFilesList;
    StartupForm := TStartupForm.Create(Application);
    try
      StartupForm.MRUFilesList := FMRUMainFilesList;
      StartupForm.StartupCheck.Checked := not FOptions.ShowStartupForm;
      if StartupForm.ShowModal = mrOK then begin
        if FOptions.ShowStartupForm <> not StartupForm.StartupCheck.Checked then begin
          FOptions.ShowStartupForm := not StartupForm.StartupCheck.Checked;
          SaveBooleanOption('ShowStartupForm', FOptions.ShowStartupForm);
        end;
        case StartupForm.Result of
          srEmpty:
            FNewMainFileClick(Self);
          srWizard:
            FNewMainFileUserWizardClick(Self);
          srOpenFile:
            if ConfirmCloseFile(True) then
              OpenMRUMainFile(StartupForm.ResultMainFileName);
          srOpenDialog:
            ShowOpenMainFileDialog(False);
          srOpenDialogExamples:
            ShowOpenMainFileDialog(True);
        end;
      end;
    finally
      StartupForm.Free;
    end;
  end;

begin
  {$IFDEF DEBUG}
  RunLiveScriptObjectFactorySelfTest;
  {$ENDIF}

  if CommandLineFilename = '' then begin
    if FOptions.ShowStartupForm then
      ShowStartupForm;
  end else
    OpenFile(FMainMemo, CommandLineFilename, False);
end;

procedure TMainForm.WMSysColorChange(var Message: TMessage);
begin
  inherited;
  for var Memo in FMemos do
    Memo.SysColorChange(Message);
  FMinimap.SysColorChange(Message);
end;

procedure TMainForm.MemosTabSetPopupMenuClick(Sender: TObject);
begin
  UpdateMemosTabSetMenu(Sender as TMenuItem);
end;

procedure TMainForm.MemosTabSetClick(Sender: TObject);
begin
  if FIgnoreTabSetClick then
    Exit;

  var NewActiveMemo := TabIndexToMemo(MemosTabSet.TabIndex, MemosTabSet.Tabs.Count-1);
  if NewActiveMemo <> FActiveMemo then begin
    if InspectorPanel.Visible then
      FInspector.ForceFinishEdit; { See SetInspectorVisible }
    UpdateMinimapReservation(NewActiveMemo); { Can be outdated: hidden memos aren't aligned }
    NewActiveMemo.Visible := True; { Aligns it and drops realign requests made meanwhile }
    NewActiveMemo.ResetScrollWidth;
    NewActiveMemo.UpdateScrollBars; { Scintilla doesn't update scrollbars for hidden memos }
    var OldActiveMemo := FActiveMemo;
    FActiveMemo := NewActiveMemo;
    ActiveControl := NewActiveMemo;
    OldActiveMemo.CancelAutoCompleteAndCallTip;
    OldActiveMemo.Visible := False;

    UpdateSaveMenuItemAndButton;
    UpdateRunMenuItems;
    UpdateCaretPosPanelAndBackNavStack;
    UpdateEditModeStatusPanel;
    UpdateModifiedStatusPanel;

    if InspectorPanel.Visible then
      SetInspectorActiveFactory;
    if NavigatorPanel.Visible then
      SetNavigatorActiveFactory;
    if FMinimap.Visible then
      FMinimap.SetMemo(FActiveMemo);
    UpdateMinimapLayout;
  end;
end;

procedure TMainForm.MemosTabSetOnCloseButtonClick(Sender: TObject; Index: Integer);
begin
  CloseTab(Index);
end;

procedure TMainForm.EFindClick(Sender: TObject);
begin
  ShowFindDialog(True);
end;

procedure TMainForm.EFindInFilesClick(Sender: TObject);
begin
  ShowFindInFilesDialog;
end;

procedure TMainForm.EFindNextOrPreviousClick(Sender: TObject);
begin
  DoFindNext(Sender = EFindNext);
end;

procedure TMainForm.FindDialogFind(Sender: TObject);
begin
  { This event handler is shared between FindDialog & ReplaceDialog }
  DoFindOrReplaceDialogFind(Sender as TFindDialog);
end;

procedure TMainForm.FindInFilesDialogFind(Sender: TObject);
begin
  DoFindInFilesDialogFind;
end;

procedure TMainForm.EReplaceClick(Sender: TObject);
begin
  ShowReplaceDialog;
end;

procedure TMainForm.ReplaceDialogReplace(Sender: TObject);
begin
  DoReplaceDialogReplace;
end;

procedure TMainForm.EFindRegExClick(Sender: TObject);
begin
  FOptions.FindRegEx := not FOptions.FindRegEx;
  UpdateFindRegExUI;
  SaveBooleanOption('FindRegEx', FOptions.FindRegEx);
end;

procedure TMainForm.EFoldOrUnfoldLineClick(Sender: TObject);
begin
  FActiveMemo.FoldLine(FActiveMemo.CaretLine, Sender = EFoldLine);
end;

procedure TMainForm.UpdateStatusPanelHeight(H: Integer);
begin
  const MinHeight = (3 * DebugOutputList.ItemHeight + ToCurrentPPI(4)) + OutputTabSet.Height;
  var MaxHeight := BodyPanel.ClientHeight - ToCurrentPPI(48) - StatusSplitPanel.Height;
  if NavigatorPanel.Visible then
    Dec(MaxHeight, NavigatorPanel.Height);
  if H > MaxHeight then H := MaxHeight;
  if H < MinHeight then H := MinHeight;
  StatusPanel.Height := H;
end;

procedure TMainForm.UpdateNavigatorPanelLayout;
begin
  const Padding = ToCurrentPPI(4); { See UpdateInspectorHeaderPanelLayout }

  { Update height by copying the inspector header's height, for a consistent layout.
    Works even if the inspector is hidden. }
  NavigatorPanel.ClientHeight := InspectorHeaderPanel.ClientHeight;

  { Update combobox position }
  NavigatorComboBox.Left := Padding;
  NavigatorComboBox.Top := (NavigatorPanel.ClientHeight - NavigatorComboBox.Height) div 2;

  { Update caption position }
  NavigatorCaptionText.Left := NavigatorComboBox.Left + NavigatorComboBox.Width + Padding;
  NavigatorCaptionText.Top := (NavigatorPanel.ClientHeight - NavigatorCaptionText.Height) div 2;

  { Update second combobox position }
  const X = NavigatorCaptionText.Left + NavigatorCaptionText.Width + Padding -
    ToCurrentPPI(2); { The '>' text has trailing whitespace }
  NavigatorCaptionText.Visible := (FNavigator <> nil) and
    FNavigator.CaretInCodeSection;
  NavigatorComboBox2.Visible := NavigatorCaptionText.Visible;
  if NavigatorComboBox2.Visible then
    NavigatorComboBox2.SetBounds(X, (NavigatorPanel.ClientHeight - NavigatorComboBox2.Height) div 2,
      NavigatorComboBox2.Width, NavigatorComboBox2.Height);
end;

procedure TMainForm.NavigatorPanelResizeOrCaretInCodeSectionChange(Sender: TObject);
begin
  UpdateNavigatorPanelLayout;
end;

procedure TMainForm.NavigatorComboBoxItemsChanged(Sender: TObject;
  const AComboBox: TComboBox);
begin
  if AComboBox = NavigatorComboBox2 then begin
    AComboBox.Canvas.Font.Assign(AComboBox.Font);
    var W := NavigatorComboBox.Width; { Minimum width }
    const Extra = ToCurrentPPI(32);
    for var I := 0 to AComboBox.Items.Count-1 do
      W := Max(W, AComboBox.Canvas.TextWidth(AComboBox.Items[I]) + Extra);
    AComboBox.Width := W;
    { Calling UpdateNavigatorPanelLayout now is not needed currently }
  end;
end;

procedure TMainForm.UpdateInspectorPanelWidth(W: Integer);
begin
  const MinWidth = ToCurrentPPI(130);
  const MaxWidth = BodyPanel.ClientWidth - ToCurrentPPI(200) - InspectorSplitPanel.Width;
  if W > MaxWidth then W := MaxWidth;
  if W < MinWidth then W := MinWidth;
  InspectorPanel.Width := W;
  FInspector.DividerWidth := FInspector.DividerWidth; { Triggers minimum divider width check }
end;

procedure TMainForm.UpdateInspectorHeaderPanelLayout;
begin
  { 4 = same as InspectorNoteText's horizontal margins in the .dfm.
    Also see UpdateNavigatorPanelLayout. }
  const Padding = ToCurrentPPI(4);

  { Update height }
  InspectorHeaderPanel.ClientHeight := InspectorFilterEdit.Height + 2*Padding;

  { Update caption position }
  InspectorCaptionText.Left := Padding;
  InspectorCaptionText.Top := (InspectorHeaderPanel.ClientHeight - InspectorCaptionText.Height) div 2;

  { Update button position and size }
  const WH = InspectorFilterEdit.Height;
  InspectorPopupMenuBitBtn.SetBounds(InspectorHeaderPanel.ClientWidth - Padding - WH, Padding, WH, WH);

  { Update edit position and width }
  const X = InspectorCaptionText.Left + InspectorCaptionText.Width + 2*Padding;
  const W = InspectorPopupMenuBitBtn.Left - Padding - X;
  InspectorFilterEdit.Visible := W > 0;
  if InspectorFilterEdit.Visible then
    InspectorFilterEdit.SetBounds(X, Padding, W, InspectorFilterEdit.Height);

  { Keep the navigator panel at the same height }
  UpdateNavigatorPanelLayout;
end;

procedure TMainForm.InspectorHeaderPanelResize(Sender: TObject);
begin
  UpdateInspectorHeaderPanelLayout;
end;

procedure TMainForm.InspectorPanelResize(Sender: TObject);
begin
  if InspectorNoteText.Visible then
    InspectorNoteText.AdjustHeight;
end;

procedure TMainForm.InspectorFilterEditChange(Sender: TObject);
begin
  FInspector.FilterText := InspectorFilterEdit.Text;
end;

procedure TMainForm.InspectorFilterEditKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  if (Key = VK_ESCAPE) and (Shift * [ssShift, ssAlt, ssCtrl] = []) then begin
    Key := 0;
    InspectorFilterEdit.Text := ''; { Also updates the filter }
  end;
end;

procedure TMainForm.InspectorPopupMenuBitBtnClick(Sender: TObject);
begin
  { Popup below the button always }
  const Point = InspectorPopupMenuBitBtn.ClientToScreen(TPoint.Create(0, InspectorPopupMenuBitBtn.Height));
  (FInspector.JvInspector.PopupMenu as TMainFormPopupMenu).Popup(Point.X, Point.Y);
end;

procedure TMainForm.InspectorPopupMenuClick(Sender: TObject);
begin
  UpdateInspectorPopupMenu(Sender as TMenuItem);
end;

procedure TMainForm.PInspectorGoToClick(Sender: TObject);
begin
  FInspector.GoToSelectedRow;
end;

procedure TMainForm.PInspectorHelpClick(Sender: TObject);
begin
  ShowHelp(FInspector.GetSelectedHelpKeyword);
end;

procedure TMainForm.PInspectorRemoveClick(Sender: TObject);
begin
  FInspector.RemoveSelectedRow;
end;

procedure TMainForm.PInspectorShowAllKnownDirectivesClick(Sender: TObject);
begin
  FInspector.ForceFinishEdit;
  FOptions.InspectorShowAllKnownDirectives := not FOptions.InspectorShowAllKnownDirectives;
  SyncInspectorOptions; { Rebuilds }
  SaveBooleanOption('InspectorShowAllKnownDirectives', FOptions.InspectorShowAllKnownDirectives);
end;

procedure TMainForm.PInspectorFollowCaretClick(Sender: TObject);
begin
  FOptions.InspectorFollowCaret := not FOptions.InspectorFollowCaret;
  SyncInspectorOptions;
  SaveBooleanOption('InspectorFollowCaret', FOptions.InspectorFollowCaret);
end;

procedure TMainForm.PInspectorQuoteNewDirectiveValuesClick(Sender: TObject);
begin
  FOptions.InspectorQuoteNewDirectiveValues := not FOptions.InspectorQuoteNewDirectiveValues;
  SyncInspectorOptions;
  SaveBooleanOption('InspectorQuoteNewDirectiveValues', FOptions.InspectorQuoteNewDirectiveValues);
end;

procedure TMainForm.PInspectorQuoteNewParameterValuesClick(Sender: TObject);
begin
  FOptions.InspectorQuoteNewParameterValues := not FOptions.InspectorQuoteNewParameterValues;
  SyncInspectorOptions;
  SaveBooleanOption('InspectorQuoteNewParameterValues', FOptions.InspectorQuoteNewParameterValues);
end;

procedure TMainForm.PInspectorSortCodeDeclarationsClick(Sender: TObject);
begin
  FOptions.InspectorSortCodeDeclarations := not FOptions.InspectorSortCodeDeclarations;
  SyncInspectorOptions;
  SaveBooleanOption('InspectorSortCodeDeclarations', FOptions.InspectorSortCodeDeclarations);
end;

procedure TMainForm.UpdateOccurrenceIndicators(const AMemo: TIDEScintEdit);

  procedure FindTextAndAddRanges(const AMemo: TIDEScintEdit;
    const TextToFind: TScintRawString; const Options: TScintFindOptions;
    const Selections, IndicatorRanges: TScintRangeList);
  begin
    if TextToFind.IsBlank then
      Exit;

    var StartPos := 0;
    var EndPos := AMemo.RawTextLength;
    var FoundRange: TScintRange;

    while (StartPos < EndPos) and
          AMemo.FindRawText(StartPos, EndPos, TextToFind, Options, FoundRange) do begin
      StartPos := FoundRange.EndPos;

      { Don't add indicators on lines which have a line marker }
      var Line := AMemo.GetLineFromPosition(FoundRange.StartPos);
      var Markers := AMemo.GetMarkers(Line);
      if Markers * [mlmError, mlmBreakpointBad, mlmStep] <> [] then
        Continue;

      { Add indicator while making sure it does not overlap any regular selection
        styling for either the main selection or any additional selection. Does
        not account for an indicator overlapping more than 1 selection. }
      var OverlappingSelection: TScintRange;
      if Selections.Overlaps(FoundRange, OverlappingSelection) then begin
        if FoundRange.StartPos < OverlappingSelection.StartPos then
          IndicatorRanges.Add(TScintRange.Create(FoundRange.StartPos, OverlappingSelection.StartPos));
        if FoundRange.EndPos > OverlappingSelection.EndPos then
          IndicatorRanges.Add(TScintRange.Create(OverlappingSelection.EndPos, FoundRange.EndPos));
      end else
        IndicatorRanges.Add(FoundRange);
    end;
  end;

  function HighlightAtCursorAllowed(const Word: TScintRawString): Boolean;
  begin
    const Section = TInnoSetupStyler.GetSectionFromLineState(AMemo.Lines.State[AMemo.CaretLine]);
    Result := NoHighlightAtCursorWords[Section].IndexOf(
      AMemo.ConvertRawStringToString(Word)) = -1;
  end;

begin
  { Add occurrence indicators for the word at cursor if there's any and the
    main selection is within this word. On top of those add occurrence indicators
    for the main selected text if there's any. Don't do anything if the main
    selection is not single line. All of these things are just like VSCode. }

  var MainSelection: TScintRange;
  var MainSelNotEmpty := AMemo.SelNotEmpty(MainSelection);
  var MainSelSingleLine := AMemo.GetLineFromPosition(MainSelection.StartPos) =
                           AMemo.GetLineFromPosition(MainSelection.EndPos);

  var IndicatorRanges: TScintRangeList := nil;
  var Selections: TScintRangeList := nil;
  try
    IndicatorRanges := TScintRangeList.Create;
    Selections := TScintRangeList.Create;

    if FOptions.HighlightWordAtCursorOccurrences and (AMemo.CaretVirtualSpace = 0) and MainSelSingleLine then begin
      var Word := AMemo.WordAtCaretRange;
      if (Word.StartPos <> Word.EndPos) and MainSelection.Within(Word) then begin
        var TextToIndicate := AMemo.GetRawTextRange(Word.StartPos, Word.EndPos);
        if HighlightAtCursorAllowed(TextToIndicate) then begin
          AMemo.GetSelections(Selections); { Gets any additional selections as well }
          FindTextAndAddRanges(AMemo, TextToIndicate, [sfoMatchCase, sfoWholeWord], Selections, IndicatorRanges);
        end;
      end;
    end;
    AMemo.UpdateIndicators(IndicatorRanges, minWordAtCursorOccurrence);

    IndicatorRanges.Clear;
    if FOptions.HighlightSelTextOccurrences and MainSelNotEmpty and MainSelSingleLine then begin
      var TextToIndicate := AMemo.RawMainSelText;
      if Selections.Count = 0 then { If 0 then we didn't already call GetSelections above}
        AMemo.GetSelections(Selections);
      FindTextAndAddRanges(AMemo, TextToIndicate, [], Selections, IndicatorRanges);
    end;
    AMemo.UpdateIndicators(IndicatorRanges, minSelTextOccurrence);
  finally
    Selections.Free;
    IndicatorRanges.Free;
  end;
end;

procedure TMainForm.UpdateImages;
{ Should be called after DPI and theme changes }
begin
  const WH = MulDiv(16, CurrentPPI, 96);

  const LightImages = ImagesModule.ToolbarImageCollection[False];
  const DonateImage = LightImages.GetSourceImage(LightImages.GetIndexByName('heart-filled'), WH, WH);
  UpdatePanelDonateBitBtn.Graphic := DonateImage;

  const ThemedImages = ImagesModule.ToolbarImageCollection[FTheme.Dark];
  const MenuImage = ThemedImages.GetSourceImage(ThemedImages.GetIndexByName('menu-hamburger'), WH, WH);
  InspectorPopupMenuBitBtn.Graphic := MenuImage;
end;

procedure TMainForm.UpdateOutputTabSetListsItemHeightAndDebugTimeWidth;
{ Should be called at startup and after DPI changes }
begin
  CompilerOutputList.Canvas.Font.Assign(CompilerOutputList.Font);
  CompilerOutputList.ItemHeight := CompilerOutputList.Canvas.TextHeight('0') + 1;

  DebugOutputList.Canvas.Font.Assign(DebugOutputList.Font);
  FDebugLogListTimestampsWidth := DebugOutputList.Canvas.TextWidth(Format('[00%s00%s00%s000]   ', [FormatSettings.TimeSeparator, FormatSettings.TimeSeparator, FormatSettings.DecimalSeparator]));
  DebugOutputList.ItemHeight := DebugOutputList.Canvas.TextHeight('0') + 1;

  DebugCallStackList.Canvas.Font.Assign(DebugCallStackList.Font);
  DebugCallStackList.ItemHeight := DebugCallStackList.Canvas.TextHeight('0') + 1;

  FindResultsList.Canvas.Font.Assign(FindResultsList.Font);
  FindResultsList.ItemHeight := FindResultsList.Canvas.TextHeight('0') + 1;
end;

type
  TBitmapWithBits = class
    Handle: HBITMAP;
    pvBits: Pointer;
    destructor Destroy; override;
  end;

destructor TBitmapWithBits.Destroy;
begin
  if Handle <> 0 then
    DeleteObject(Handle);
  inherited;
end;

procedure TMainForm.UpdateMarginsAndAutoCompleteIcons;
{ Should be called at startup and after theme and DPI changes }

type
  TMarkerOrACBitmaps = TObjectDictionary<Integer, TBitmapWithBits>;

  procedure SwapRedBlue(const pvBits: PByte; Width, Height: Integer);
  begin
    var pvPixel := pvBits;
    var pvMax := pvBits + 4*Width*Height;
    while pvPixel < pvMax do begin
      var Tmp := PByte(pvPixel)^;
      PByte(pvPixel)^ := PByte(pvPixel + 2)^;
      PByte(pvPixel + 2)^ := Tmp;
      Inc(pvPixel, 4);
    end;
  end;

  procedure AddMarkerOrACBitmap(const MarkerOrACBitmaps: TMarkerOrACBitmaps; const DC: HDC; const BitmapInfo: TBitmapInfo;
    const MarkerNumberOrACType: Integer; const BkBrush: TBrush; const ImageList: TVirtualImageList; const ImageName: String);
  begin
    { Prepare a bitmap and select it }
    var pvBits: Pointer;
    const Bitmap = CreateDIBSection(DC, BitmapInfo, DIB_RGB_COLORS, pvBits, 0, 0);
    const OldBitmap = SelectObject(DC, Bitmap);

    { Fill the entire bitmap to avoid any alpha so we don't have to worry about
      whether will be premultiplied or not (it was in tests) when Scintilla wants
      it without premultiplication }
    var Width := BitmapInfo.bmiHeader.biWidth;
    var Height := Abs(BitmapInfo.bmiHeader.biHeight);
    var Rect := TRect.Create(0, 0, Width, Height);
    FillRect(DC, Rect, BkBrush.Handle);

    { Draw the image - the result will be in pvBits }
    if ImageList_Draw(ImageList.Handle, ImageList.GetIndexByName(ImageName), DC, 0, 0, ILD_TRANSPARENT) then begin
      GdiFlush; { See CreateDIBSection docs }
      SwapRedBlue(pvBits, Width, Height); { Change pvBits from BGRA to RGBA like Scintilla wants }
      var Bitmap2 := TBitmapWithBits.Create;
      Bitmap2.Handle := Bitmap;
      Bitmap2.pvBits := pvBits;
      MarkerOrACBitmaps.Add(MarkerNumberOrACType, Bitmap2);
      SelectObject(DC, OldBitmap); { Make sure the bitmap can be deleted later }
    end else begin
      SelectObject(DC, OldBitmap);
      DeleteObject(Bitmap);
    end;
  end;

type
  TMarkerNumberOrACType = TPair<Integer, String>;

  function NNT(const MarkerNumberOrACType: Integer; const Name: String): TMarkerNumberOrACType;
  begin
    Result := TMarkerNumberOrACType.Create(MarkerNumberOrACType, Name); { This is a record so no need to free }
  end;

begin
  var ImageList := ThemedMarkersAndACVirtualImageList;

  var DC := CreateCompatibleDC(0);
  if DC <> 0 then begin
    try
      var MarkerBitmaps: TMarkerOrACBitmaps := nil;
      var MarkerBkBrush: TBrush := nil;
      var AutoCompleteBitmaps: TMarkerOrACBitmaps := nil;
      var AutoCompleteBkBrush: TBrush := nil;
      try
        var BitmapInfo := CreateBitmapInfo(ImageList.Width, -ImageList.Height, 32); { This is a record so no need to free }

        MarkerBitmaps := TMarkerOrACBitmaps.Create([doOwnsValues]);
        MarkerBkBrush := TBrush.Create;
        MarkerBkBrush.Color := FTheme.Colors[tcMarginBack];

        var NamedMarkers := [
          NNT(mmiHasEntry, 'markers\debug-stop-filled'),
          NNT(mmiEntryProcessed, 'markers\debug-stop-filled_2'),
          NNT(mmiBreakpoint, 'markers\debug-breakpoint-filled'),
          NNT(mmiBreakpointBad, 'markers\debug-breakpoint-filled-cancel-2'),
          NNT(mmiBreakpointGood, 'markers\debug-breakpoint-filled-ok-2'),
          NNT(mmiStep, 'markers\symbol-arrow-right'),
          NNT(mmiBreakpointStep, 'markers\debug-breakpoint-filled-ok2-symbol-arrow-right'),
          NNT(SC_MARKNUM_FOLDER, 'markers\symbol-add'),
          NNT(SC_MARKNUM_FOLDEROPEN, 'markers\symbol-remove')];

        for var NamedMarker in NamedMarkers do
          AddMarkerOrAcBitmap(MarkerBitmaps, DC, BitmapInfo, NamedMarker.Key, MarkerBkBrush, ImageList, NamedMarker.Value);

        AutoCompleteBitmaps := TMarkerOrACBitmaps.Create([doOwnsValues]);
        AutoCompleteBkBrush := TBrush.Create;
        AutoCompleteBkBrush.Color := FTheme.Colors[tcIntelliBack];

        for var WordType := Low(TAutoCompleteWordType) to High(TAutoCompleteWordType) do
          AddMarkerOrAcBitmap(AutoCompleteBitmaps, DC, BitmapInfo, Ord(WordType), AutoCompleteBkBrush,
            ImageList, TImagesModule.AutoCompleteWordTypeImageName(WordType));

        for var Memo in FMemos do begin
          Memo.Call(SCI_RGBAIMAGESETWIDTH, ImageList.Width, 0);
          Memo.Call(SCI_RGBAIMAGESETHEIGHT, ImageList.Height, 0);
          for var MarkerBitmap in MarkerBitmaps do
            Memo.Call(SCI_MARKERDEFINERGBAIMAGE, MarkerBitmap.Key, LPARAM(MarkerBitmap.Value.pvBits));
          for var AutoCompleteBitmap in AutoCompleteBitmaps do
            Memo.Call(SCI_REGISTERRGBAIMAGE, AutoCompleteBitmap.Key, LPARAM(AutoCompleteBitmap.Value.pvBits));
        end;
      finally
        AutoCompleteBkBrush.Free;
        AutoCompleteBitmaps.Free;
        MarkerBkBrush.Free;
        MarkerBitmaps.Free;
      end;
    finally
      DeleteDC(DC);
    end;
  end;
end;

procedure TMainForm.UpdateMarginsAndSquigglyAndCaretWidths;
{ Update the widths of the memos' margins, including the minimap reservations,
  the minimap layout, and the scroll width of the active memo. Note: the width
  of the line numbers margin is fully handled by TScintEdit. Should be called at
  startup, after DPI change, and after options change. }
begin
  var IconMarkersWidth := ToCurrentPPI(18); { 3 pixel margin on both sides of the icon }
  var BaseChangeHistoryWidth := ToCurrentPPI(6); { 6 = 2 pixel bar with 2 pixel margin on both sides because: "SC_MARK_BAR ... takes ... 1/3 of the margin width" }
  var FolderMarkersWidth := ToCurrentPPI(14); { 1 pixel margin on both sides of the icon }
  var LeftBlankMarginWidth := ToCurrentPPI(2); { 2 pixel margin between gutter and the main text }
  var SquigglyWidth := ToCurrentPPI(100); { 100 = 1 pixel }
  var CaretWidth := ToCurrentPPI(2);
  var WhiteSpaceSize := CaretWidth;

  for var Memo in FMemos do begin
    Memo.UpdateWidthsAndSizes(IconMarkersWidth, BaseChangeHistoryWidth, FolderMarkersWidth,
      LeftBlankMarginWidth, 0, SquigglyWidth, CaretWidth, WhiteSpaceSize);
    UpdateMinimapReservation(Memo); { Depends on the margin widths set above }
  end;

  UpdateMinimapLayout;
  FActiveMemo.ResetScrollWidth;
  UpdateMinimapShadow;
end;

procedure TMainForm.StatusSplitPanelMouseMove(Sender: TObject;
  Shift: TShiftState; X, Y: Integer);
begin
  if (ssLeft in Shift) and StatusPanel.Visible then begin
    UpdateStatusPanelHeight(BodyPanel.ClientToScreen(Point(0, 0)).Y -
      StatusSplitPanel.ClientToScreen(Point(0, Y)).Y +
      BodyPanel.ClientHeight - (StatusSplitPanel.Height div 2));
  end;
end;

procedure TMainForm.InspectorSplitPanelMouseMove(Sender: TObject;
  Shift: TShiftState; X, Y: Integer);
begin
  if (ssLeft in Shift) and InspectorPanel.Visible then begin
    UpdateInspectorPanelWidth(BodyPanel.ClientToScreen(Point(0, 0)).X -
      InspectorSplitPanel.ClientToScreen(Point(X, 0)).X +
      BodyPanel.ClientWidth - (InspectorSplitPanel.Width div 2));
  end;
end;

procedure TMainForm.SimpleMenuClick(Sender: TObject);
begin
  UpdateSimpleMenu(Sender as TMenuItem);
end;

procedure TMainForm.TMenuClick(Sender: TObject);
begin
  UpdateToolsMenu(Sender as TMenuItem);
end;

procedure TMainForm.TAddRemoveProgramsClick(Sender: TObject);
begin
  StartAddRemovePrograms;
end;

procedure TMainForm.TGenerateGUIDClick(Sender: TObject);
begin
  InsertGeneratedGuid(FActiveMemo);
end;

procedure TMainForm.TMsgBoxDesignerClick(Sender: TObject);
begin
  ShowMsgBoxDesignerForm(FActiveMemo);
end;

procedure TMainForm.TRegistryDesignerClick(Sender: TObject);
begin
  ShowRegistryDesignerForm(FActiveMemo);
end;

procedure TMainForm.TFilesDesignerClick(Sender: TObject);
begin
  ShowFilesDesignerForm(FActiveMemo);
end;

procedure TMainForm.TSignToolsClick(Sender: TObject);
begin
  ShowSignToolsForm;
end;

procedure TMainForm.TRichEditorClick(Sender: TObject);
begin
  ShowRichEditForm;
end;

procedure TMainForm.TOptionsClick(Sender: TObject);
var
  OptionsForm: TOptionsForm;
  Ini: TConfigIniFile;
  Memo: TIDEScintEdit;
begin
  OptionsForm := TOptionsForm.Create(Application);
  try
    OptionsForm.StartupCheck.Checked := FOptions.ShowStartupForm;
    OptionsForm.WizardCheck.Checked := FOptions.UseWizard;
    OptionsForm.AutosaveCheck.Checked := FOptions.Autosave;
    OptionsForm.AutoreloadCheck.Checked := FOptions.Autoreload;
    OptionsForm.BackupCheck.Checked := FOptions.MakeBackups;
    OptionsForm.FullPathCheck.Checked := FOptions.FullPathInTitleBar;
    OptionsForm.UndoAfterSaveCheck.Checked := FOptions.UndoAfterSave;
    OptionsForm.UndoAfterReloadCheck.Checked := FOptions.UndoAfterReload;
    OptionsForm.PauseOnDebuggerExceptionsCheck.Checked := FOptions.PauseOnDebuggerExceptions;
    OptionsForm.RunAsDifferentUserCheck.Checked := FOptions.RunAsDifferentUser;
    OptionsForm.AutoAutoCompleteCheck.Checked := FOptions.AutoAutoComplete;
    OptionsForm.UseSynHighCheck.Checked := FOptions.UseSyntaxHighlighting;
    OptionsForm.ColorizeCompilerOutputCheck.Checked := FOptions.ColorizeCompilerOutput;
    OptionsForm.UnderlineErrorsCheck.Checked := FOptions.UnderlineErrors;
    OptionsForm.CursorPastEOLCheck.Checked := FOptions.CursorPastEOL;
    OptionsForm.TabWidthEdit.Text := IntToStr(FOptions.TabWidth);
    OptionsForm.UseTabCharacterCheck.Checked := FOptions.UseTabCharacter;
    OptionsForm.ShowWhiteSpaceCheck.Checked := FOptions.ShowWhiteSpace;
    OptionsForm.SmartHomeCheck.Checked := FOptions.SmartHome;
    OptionsForm.UseFoldingCheck.Checked := FOptions.UseFolding;
    OptionsForm.AutoIndentCheck.Checked := FOptions.AutoIndent;
    OptionsForm.IndentationGuidesCheck.Checked := FOptions.IndentationGuides;
    OptionsForm.GutterLineNumbersCheck.Checked := FOptions.GutterLineNumbers;
    OptionsForm.ShowPreprocessorOutputCheck.Checked := FOptions.ShowPreprocessorOutput;
    OptionsForm.OpenIncludedFilesCheck.Checked := FOptions.OpenIncludedFiles;
    OptionsForm.AutoHideNewIncludedFilesCheck.Checked := FOptions.AutoHideNewIncludedFiles;
    OptionsForm.KeyMappingComboBox.ItemIndex := Ord(FOptions.KeyMappingType);
    OptionsForm.MemoKeyMappingComboBox.ItemIndex := Ord(FOptions.MemoKeyMappingType);
    OptionsForm.ThemeComboBox.ItemIndex := Ord(FOptions.ThemeType);
    OptionsForm.LanguageComboBox.ItemIndex := Ord(FOptions.Language);
    OptionsForm.FontPanel.Font.Assign(FMainMemo.Font);
    OptionsForm.FontPanel.ParentBackground := False;
    OptionsForm.FontPanel.Color := FMainMemo.Color;
    OptionsForm.HighlightWordAtCursorOccurrencesCheck.Checked := FOptions.HighlightWordAtCursorOccurrences;
    OptionsForm.HighlightSelTextOccurrencesCheck.Checked := FOptions.HighlightSelTextOccurrences;
    OptionsForm.InspectorShowAllKnownDirectivesCheck.Checked := FOptions.InspectorShowAllKnownDirectives;
    OptionsForm.InspectorFollowCaretCheck.Checked := FOptions.InspectorFollowCaret;
    OptionsForm.InspectorQuoteNewDirectiveValuesCheck.Checked := FOptions.InspectorQuoteNewDirectiveValues;
    OptionsForm.InspectorQuoteNewParameterValuesCheck.Checked := FOptions.InspectorQuoteNewParameterValues;
    OptionsForm.InspectorSortCodeDeclarationsCheck.Checked := FOptions.InspectorSortCodeDeclarations;
    OptionsForm.MinimapAlwaysShowSliderCheck.Checked := FOptions.MinimapAlwaysShowSlider;
    OptionsForm.MinimapShowOnLeftCheck.Checked := FOptions.MinimapShowOnLeft;
    OptionsForm.NavigatorSortRoutinesCheck.Checked := FOptions.NavigatorSortRoutines;

    const SaveLanguage = FOptions.Language;

    repeat
      if OptionsForm.ShowModal <> mrOK then
        Exit;
    until not FOptions.OpenIncludedFiles or OptionsForm.OpenIncludedFilesCheck.Checked or
      PromptToSaveIncludedFileMemos;

    FOptions.ShowStartupForm := OptionsForm.StartupCheck.Checked;
    FOptions.UseWizard := OptionsForm.WizardCheck.Checked;
    FOptions.Autosave := OptionsForm.AutosaveCheck.Checked;
    FOptions.Autoreload := OptionsForm.AutoreloadCheck.Checked;
    FOptions.MakeBackups := OptionsForm.BackupCheck.Checked;
    FOptions.FullPathInTitleBar := OptionsForm.FullPathCheck.Checked;
    FOptions.UndoAfterSave := OptionsForm.UndoAfterSaveCheck.Checked;
    FOptions.UndoAfterReload := OptionsForm.UndoAfterReloadCheck.Checked;
    FOptions.PauseOnDebuggerExceptions := OptionsForm.PauseOnDebuggerExceptionsCheck.Checked;
    FOptions.RunAsDifferentUser := OptionsForm.RunAsDifferentUserCheck.Checked;
    FOptions.AutoAutoComplete := OptionsForm.AutoAutoCompleteCheck.Checked;
    FOptions.UseSyntaxHighlighting := OptionsForm.UseSynHighCheck.Checked;
    FOptions.ColorizeCompilerOutput := OptionsForm.ColorizeCompilerOutputCheck.Checked;
    FOptions.UnderlineErrors := OptionsForm.UnderlineErrorsCheck.Checked;
    FOptions.CursorPastEOL := OptionsForm.CursorPastEOLCheck.Checked;
    FOptions.TabWidth := StrToInt(OptionsForm.TabWidthEdit.Text);
    FOptions.UseTabCharacter := OptionsForm.UseTabCharacterCheck.Checked;
    FOptions.ShowWhiteSpace := OptionsForm.ShowWhiteSpaceCheck.Checked;
    FOptions.SmartHome := OptionsForm.SmartHomeCheck.Checked;
    FOptions.UseFolding := OptionsForm.UseFoldingCheck.Checked;
    FOptions.AutoIndent := OptionsForm.AutoIndentCheck.Checked;
    FOptions.IndentationGuides := OptionsForm.IndentationGuidesCheck.Checked;
    FOptions.GutterLineNumbers := OptionsForm.GutterLineNumbersCheck.Checked;
    FOptions.ShowPreprocessorOutput := OptionsForm.ShowPreprocessorOutputCheck.Checked;
    FOptions.OpenIncludedFiles := OptionsForm.OpenIncludedFilesCheck.Checked;
    FOptions.AutoHideNewIncludedFiles := OptionsForm.AutoHideNewIncludedFilesCheck.Checked;
    FOptions.KeyMappingType := TKeyMappingType(OptionsForm.KeyMappingComboBox.ItemIndex);
    FOptions.MemoKeyMappingType := TIDEScintKeyMappingType(OptionsForm.MemoKeyMappingComboBox.ItemIndex);
    FOptions.ThemeType := TThemeType(OptionsForm.ThemeComboBox.ItemIndex);
    FOptions.Language := TIDELanguage(OptionsForm.LanguageComboBox.ItemIndex);
    FOptions.HighlightWordAtCursorOccurrences := OptionsForm.HighlightWordAtCursorOccurrencesCheck.Checked;
    FOptions.HighlightSelTextOccurrences := OptionsForm.HighlightSelTextOccurrencesCheck.Checked;
    FOptions.InspectorShowAllKnownDirectives := OptionsForm.InspectorShowAllKnownDirectivesCheck.Checked;
    FOptions.InspectorFollowCaret := OptionsForm.InspectorFollowCaretCheck.Checked;
    FOptions.InspectorQuoteNewDirectiveValues := OptionsForm.InspectorQuoteNewDirectiveValuesCheck.Checked;
    FOptions.InspectorQuoteNewParameterValues := OptionsForm.InspectorQuoteNewParameterValuesCheck.Checked;
    FOptions.InspectorSortCodeDeclarations := OptionsForm.InspectorSortCodeDeclarationsCheck.Checked;
    FOptions.MinimapAlwaysShowSlider := OptionsForm.MinimapAlwaysShowSliderCheck.Checked;
    FOptions.MinimapShowOnLeft := OptionsForm.MinimapShowOnLeftCheck.Checked;
    FOptions.NavigatorSortRoutines := OptionsForm.NavigatorSortRoutinesCheck.Checked;

    UpdateCaption;
    UpdatePreprocMemos;
    InvalidateStatusPanel(spHiddenFilesCount);
    for Memo in FMemos do begin
      { Move caret to start of line to ensure it doesn't end up in the middle
        of a double-byte character if the code page changes from SBCS to DBCS }
      Memo.CaretLine := Memo.CaretLine;
      Memo.Font.Assign(OptionsForm.FontPanel.Font);
    end;
    FMinimap.UpdateFont(OptionsForm.FontPanel.Font);
    SyncEditorOptions;
    UpdateMarginsAndSquigglyAndCaretWidths;
    UpdateNewMainFileButtons;
    UpdateOccurrenceIndicators(FActiveMemo);
    UpdateKeyMapping;
    UpdateTheme;
    SyncInspectorOptions;
    SyncMinimapOptions;
    SyncNavigatorOptions;

    { Save new options }
    Ini := TConfigIniFile.Create;
    try
      Ini.WriteBool('Options', 'ShowStartupForm', FOptions.ShowStartupForm);
      Ini.WriteBool('Options', 'UseWizard', FOptions.UseWizard);
      Ini.WriteBool('Options', 'Autosave', FOptions.Autosave);
      Ini.WriteBool('Options', 'Autoreload', FOptions.Autoreload);
      Ini.WriteBool('Options', 'MakeBackups', FOptions.MakeBackups);
      Ini.WriteBool('Options', 'FullPathInTitleBar', FOptions.FullPathInTitleBar);
      Ini.WriteBool('Options', 'UndoAfterSave', FOptions.UndoAfterSave);
      Ini.WriteBool('Options', 'UndoAfterReload', FOptions.UndoAfterReload);
      Ini.WriteBool('Options', 'PauseOnDebuggerExceptions', FOptions.PauseOnDebuggerExceptions);
      Ini.WriteBool('Options', 'RunAsDifferentUser', FOptions.RunAsDifferentUser);
      Ini.WriteBool('Options', 'AutoComplete', FOptions.AutoAutoComplete);
      Ini.WriteBool('Options', 'AutoCallTips', FOptions.AutoCallTips);
      Ini.WriteBool('Options', 'UseSynHigh', FOptions.UseSyntaxHighlighting);
      Ini.WriteBool('Options', 'ColorizeCompilerOutput', FOptions.ColorizeCompilerOutput);
      Ini.WriteBool('Options', 'UnderlineErrors', FOptions.UnderlineErrors);
      Ini.WriteBool('Options', 'HighlightWordAtCursorOccurrences', FOptions.HighlightWordAtCursorOccurrences);
      Ini.WriteBool('Options', 'HighlightSelTextOccurrences', FOptions.HighlightSelTextOccurrences);
      Ini.WriteBool('Options', 'EditorCursorPastEOL', FOptions.CursorPastEOL);
      Ini.WriteInteger('Options', 'TabWidth', FOptions.TabWidth);
      Ini.WriteBool('Options', 'UseTabCharacter', FOptions.UseTabCharacter);
      Ini.WriteBool('Options', 'ShowWhiteSpace', FOptions.ShowWhiteSpace);
      Ini.WriteBool('Options', 'SmartHome', FOptions.SmartHome);
      Ini.WriteBool('Options', 'UseFolding', FOptions.UseFolding);
      Ini.WriteBool('Options', 'AutoIndent', FOptions.AutoIndent);
      Ini.WriteBool('Options', 'IndentationGuides', FOptions.IndentationGuides);
      Ini.WriteBool('Options', 'GutterLineNumbers', FOptions.GutterLineNumbers);
      Ini.WriteBool('Options', 'ShowPreprocessorOutput', FOptions.ShowPreprocessorOutput);
      Ini.WriteBool('Options', 'OpenIncludedFiles', FOptions.OpenIncludedFiles);
      Ini.WriteBool('Options', 'AutoHideNewIncludedFiles', FOptions.AutoHideNewIncludedFiles);
      Ini.WriteInteger('Options', 'KeyMappingType', Ord(FOptions.KeyMappingType));
      Ini.WriteInteger('Options', 'MemoKeyMappingType', Ord(FOptions.MemoKeyMappingType));
      Ini.WriteInteger('Options', 'ThemeType', Ord(FOptions.ThemeType)); { Also see Destroy }
      Ini.WriteInteger('Options', 'Language', Ord(FOptions.Language));
      Ini.WriteString('Options', 'EditorFontName', FMainMemo.Font.Name);
      Ini.WriteInteger('Options', 'EditorFontSize', FMainMemo.Font.Size);
      Ini.WriteInteger('Options', 'EditorFontCharset', FMainMemo.Font.Charset);
      Ini.WriteBool('Options', 'EditorFontBold', fsBold in FMainMemo.Font.Style);
      Ini.WriteBool('Options', 'EditorFontItalic', fsItalic in FMainMemo.Font.Style);
      Ini.WriteBool('Options', 'InspectorShowAllKnownDirectives', FOptions.InspectorShowAllKnownDirectives);
      Ini.WriteBool('Options', 'InspectorFollowCaret', FOptions.InspectorFollowCaret);
      Ini.WriteBool('Options', 'InspectorQuoteNewParameterValues', FOptions.InspectorQuoteNewParameterValues);
      Ini.WriteBool('Options', 'InspectorQuoteNewDirectiveValues', FOptions.InspectorQuoteNewDirectiveValues);
      Ini.WriteBool('Options', 'InspectorSortCodeDeclarations', FOptions.InspectorSortCodeDeclarations);
      Ini.WriteBool('Options', 'MinimapAlwaysShowSlider', FOptions.MinimapAlwaysShowSlider);
      Ini.WriteBool('Options', 'MinimapShowOnLeft', FOptions.MinimapShowOnLeft);
      Ini.WriteBool('Options', 'NavigatorSortRoutines', FOptions.NavigatorSortRoutines);
    finally
      Ini.Free;
    end;

    if FOptions.Language <> SaveLanguage then begin
      {$IFDEF DEBUG}
      { Applying the new language immediately but imperfectly is done on DEBUG to
        quickly check translations while working on localization. It is imperfect:
        -It does not retranslate strings into which a shortcut or argument was
         merged, so they no longer exactly match a translation entry: toolbar and
         help button hints which used %1, menu item captions which used %1, and
         menu items which have a fake shortcut appended.
        -If multiple English strings have the same translation, only one is used
         when retranslating the translation back into to English.
        -It does not update the UpdatePanel message text.
        -It does not update the exit code shown in the status bar (spExtraStatus).
        -It does not resort the Inspector's [Setup] category headers.
        Note: ActiveLanguage differs from SaveLanguage if the --language
        command-line parameter was used. }
      const ActiveLanguage = GetActiveLanguage;
      if ActiveLanguage <> ilEnglish then begin
        InitLocalization(ActiveLanguage, True);
        LocalizeComponent(Self);
      end;
      InitLocalization(FOptions.Language);
      if FOptions.Language <> ilEnglish then
        LocalizeComponent(Self);
      FinishLocalization;
      UpdateCaption;
      UpdateEditModeStatusPanel;
      UpdateModifiedStatusPanel;
      InvalidateStatusPanel(spHiddenFilesCount);
      {$ELSE}
      MsgBox(LFmtMessage(SOptionsLanguageChangeRestart),
        LFmtMessage(SCompilerFormCaption), mbInformation, MB_OK);
      {$ENDIF}
    end;
  finally
    OptionsForm.Free;
  end;
end;

{ Also see TabIndexToMemo & MemoToTabName }
function TMainForm.MemoToTabIndex(const AMemo: TIDEScintEdit): Integer;
begin
  if AMemo = FMainMemo then
    Result := 0 { First tab displays the main memo  }
  else if AMemo = FPreprocessorOutputMemo then begin
    if not FPreprocessorOutputMemo.Used then
      raise Exception.Create('not FPreprocessorOutputMemo.Used');
    Result := MemosTabSet.Tabs.Count-1 { Last tab displays the preprocessor output memo }
  end else begin
    Result := Integer(FFileMemos.IndexOf(AMemo as TIDEScintFileEdit)); { Other tabs display include files which start second tab }

    { Hidden files have no tab, so MemoToTabIndex should not be called for a hidden file }
    if FHiddenFiles.IndexOf(FFileMemos[Result].Filename) <> -1 then
      raise Exception.CreateFmt('MemoToTabIndex called for hidden file memo: %s',
        [GetDisplayFilename((AMemo as TIDEScintFileEdit).Filename)]);

    { Filter unused memos and memos explicitly hidden by the user }
    for var MemoIndex := Result-1 downto 0 do
      if not FFileMemos[MemoIndex].Used or (FHiddenFiles.IndexOf(FFileMemos[MemoIndex].Filename) <> -1) then
        Dec(Result);
  end;
end;

{ Unlike MemoToTabIndex, this function also works for hidden file memos }
function TMainForm.MemoToTabName(const AMemo: TIDEScintEdit): String;
begin
  if (AMemo = FMainMemo) or (AMemo = FPreprocessorOutputMemo) then
    Result := MemosTabSet.Tabs[MemoToTabIndex(AMemo)]
  else
    Result := GetDisplayFilename((AMemo as TIDEScintFileEdit).Filename); { Also see UpdateIncludedFilesMemos }
end;

{ Also see MemoToTabIndex }
function TMainForm.TabIndexToMemo(const ATabIndex, AMaxTabIndex: Integer): TIDEScintEdit;
begin
  if ATabIndex = 0 then
    Result := FMemos[0] { First tab displays the main memo which is FMemos[0] }
  else if FPreprocessorOutputMemo.Used and (ATabIndex = AMaxTabIndex) then
    Result := FMemos[1] { Last tab displays the preprocessor output memo which is FMemos[1] }
  else begin
    { Only count used memos not explicitly hidden by the user }
    var TabIndex := 0;
    for var MemoIndex := FirstIncludedFilesMemoIndex to FFileMemos.Count-1 do begin
      if FFileMemos[MemoIndex].Used and (FHiddenFiles.IndexOf(FFileMemos[MemoIndex].Filename) = -1) then begin
        Inc(TabIndex);
        if TabIndex = ATabIndex then begin
          Result := FMemos[MemoIndex + 1];   { Other tabs display include files which start at second tab but at FMemos[2] }
          Exit;
        end;
      end;
    end;

    raise Exception.Create('TabIndexToMemo failed');
  end;
end;

procedure TMainForm.MoveCaretAndActivateMemo(AMemo: TIDEScintEdit; const LineNumberOrPosition: Integer;
  const AlwaysResetColumnEvenIfOnRequestedLineAlready: Boolean; const IsPosition: Boolean;
  const PositionVirtualSpace: Integer);
var
  Pos: Integer;
begin
  { Reopen tab if needed }
  if AMemo is TIDEScintFileEdit then begin
    var FileName := (AMemo as TIDEScintFileEdit).Filename;
    var HiddenFileIndex := FHiddenFiles.IndexOf(Filename);
    if HiddenFileIndex <> -1 then begin
      ReopenTabOrTabs(HiddenFileIndex, False);
      { The above call to ReopenTabOrTabs will currently lead to a call to UpdateIncludedFilesMemos which
        sets up all the memos. Currently it will keep same memo for the reopened file but in case it no
        longer does at some point: look it up again }
      AMemo := nil;
      for var Memo in FFileMemos do begin
        if Memo.Used and PathSame(Memo.Filename, Filename) then begin
          AMemo := Memo;
          Break;
        end;
      end;
      if AMemo = nil then
        raise Exception.Create('AMemo MIA');
    end;
  end;

  { Move caret }
  if IsPosition then
    Pos := LineNumberOrPosition
  else if AlwaysResetColumnEvenIfOnRequestedLineAlready or (AMemo.CaretLine <> LineNumberOrPosition) then
    Pos := AMemo.GetPositionFromLine(LineNumberOrPosition)
  else
    Pos := AMemo.CaretPosition; { Not actually moving caret - it's already were we want it}

  AMemo.EnsurePositionInViewVertically(Pos);
  AMemo.CaretPosition := Pos;
  if IsPosition then
    AMemo.CaretVirtualSpace := PositionVirtualSpace;

  { Activate memo }
  MemosTabSet.TabIndex := MemoToTabIndex(AMemo); { This causes MemosTabSetClick to show the memo }
end;

procedure TMainForm.SetErrorLine(const AMemo: TIDEScintFileEdit; const ALine: Integer);
var
  OldLine: Integer;
begin
  if AMemo <> FErrorMemo then begin
    SetErrorLine(FErrorMemo, -1);
    FErrorMemo := AMemo;
  end;

  if FErrorMemo.ErrorLine <> ALine then begin
    OldLine := FErrorMemo.ErrorLine;
    FErrorMemo.ErrorLine := ALine;
    if OldLine >= 0 then
      UpdateLineMarkers(FErrorMemo, OldLine);
    if FErrorMemo.ErrorLine >= 0 then begin
      FErrorMemo.ErrorCaretPosition := FErrorMemo.CaretPosition;
      UpdateLineMarkers(FErrorMemo, FErrorMemo.ErrorLine);
    end;
  end;
end;

procedure TMainForm.SetStepLine(const AMemo: TIDEScintFileEdit; ALine: Integer);
var
  OldLine: Integer;
begin
  if AMemo <> FStepMemo then begin
    SetStepLine(FStepMemo, -1);
    FStepMemo := AMemo;
  end;

  if FStepMemo.StepLine <> ALine then begin
    OldLine := FStepMemo.StepLine;
    FStepMemo.StepLine := ALine;
    if OldLine >= 0 then
      UpdateLineMarkers(FStepMemo, OldLine);
    if FStepMemo.StepLine >= 0 then
      UpdateLineMarkers(FStepMemo, FStepMemo.StepLine);
  end;
end;

procedure TMainForm.HideError;
begin
  SetErrorLine(FErrorMemo, -1);
  if not FCompiling then
    StatusBar.Panels[spExtraStatus].Text := '';
end;

procedure TMainForm.BackNavButtonClick(Sender: TObject);
begin
  NavigateBack;
end;

procedure TMainForm.ForwardNavButtonClick(Sender: TObject);
begin
  NavigateForward;
end;

procedure TMainForm.WMAppCommand(var Message: TMessage);
begin
  if HandleNavigationAppCommand(Message) then
    Message.Result := 1
  else
    inherited;
end;

procedure TMainForm.NavPopupMenuClick(Sender: TObject);
begin
  UpdateNavigationMenu(Sender as TMenuItem);
end;

procedure TMainForm.UpdateCaretPosPanelAndBackNavStack;
begin
  { Update panel }
  var Text: String;
  if (FActiveMemo.SelectionCount > 1) or not FActiveMemo.SelEmpty then begin
    { Show selection info }
    var CharacterCount, LineCount: Integer;
    GetSelectionCharacterAndLineCounts(FActiveMemo, CharacterCount, LineCount);
    if FActiveMemo.SelectionCount = 1 then
      { Single non-empty selection }
      Text := Format('%4d|%4d', [CharacterCount, LineCount])
    else if FActiveMemo.SelectionMode in [ssmRectangular, ssmThinRectangular] then begin
      { Rectangular selection: rows x widest row, then = when all rows are equally
        wide or -> otherwise, then total chars }
      const Rows = FActiveMemo.SelectionCount;
      var MaxRowWidth := 0;
      var AllRowsEqualWidth := True;
      var FirstRowWidth := 0;
      for var I := 0 to Rows-1 do begin
        const RowWidth = FActiveMemo.GetCharacterCount(
          FActiveMemo.SelectionStartPosition[I], FActiveMemo.SelectionEndPosition[I]);
        if I = 0 then
          FirstRowWidth := RowWidth
        else if RowWidth <> FirstRowWidth then
          AllRowsEqualWidth := False;
        MaxRowWidth := Max(MaxRowWidth, RowWidth);
      end;
      var WidthSeparator: String;
      if AllRowsEqualWidth then
        WidthSeparator := '='
      else
        WidthSeparator := '->';
      Text := Format('%4dx%4d%s%4d', [Rows, MaxRowWidth, WidthSeparator, CharacterCount]);
    end else
      { Multiple stream selections, including all-empty multi-carets }
      Text := Format('%4d:%4d|%4d', [FActiveMemo.SelectionCount, CharacterCount, LineCount]);
  end else begin
    { Show caret line and column }
    Text := Format('%4d:%4d', [FActiveMemo.CaretLine + 1,
      FActiveMemo.CaretColumnExpandedForTabs + 1]);
  end;
  if FOptions.ShowCaretPosition then begin
    { Debug: show more caret info }
    const CaretPos = FActiveMemo.CaretPosition;
    const Section = TInnoSetupStyler.GetSectionFromLineState(FActiveMemo.Lines.State[FActiveMemo.CaretLine], False);
    const Style = FActiveMemo.GetStyleAtPosition(CaretPos);
    Text := Format('%s-%s@%d+%d:%s', [
      SectionToSectionName(Section),
      Copy(GetEnumName(TypeInfo(TInnoSetupStylerStyle), Style), 3, MaxInt),
      CaretPos, FActiveMemo.CaretVirtualSpace, Text]);
  end;
  StatusBar.Panels[spCaretPos].Text := Text;

  UpdateBackNavigationStack;
end;

procedure TMainForm.UpdateEditModeStatusPanel;
const
  InsertText: array[Boolean] of String = (SStatusOverwrite, SStatusInsert);
begin
  if FActiveMemo.ReadOnly then
    StatusBar.Panels[spEditMode].Text := LFmtMessage(SStatusReadOnly)
  else
    StatusBar.Panels[spEditMode].Text := LFmtMessage(InsertText[FActiveMemo.InsertMode]);
end;

procedure TMainForm.UpdateFindRegExUI;
const
  FindRegExText: array[Boolean] of String = ('', '.*');
begin
  StatusBar.Panels[spFindRegEx].Text := FindRegExText[FOptions.FindRegEx];
end;

procedure TMainForm.UpdateMemosTabSetVisibility;
begin
  var AnyIncludedFileMemoUsed := False;
  for var I := FirstIncludedFilesMemoIndex to FFileMemos.Count-1 do
    if FFileMemos[I].Used then
      AnyIncludedFileMemoUsed := True;
  MemosTabSet.Visible := FPreprocessorOutputMemo.Used or AnyIncludedFileMemoUsed;
  if not MemosTabSet.Visible then
    MemosTabSet.TabIndex := 0; { For next time }
end;

procedure TMainForm.UpdateModifiedStatusPanel;
begin
  if FActiveMemo.Modified then
    StatusBar.Panels[spModified].Text := LFmtMessage(SStatusModified)
  else
    StatusBar.Panels[spModified].Text := '';
end;

{ Set DontUpdateRelatedVisibilty if you're going to call this function again, avoids flicker.
  Set IncludedFilesJustAdded if FIncludedFiles was just filled, to reload memos which no longer match
  their file on disk. The memos must be unmodified, because the reload discards changes without a prompt. }
procedure TMainForm.UpdatePreprocMemos(const DontUpdateRelatedVisibilty, IncludedFilesJustAdded: Boolean);

  procedure UpdatePreprocessorOutputMemo(const NewTabs, NewHints: TStringList;
    const NewCloseButtons: TBoolList);
  begin
    if FOptions.ShowPreprocessorOutput and (FPreprocessorOutput <> '') and
       (FMainMemo.Lines.Text.TrimRight <> FPreprocessorOutput) then begin
      NewTabs.Add(LFmtMessage(SCompilerPreprocessorOutput));
      NewHints.Add('');
      NewCloseButtons.Add(False);
      ResetLiveScriptObjectFactoryForMemo(FPreprocessorOutputMemo);
      FPreprocessorOutputMemo.ReadOnly := False;
      try
        FPreprocessorOutputMemo.Lines.Text := FPreprocessorOutput;
        FPreprocessorOutputMemo.ClearUndo;
      finally
        FPreprocessorOutputMemo.ReadOnly := True;
      end;
      ResetMemoHorizontalScroll(FPreprocessorOutputMemo);
      RemoveMemoBadLinesFromNavigation(FPreprocessorOutputMemo);
      FPreprocessorOutputMemo.Used := True;
    end else begin
      if FPreprocessorOutputMemo.Used then
        RemoveMemoFromNavigation(FPreprocessorOutputMemo);
      FPreprocessorOutputMemo.Used := False;
      FPreprocessorOutputMemo.Visible := False;
    end;
  end;

  procedure HideFileMemo(const Memo: TIDEScintFileEdit);
  begin
    Memo.BreakPoints.Clear;
    RemoveMemoFromNavigation(Memo); { Also for an unused memo, which can still hold entries }
    Memo.Used := False;
    Memo.Visible := False;
  end;

  { Moves the navigation entries of the files which moved to another memo. Must
    be called after the memos have been assigned to the included files but
    before OpenFile is called for any of them, else the moved entries are
    checked against the wrong file }
  procedure UpdateNavigationForNewIncludedFilesMemos;
  begin
    const MemoMap = TIDEScintEditNavMemoMap.Create;
    try
      for var I := FirstIncludedFilesMemoIndex to FFileMemos.Count-1 do begin
        const Memo = FFileMemos[I];
        if Memo.Used then begin
          var NewMemo: TIDEScintFileEdit := nil; { Stays nil if the file is no longer included or has no memo anymore }
          for var IncludedFile in FIncludedFiles do begin
            if PathSame(IncludedFile.Filename, Memo.Filename) then begin
              NewMemo := IncludedFile.Memo;
              Break;
            end;
          end;
          if NewMemo <> Memo then
            MemoMap.Add(Memo, NewMemo);
        end;
      end;
      ReplaceMemosInNavigation(MemoMap);
    finally
      MemoMap.Free;
    end;
  end;

  procedure UpdateIncludedFilesMemos(const NewTabs, NewHints: TStringList;
    const NewCloseButtons: TBoolList);
  begin
    if FOptions.OpenIncludedFiles and (FIncludedFiles.Count > 0) then begin
      { Assign all memos first, so the navigation entries can follow their files
        before any file is loaded, and so a file which fails to open below does
        not move the files after it to other memos }
      var NextMemoIndex := FirstIncludedFilesMemoIndex;
      for var IncludedFile in FIncludedFiles do begin
        if NextMemoIndex < FFileMemos.Count then begin
          IncludedFile.Memo := FFileMemos[NextMemoIndex];
          Inc(NextMemoIndex);
        end else
          IncludedFile.Memo := nil; { We're out of memos :( }
      end;
      UpdateNavigationForNewIncludedFilesMemos;

      var NextTabIndex := 1; { First tab displays the main memo  }
      for var IncludedFile in FIncludedFiles do begin
        if IncludedFile.Memo = nil then
          Continue;
        try
          const MemoHasFile = IncludedFile.Memo.Used and
            PathSame(IncludedFile.Memo.Filename, IncludedFile.Filename);
          if not MemoHasFile or
             (IncludedFilesJustAdded and
              (not IncludedFile.HasLastWriteTimeWhenAdded or not IncludedFile.Memo.HasFileLastWriteTime or
               (CompareFileTime(IncludedFile.Memo.FileLastWriteTime, IncludedFile.LastWriteTimeWhenAdded) <> 0))) then begin
            IncludedFile.Memo.Filename := IncludedFile.Filename;
            IncludedFile.Memo.CompilerFileIndex := IncludedFile.CompilerFileIndex;
            OpenFile(IncludedFile.Memo, IncludedFile.Filename, False,
              MemoHasFile and FOptions.UndoAfterReload); { Also updates FileLastWriteTime }
            IncludedFile.Memo.Used := True;
          end else begin
            { The memo assigned to the included file already has that file loaded
              so no call to OpenFile is needed. However, it could be that
              CompilerFileIndex is not set yet. This happens if the initial load
              was from the history loaded by LoadKnownIncludedAndHiddenFiles and
              is followed by the user doing a compile. }
            if IncludedFile.Memo.CompilerFileIndex = UnknownCompilerFileIndex then
              IncludedFile.Memo.CompilerFileIndex := IncludedFile.CompilerFileIndex;
          end;

          if FHiddenFiles.IndexOf(IncludedFile.Filename) = -1 then begin
            NewTabs.Insert(NextTabIndex, GetDisplayFilename(IncludedFile.Filename)); { Also see MemoToTabName }
            NewHints.Insert(NextTabIndex, GetFileTitle(IncludedFile.Filename));
            NewCloseButtons.Insert(NextTabIndex, True);
            Inc(NextTabIndex);
          end;
        except on E: Exception do
          begin
            StatusMessage(smkWarning, LFmtMessage(SCompilerStatusFailedToOpenIncludedFile, [E.Message]));
            HideFileMemo(IncludedFile.Memo);
            IncludedFile.Memo := nil;
          end;
        end;
      end;
      { Hide any remaining memos }
      for var I := NextMemoIndex to FFileMemos.Count-1 do
        HideFileMemo(FFileMemos[I]);
    end else begin
      for var I := FirstIncludedFilesMemoIndex to FFileMemos.Count-1 do
        HideFileMemo(FFileMemos[I]);
      for var IncludedFile in FIncludedFiles do
        IncludedFile.Memo := nil;
    end;
  end;

  function FindTabHint(const Hints: TStrings; const Hint: String): Integer;
  begin
    for Result := 0 to Hints.Count-1 do
      if PathSame(Hints[Result], Hint) then
        Exit;
    Result := -1;
  end;

var
  NewTabs, NewHints: TStringList;
  NewCloseButtons: TBoolList;
begin
  var SavedActiveFileHint: String;
  if FActiveMemo is TIDEScintFileEdit then
    SavedActiveFileHint := GetFileTitle((FActiveMemo as TIDEScintFileEdit).Filename)
  else begin
    if FActiveMemo <> FPreprocessorOutputMemo then
      raise Exception.Create('Unexpected non-file memo');
    SavedActiveFileHint := '';
  end;

  NewTabs := nil;
  NewHints := nil;
  NewCloseButtons := nil;
  try
    NewTabs := TStringList.Create;
    NewTabs.Add(MemosTabSet.Tabs[0]); { 'Main Script' }
    NewHints := TStringList.Create;
    NewHints.Add(GetFileTitle(FMainMemo.Filename)); { Also see above }
    NewCloseButtons := TBoolList.Create;
    NewCloseButtons.Add(False);

    UpdatePreprocessorOutputMemo(NewTabs, NewHints, NewCloseButtons);
    UpdateIncludedFilesMemos(NewTabs, NewHints, NewCloseButtons);

    { Set new tabs, keeping same file open even if it moved to
      another memo. We can use the tab hints for it: the tab we want
      is the one with the hint that matches SavedActiveFileHint. }
    const SaveTabIndex = MemosTabSet.TabIndex;
    MemosTabSet.Tabs := NewTabs;
    MemosTabSet.Hints := NewHints;
    MemosTabSet.CloseButtons := NewCloseButtons;
    const I = FindTabHint(MemosTabSet.Hints, SavedActiveFileHint);
    if I <> -1 then
       MemosTabSet.TabIndex := I;
    if MemosTabSet.TabIndex = SaveTabIndex then begin
      { If TabIndex stayed the same then the tabset won't perform a Click but we need this to make
       sure the right memo is visible - so trigger it ourselves }
      MemosTabSetClick(MemosTabSet);
   end;
  finally
    NewCloseButtons.Free;
    NewHints.Free;
    NewTabs.Free;
  end;

  if not DontUpdateRelatedVisibilty then begin
    UpdateMemosTabSetVisibility;
    UpdateBevel1Visibility;
  end;
end;

procedure TMainForm.MemoUpdateUI(Sender: TObject; Updated: TScintEditUpdates);

  procedure UpdatePendingSquiggly(const AMemo: TIDEScintEdit);
  var
    Pos: Integer;
    Value: Boolean;
  begin
    { Check for the inPendingSquiggly indicator on either side of the caret }
    Pos := AMemo.CaretPosition;
    Value := False;
    if AMemo.CaretVirtualSpace = 0 then begin
      Value := AMemo.GetIndicatorAtPosition(minPendingSquiggly, Pos);
      if not Value and (Pos > 0) then
        Value := AMemo.GetIndicatorAtPosition(minPendingSquiggly, Pos-1);
    end;
    if not Value then begin
      { Stop reporting the caret position to the styler (until the next
        Change event) so a token doesn't enter pending-squiggly state if the
        caret comes to it and something styles the line }
      AMemo.ReportCaretPositionToStyler := False;
    end;
    if AMemo.CaretOnPendingSquiggly <> Value then begin
      AMemo.CaretOnPendingSquiggly := Value;
      { If caret has left a pending squiggly, force restyle of the line }
      if not Value then
        AMemo.RestyleLine(AMemo.GetLineFromPosition(AMemo.PendingSquigglyCaretPos));
    end;
    AMemo.PendingSquigglyCaretPos := Pos;
  end;

  procedure UpdateBraceHighlighting(const AMemo: TIDEScintEdit);
  const
    OpeningBraces: TSysCharSet = ['(', '[', '{', '<'];
    ClosingBraces: TSysCharSet = [')', ']', '}', '>'];

    function HighlightPos(const AMemo: TIDEScintEdit; const CaretPos: Integer;
      const Before: Boolean; const Braces: TSysCharSet): Boolean;
    begin
      var Pos := CaretPos;
      if Before then begin
        if Pos > 0 then
          Pos := AMemo.GetPositionBefore(Pos)
        else
          Exit(False);
      end;
      var C := AMemo.GetByteAtPosition(Pos);
      Result := C in Braces;
      if Result then begin
        var MatchPos := AMemo.GetPositionOfMatchingBrace(Pos);
        if MatchPos >= 0 then
          AMemo.SetBraceHighlighting(Pos, MatchPos)
        else begin
          { Found an unmatched brace: highlight it as bad unless it's an opening
            brace and the caret is at the end of the line }
          var CaretLineEndPos := AMemo.GetLineEndPosition(AMemo.CaretLine);
          if (C in ClosingBraces) or (CaretPos <> CaretLineEndPos) then
            AMemo.SetBraceBadHighlighting(Pos)
          else
            AMemo.SetBraceHighlighting(-1, -1);
        end;
      end;
    end;

  begin
    var Highlighted := False;
    var Section := TInnoSetupStyler.GetSectionFromLineState(AMemo.Lines.State[AMemo.CaretLine]);
    if (Section <> scNone) and (AMemo.CaretVirtualSpace = 0) then begin
      var Pos := AMemo.CaretPosition;
      Highlighted := Highlighted or HighlightPos(AMemo, Pos, False, OpeningBraces);
      Highlighted := Highlighted or HighlightPos(AMemo, Pos, False, ClosingBraces);
      Highlighted := Highlighted or HighlightPos(AMemo, Pos, True, ClosingBraces);
      Highlighted := Highlighted or HighlightPos(AMemo, Pos, True, OpeningBraces);
    end;
    if not Highlighted then
      AMemo.SetBraceHighlighting(-1, -1);
  end;

begin
  { Hide the horizontal scrollbar if no line is too wide anymore. Resets only if
    all lines fit vertically, because otherwise a line out of view can still be
    too wide. }
  if (Sender = FActiveMemo) and not FActiveMemo.WordWrap and
     (Updated * [suContent, suFolding] <> []) then
    FActiveMemo.ResetScrollWidth(True);

  if FMinimap.Visible and (Sender = FActiveMemo) then begin
    { Syncing now keeps the minimap from first painting at its old position,
      except after a scroll or fold alone: Scintilla reports those only when
      the memo paints, which can be after the minimap's paint. MemoPainted
      catches the rest. }
    if suFolding in Updated then
      FMinimap.SyncFolding;
    if Updated * [suContent, suVScroll, suHScroll, suFolding] <> [] then begin
      FMinimap.SyncScrollPosition;
      UpdateMinimapShadow;
    end;
  end;

  if Updated * [suContent, suSelection] = [] then
    Exit;

  var Memo := Sender as TIDEScintEdit;

  if (Memo = FErrorMemo) and ((FErrorMemo.ErrorLine < 0) or (FErrorMemo.CaretPosition <> FErrorMemo.ErrorCaretPosition)) then
    HideError;

  if Memo = FActiveMemo then begin
    UpdateCaretPosPanelAndBackNavStack;
    UpdateEditModeStatusPanel;
  end;

  UpdatePendingSquiggly(Memo);
  UpdateBraceHighlighting(Memo);
  CallTipsHandleUpdateUI(Memo);
  UpdateOccurrenceIndicators(Memo);

  if InspectorPanel.Visible and (Memo = FActiveMemo) then
    FInspector.UpdateFromCaret;
  if NavigatorPanel.Visible and (Memo = FActiveMemo) then
    FNavigator.UpdateFromCaret;
  if FMinimap.Visible and (Memo = FActiveMemo) then
    FMinimap.SyncSelections;
end;

procedure TMainForm.MemoModifiedChange(Sender: TObject);
begin
  if Sender = FActiveMemo then
    UpdateModifiedStatusPanel;
end;

procedure TMainForm.MemoPainted(Sender: TObject);
begin
  { Lazy rewrapping sends no OnUpdateUI unless the top line changes, so we
    handle it here. In Scintilla's Editor.cxx, only ContainerNeedsUpdate makes
    it send one, and WrapLines calls it only through SetTopLine, when the top
    line changes.
    The shadow depends on the scroll width, which Scintilla can widen while
    painting, after it sent OnUpdateUI, so we handle that here too.
    This also runs on every caret blink, so SyncScrollPosition and
    UpdateMinimapShadow must stay cheap! }
  if FMinimap.Visible and (Sender = FActiveMemo) then begin
    FMinimap.SyncScrollPosition;
    UpdateMinimapShadow;
  end;
end;

procedure TMainForm.MemoCallTipArrowClick(Sender: TObject;
  const Up: Boolean);
begin
  CallTipsHandleArrowClick(FActiveMemo, Up);
end;

procedure TMainForm.MemoChange(Sender: TObject; const Info: TScintEditChangeInfo);

  procedure MemoLinesInserted(Memo: TIDEScintFileEdit; FirstLine, Count: integer);
  begin
    for var I := 0 to FDebugEntriesCount-1 do
      if (FDebugEntries[I].FileIndex = Memo.CompilerFileIndex) and
         (FDebugEntries[I].LineNumber >= FirstLine) then
        Inc(FDebugEntries[I].LineNumber, Count);

    var FindResultsChanged := False;
    for var I := FindResultsList.Items.Count-1 downto 0 do begin
      const FindResult = FindResultsList.Items.Objects[I] as TFindResult;
      if FindResult <> nil then begin
        if PathSame(FindResult.Filename, Memo.Filename) and
           (FindResult.Line >= FirstLine) then begin
          const NewLine = FindResult.Line + Count;
          UpdateFindResult(FindResult, I, NewLine, Memo.GetPositionFromLine(NewLine));
          FindResultsChanged := True;
        end;
      end;
    end;
    if FindResultsChanged then
      UpdateFindResultsListScrollWidth;

    if Assigned(Memo.LineState) and (FirstLine < Memo.LineStateCount) then begin
      { Grow FStateLine if necessary }
      var GrowAmount := (Memo.LineStateCount + Count) - Memo.LineStateCapacity;
      if GrowAmount > 0 then begin
        if GrowAmount < LineStateGrowAmount then
          GrowAmount := LineStateGrowAmount;
        ReallocMem(Memo.LineState, SizeOf(TLineState) * (Memo.LineStateCapacity + GrowAmount));
        Inc(Memo.LineStateCapacity, GrowAmount);
      end;
      { Shift existing line states and clear the new ones }
      for var I := Memo.LineStateCount-1 downto FirstLine do
        Memo.LineState[I + Count] := Memo.LineState[I];
      for var I := FirstLine to FirstLine + Count - 1 do
        Memo.LineState[I] := lnUnknown;
      Inc(Memo.LineStateCount, Count);
    end;

    if Memo.StepLine >= FirstLine then
      Inc(Memo.StepLine, Count);
    if Memo.ErrorLine >= FirstLine then
      Inc(Memo.ErrorLine, Count);

    var BreakPointsChanged := False;
    for var I := 0 to Memo.BreakPoints.Count-1 do begin
      const Line = Memo.BreakPoints[I];
      if Line >= FirstLine then begin
        Memo.BreakPoints[I] := Line + Count;
        BreakPointsChanged := True;
      end;
    end;
    if BreakPointsChanged then
      BuildAndSaveBreakPointLines(Memo);

    FNavStacks.LinesInserted(Memo, FirstLine, Count);
  end;

  procedure MemoLinesDeleted(Memo: TIDEScintFileEdit; FirstLine, Count,
    FirstAffectedLine: Integer);
  begin
    for var I := 0 to FDebugEntriesCount-1 do begin
      const DebugEntry: PDebugEntry = @FDebugEntries[I];
      if (DebugEntry.FileIndex = Memo.CompilerFileIndex) and
         (DebugEntry.LineNumber >= FirstLine) then begin
        if DebugEntry.LineNumber < FirstLine + Count then
          DebugEntry.LineNumber := -1
        else
          Dec(DebugEntry.LineNumber, Count);
      end;
    end;

    var FindResultsChanged := False;
    for var I := FindResultsList.Items.Count-1 downto 0 do begin
      const FindResult = FindResultsList.Items.Objects[I] as TFindResult;
      if FindResult <> nil then begin
        if PathSame(FindResult.Filename, Memo.Filename) and
           (FindResult.Line >= FirstLine) then begin
          if FindResult.Line < FirstLine + Count then
            FindResultsList.Items.Delete(I)
          else begin
            const NewLine = FindResult.Line - Count;
            UpdateFindResult(FindResult, I, NewLine, Memo.GetPositionFromLine(NewLine));
          end;
          FindResultsChanged := True;
        end;
      end;
    end;
    if FindResultsChanged then
      UpdateFindResultsListScrollWidth;

    if Assigned(Memo.LineState) then begin
      { Shift existing line states }
      if FirstLine < Memo.LineStateCount - Count then begin
        for var I := FirstLine to Memo.LineStateCount - Count - 1 do
          Memo.LineState[I] := Memo.LineState[I + Count];
        Dec(Memo.LineStateCount, Count);
      end
      else begin
        { There's nothing to shift because the last line(s) were deleted, or
          line(s) past FLineStateCount }
        if Memo.LineStateCount > FirstLine then
          Memo.LineStateCount := FirstLine;
      end;
    end;

    if Memo.StepLine >= FirstLine then begin
      if Memo.StepLine < FirstLine + Count then
        Memo.StepLine := -1
      else
        Dec(Memo.StepLine, Count);
    end;
    if Memo.ErrorLine >= FirstLine then begin
      if Memo.ErrorLine < FirstLine + Count then
        Memo.ErrorLine := -1
      else
        Dec(Memo.ErrorLine, Count);
    end;

    var BreakPointsChanged := False;
    for var I := Memo.BreakPoints.Count-1 downto 0 do begin
      const Line = Memo.BreakPoints[I];
      if Line >= FirstLine then begin
        if Line < FirstLine + Count then begin
          Memo.BreakPoints.Delete(I);
          BreakPointsChanged := True;
        end else begin
          Memo.BreakPoints[I] := Line - Count;
          BreakPointsChanged := True;
        end;
      end;
    end;
    if BreakPointsChanged then
      BuildAndSaveBreakPointLines(Memo);

    if FNavStacks.LinesDeleted(Memo, FirstLine, Count) then
      UpdateNavigationButtons;
    { We do NOT update FCurrentNavItem here so it might point to a line that's
      deleted until next UpdateCaretPosPanelAndBackNavStack by UpdateMemoUI }

    { When lines are deleted, Scintilla insists on moving all of the deleted
      lines' markers to the line on which the deletion started
      (FirstAffectedLine). This is bad for us as e.g. it can result in the line
      having two conflicting markers (or two of the same marker). There's no
      way to stop it from doing that, or to easily tell which markers came from
      which lines, so we simply delete and re-create all markers on the line. }
    UpdateLineMarkers(Memo, FirstAffectedLine);
  end;

  procedure MemoLinesInsertedOrDeleted(Memo: TIDEScintFileEdit);
  begin
    var FirstLine := Memo.GetLineFromPosition(Info.StartPos);
    const FirstAffectedLine = FirstLine;
    { If the deletion/insertion does not start on the first character of Line,
      then we consider the first deleted/inserted line to be the following
      line (Line+1). This way, if you press Del at the end of line 1, the dot
      on line 2 is removed, while line 1's dot stays intact. }
    if Info.StartPos > Memo.GetPositionFromLine(FirstLine) then
      Inc(FirstLine);
    if Info.LinesDelta > 0 then
      MemoLinesInserted(Memo, FirstLine, Info.LinesDelta)
    else
      MemoLinesDeleted(Memo, FirstLine, -Info.LinesDelta, FirstAffectedLine);
  end;

var
  Memo: TIDEScintFileEdit;
begin
  if not (Sender is TIDEScintFileEdit) then
    Exit;

  Memo := TIDEScintFileEdit(Sender);

  if Memo.OpeningFile then
    Exit;

  FModifiedAnySinceLastCompile := True;
  if FDebugging then
    FModifiedAnySinceLastCompileAndGo := True
  else begin
    { Modified while not debugging or opening a file; free the debug info and clear the dots }
    DestroyDebugInfo;
  end;

  if Info.LinesDelta <> 0 then
    MemoLinesInsertedOrDeleted(Memo);

  const Factory = LiveScriptObjectFactoryForMemo(Memo);
  if Factory <> nil then
    Factory.Change(Info);

  if Memo = FErrorMemo then begin
    { When the Delete key is pressed, the caret doesn't move, so reset
      FErrorCaretPosition to ensure that OnUpdateUI calls HideError }
    FErrorMemo.ErrorCaretPosition := -1;
  end;

  { The change should trigger restyling. Allow the styler to see the current
    caret position in case it wants to set a pending squiggly indicator. }
  Memo.ReportCaretPositionToStyler := True;
end;

procedure TMainForm.MemoCharAdded(Sender: TObject; Ch: AnsiChar);

  function LineIsBlank(const Line: Integer): Boolean;
  begin
    var S := FActiveMemo.Lines.RawLines[Line];
    Result := S.IsBlank;
  end;

begin
  if FOptions.AutoIndent and (Ch = FActiveMemo.LineEndingString[Length(FActiveMemo.LineEndingString)]) then begin
    { Add to the new line any (remaining) indentation from the previous line }
    const NewLine = FActiveMemo.CaretLine;
    var PreviousLine := NewLine-1;
    if PreviousLine >= 0 then begin
      const NewIndent = FActiveMemo.GetLineIndentation(NewLine);
      { If no indentation was moved from the previous line to the new line
        (i.e., there are no spaces/tabs directly to the right of the new
        caret position), and the previous line is completely empty (0 length),
        then use the indentation from the last line containing non-space
        characters. }
      if (NewIndent = 0) and (FActiveMemo.Lines.RawLineLengths[PreviousLine] = 0) then begin
        Dec(PreviousLine);
        while (PreviousLine >= 0) and LineIsBlank(PreviousLine) do
          Dec(PreviousLine);
      end;
      if PreviousLine >= 0 then begin
        const PreviousIndent = FActiveMemo.GetLineIndentation(PreviousLine);
        FActiveMemo.SetLineIndentation(NewLine, NewIndent + PreviousIndent);
        FActiveMemo.CaretPosition := FActiveMemo.GetPositionFromLineExpandedColumn(NewLine,
          PreviousIndent);
      end;
    end;
  end;

  AutoCompleteAndCallTipsHandleCharAdded(FActiveMemo, Ch);
end;

procedure TMainForm.MemoHintShow(Sender: TObject; var Info: TScintHintInfo);

  function GetCodeVariableDebugEntryFromFileLineCol(FileIndex, Line, Col: Integer; out DebugEntry: PVariableDebugEntry): Boolean;
  var
    I: Integer;
  begin
    { FVariableDebugEntries uses 1-based line and column numbers }
    Inc(Line);
    Inc(Col);
    Result := False;
    for I := 0 to FVariableDebugEntriesCount-1 do begin
      if (FVariableDebugEntries[I].FileIndex = FileIndex) and
         (FVariableDebugEntries[I].LineNumber = Line) and
         (FVariableDebugEntries[I].Col = Col) then begin
        DebugEntry := @FVariableDebugEntries[I];
        Result := True;
        Break;
      end;
    end;
  end;

  function GetCodeColumnFromPosition(const Pos: Integer): Integer;
  var
    LinePos: Integer;
    S: TScintRawString;
    U: String;
  begin
    { [Code] lines get converted from the editor's UTF-8 to UTF-16 Strings when
      passed to the compiler. This can lead to column number discrepancies
      between Scintilla and ROPS. This code simulates the conversion to try to
      find out where ROPS thinks a Pos resides. }
    LinePos := FActiveMemo.GetPositionFromLine(FActiveMemo.GetLineFromPosition(Pos));
    S := FActiveMemo.GetRawTextRange(LinePos, Pos);
    U := FActiveMemo.ConvertRawStringToString(S);
    Result := Length(U);
  end;

  function FindVarOrFuncRange(const Pos: Integer): TScintRange;
  begin
    { Note: The GetPositionAfter is needed so that when the mouse is over a '.'
      between two words, it won't match the word to the left of the '.' }
    const SavedWordChars = FActiveMemo.WordChars;
    FActiveMemo.SetDefaultWordChars;
    try
      Result.StartPos := FActiveMemo.GetWordStartPosition(FActiveMemo.GetPositionAfter(Pos), True);
      Result.EndPos := FActiveMemo.GetWordEndPosition(Pos, True);
    finally
      FActiveMemo.SetWordChars(SavedWordChars);
    end;
  end;

  function FindConstRange(const Pos: Integer): TScintRange;
  var
    BraceLevel, ConstStartPos, Line, LineEndPos, I: Integer;
    C: AnsiChar;
  begin
    Result.StartPos := 0;
    Result.EndPos := 0;
    BraceLevel := 0;
    ConstStartPos := -1;
    Line := FActiveMemo.GetLineFromPosition(Pos);
    LineEndPos := FActiveMemo.GetLineEndPosition(Line);
    I := FActiveMemo.GetPositionFromLine(Line);
    while I < LineEndPos do begin
      if (I > Pos) and (BraceLevel = 0) then
        Break;
      C := FActiveMemo.GetByteAtPosition(I);
      if C = '{' then begin
        if FActiveMemo.GetByteAtPosition(I + 1) = '{' then
          Inc(I)
        else begin
          if BraceLevel = 0 then
            ConstStartPos := I;
          Inc(BraceLevel);
        end;
      end
      else if (C = '}') and (BraceLevel > 0) then begin
        Dec(BraceLevel);
        if (BraceLevel = 0) and (ConstStartPos <> -1) then begin
          if (Pos >= ConstStartPos) and (Pos <= I) then begin
            Result.StartPos := ConstStartPos;
            Result.EndPos := I + 1;
            Exit;
          end;
          ConstStartPos := -1;
        end;
      end;
      I := FActiveMemo.GetPositionAfter(I);
    end;
  end;

  procedure UpdateInfo(var Info: TScintHintInfo; const HintStr: String; const Range: TScintRange; const Memo: TIDEScintEdit);
  begin
    Info.HintStr := HintStr;
    Info.CursorRect.TopLeft := Memo.GetPointFromPosition(Range.StartPos);
    Info.CursorRect.BottomRight := Memo.GetPointFromPosition(Range.EndPos);
    Info.CursorRect.Bottom := Info.CursorRect.Top + Memo.LineHeight;
    Info.HideTimeout := High(Integer); { infinite }
  end;

begin
  const Pos = FActiveMemo.GetPositionFromPoint(Info.CursorPos, True, True);
  if Pos < 0 then
    Exit;
  const Line = FActiveMemo.GetLineFromPosition(Pos);

  { Check if cursor is over an ISPP expression context. Checked before
    [Code] so it wins when an ISPP directive line sits inside [Code]. }
  if FMemosStyler.ISPPInstalled then begin
    const VarOrFuncRange = FindVarOrFuncRange(Pos);
    if VarOrFuncRange.EndPos > VarOrFuncRange.StartPos then begin
      const LinePos = FActiveMemo.GetPositionFromLine(Line);
      var IsPragmaContext: Boolean;
      if IsInISPPLineContext(FActiveMemo, LinePos, VarOrFuncRange.StartPos, IsPragmaContext) and not IsPragmaContext then begin
        const Name = FActiveMemo.GetTextRange(VarOrFuncRange.StartPos, VarOrFuncRange.EndPos);
        var Count: Integer;
        const FunctionDefinition = GetISPPFunctionDefinition(Name, 0, Count);
        if Count > 0 then begin
          if Count <> 1 then
            raise Exception.CreateFmt('MemoHintShow: unexpected Count (%d)', [Count]);
          const HintStr = ScriptFuncHeaderKindToStr(FunctionDefinition.HeaderKind) +
            String(FunctionDefinition.ScriptFuncWithoutHeader);
          UpdateInfo(Info, HintStr, VarOrFuncRange, FActiveMemo);
        end;
        { Exit whether we found the function or not: should not try to
          lookup [Code] variable or function since we already detected
          ISPP expression context. }
        Exit;
      end;
    end;
  end;

  { Check if cursor is over a [Code] variable or function }
  if TInnoSetupStyler.GetSectionFromLineState(FActiveMemo.Lines.State[Line]) = scCode then begin
    const VarOrFuncRange = FindVarOrFuncRange(Pos);
    if VarOrFuncRange.EndPos > VarOrFuncRange.StartPos then begin
      var HintStr := '';
      var DebugEntry: PVariableDebugEntry;
      if (FActiveMemo is TIDEScintFileEdit) and (FDebugClientWnd <> 0) and
         GetCodeVariableDebugEntryFromFileLineCol((FActiveMemo as TIDEScintFileEdit).CompilerFileIndex,
           Line, GetCodeColumnFromPosition(VarOrFuncRange.StartPos), DebugEntry) then begin
        var Output: String;
        case EvaluateVariableEntry(DebugEntry, Output) of
          1, 2: HintStr := Output;
        else
          HintStr := LFmtMessage(SEvaluateHintUnknownError2);
        end;
      end else begin
        const Name = FActiveMemo.GetTextRange(VarOrFuncRange.StartPos, VarOrFuncRange.EndPos);
        { A dot before the word selects the member lookup, like the call tips' ClassOrRecordMember detection }
        const PositionBeforeWordStartPos = FActiveMemo.GetPositionBefore(VarOrFuncRange.StartPos);
        const ClassMember = (PositionBeforeWordStartPos >= FActiveMemo.GetPositionFromLine(Line)) and
          (FActiveMemo.GetByteAtPosition(PositionBeforeWordStartPos) = '.');
        const UserDefined = BuildUserDefinedFunctionDefinitions(FActiveMemo, Line, ClassMember);
        var Index := 0;
        var Count: Integer;
        var FunctionDefinition := GetScriptFunctionDefinition(ClassMember, Name, Index, UserDefined, Count);
        while Index < Count do begin
          if Index <> 0 then
            FunctionDefinition := GetScriptFunctionDefinition(ClassMember, Name, Index, UserDefined);
          if HintStr <> '' then
            HintStr := HintStr + #13;
          HintStr := HintStr + ScriptFuncHeaderKindToStr(FunctionDefinition.HeaderKind) +
            String(FunctionDefinition.ScriptFuncWithoutHeader);
          Inc(Index);
        end;
      end;

      if HintStr <> '' then begin
        UpdateInfo(Info, HintStr, VarOrFuncRange, FActiveMemo);
        Exit;
      end;
    end;
  end;

  if FDebugClientWnd <> 0 then begin
    { Check if cursor is over a constant }
    const ConstRange = FindConstRange(Pos);
    if ConstRange.EndPos > ConstRange.StartPos then begin
      var HintStr := FActiveMemo.GetTextRange(ConstRange.StartPos, ConstRange.EndPos);
      var Output: String;
      case EvaluateConstant(HintStr, Output) of
        1: HintStr := LFmtMessage(SEvaluateHintSuccess, [HintStr, Output]);
        2: HintStr := LFmtMessage(SEvaluateHintException, [HintStr, Output]);
      else
        HintStr := LFmtMessage(SEvaluateHintUnknownError, [HintStr]);
      end;
      UpdateInfo(Info, HintStr, ConstRange, FActiveMemo);
    end;
  end;
end;

procedure TMainForm.MainMemoDropFiles(Sender: TObject; X, Y: Integer;
  AFiles: TStrings);
begin
  if (AFiles.Count > 0) and ConfirmCloseFile(True) then
    OpenFile(FMainMemo, AFiles[0], True);
end;

procedure TMainForm.MemoZoom(Sender: TObject);
begin
  if not FSynchingZoom then begin
    FSynchingZoom := True;
    try
      for var Memo in FMemos do
        if Memo <> Sender then
          Memo.Zoom := (Sender as TScintEdit).Zoom;
    finally
      FSynchingZoom := False;
    end;
    UpdateMinimapReservationsAndLayout;
    FActiveMemo.ResetScrollWidth;
    UpdateMinimapShadow;
  end;
end;

procedure TMainForm.MemoResizeOrLineNumbersWidthChange(Sender: TObject);
begin
  { Also runs when the vertical scrollbar shows or hides, which changes the
    reservation }
  const Memo = Sender as TIDEScintEdit;
  UpdateMinimapReservation(Memo);
  if Memo = FActiveMemo then
    UpdateMinimapLayout;
end;

procedure TMainForm.StatusBarResize(Sender: TObject);
begin
  { Without this, on Windows XP with themes, the status bar's size grip gets
    corrupted as the form is resized }
  if StatusBar.HandleAllocated then
    InvalidateRect(StatusBar.Handle, nil, True);
end;

procedure TMainForm.WMDebuggerQueryVersion(var Message: TMessage);
begin
  Message.Result := LRESULT(FCompilerVersion.BinVersion);
end;

procedure TMainForm.WMDebuggerHello(var Message: TMessage);
var
  PID: DWORD;
  WantCodeText: Boolean;
begin
  FDebugClientWnd := HWND(Message.WParam);

  { Save debug client process handle }
  if FDebugClientProcessHandle <> 0 then begin
    { Shouldn't get here, but just in case, don't leak a handle }
    CloseHandle(FDebugClientProcessHandle);
    FDebugClientProcessHandle := 0;
  end;
  PID := 0;
  if GetWindowThreadProcessId(FDebugClientWnd, @PID) <> 0 then
    FDebugClientProcessHandle := OpenProcess(SYNCHRONIZE or PROCESS_TERMINATE,
      False, PID);

  WantCodeText := Bool(Message.LParam);
  if WantCodeText then
    SendCopyDataMessageStr(FDebugClientWnd, Handle, CD_DebugClient_CompiledCodeTextA, FCompiledCodeText);
  SendCopyDataMessageStr(FDebugClientWnd, Handle, CD_DebugClient_CompiledCodeDebugInfoA, FCompiledCodeDebugInfo);

  UpdateRunMenuItems;
end;

procedure TMainForm.WMDebuggerGoodbye(var Message: TMessage);
begin
  ReplyMessage(0);
  DebuggingStopped(True);
end;

procedure TMainForm.GetMemoAndDebugEntryFromMessage(Kind, Index: Integer; var Memo: TIDEScintFileEdit; var DebugEntry: PDebugEntry);

  function GetMemoFromDebugEntryFileIndex(const FileIndex: Integer): TIDEScintFileEdit;
  var
    Memo: TIDEScintFileEdit;
  begin
    Result := nil;
    if FOptions.OpenIncludedFiles then begin
      for Memo in FFileMemos do begin
        if Memo.Used and (Memo.CompilerFileIndex = FileIndex) then begin
          Result := Memo;
          Exit;
        end;
      end;
    end else if FMainMemo.CompilerFileIndex = FileIndex then
      Result := FMainMemo;
  end;

var
  I: Integer;
begin
  for I := 0 to FDebugEntriesCount-1 do begin
    if (FDebugEntries[I].Kind = Kind) and (FDebugEntries[I].Index = Index) then begin
      Memo := GetMemoFromDebugEntryFileIndex(FDebugEntries[I].FileIndex);
      DebugEntry := @FDebugEntries[I];
      Exit;
    end;
  end;
  Memo := nil;
  DebugEntry := nil;
end;

procedure TMainForm.BringToForeground;
{ Brings our top window to the foreground. Called when pausing while
  debugging. }
var
  TopWindow: HWND;
begin
  TopWindow := GetThreadTopWindow;
  if TopWindow <> 0 then begin
    { First ask the debug client to call SetForegroundWindow() on our window.
      If we don't do this then Windows (98/2000+) will prevent our window from
      becoming activated if the debug client is currently in the foreground. }
    SendMessage(FDebugClientWnd, WM_DebugClient_SetForegroundWindow,
      WPARAM(TopWindow), 0);
    { Now call SetForegroundWindow() ourself. Why? When a remote thread calls
      SetForegroundWindow(), the request is queued; the window doesn't actually
      become active until the next time the window's thread checks the message
      queue. This call causes the window to become active immediately. }
    SetForegroundWindow(TopWindow);
  end;
end;

procedure TMainForm.DebuggerStepped(var Message: TMessage; const Intermediate: Boolean);
var
  Memo: TIDEScintFileEdit;
  DebugEntry: PDebugEntry;
  LineNumber: Integer;
begin
  GetMemoAndDebugEntryFromMessage(Integer(Message.WParam), Integer(Message.LParam), Memo, DebugEntry);
  if (Memo = nil) or (DebugEntry = nil) then
    Exit;

  LineNumber := DebugEntry.LineNumber;

  if LineNumber < 0 then { UninstExe has a DebugEntry but not a line number }
    Exit;

  if (LineNumber < Memo.LineStateCount) and
     (Memo.LineState[LineNumber] <> lnEntryProcessed) then begin
    Memo.LineState[LineNumber] := lnEntryProcessed;
    UpdateLineMarkers(Memo, LineNumber);
  end;

  if (FStepMode = smStepOut) and DebugEntry.StepOutMarker then
    FStepMode := smStepInto { Pause on next line }
  else if (FStepMode = smStepInto) or
          ((FStepMode = smStepOver) and not Intermediate) or
          ((FStepMode = smRunToCursor) and
          (FRunToCursorPoint.Kind = Integer(Message.WParam)) and
          (FRunToCursorPoint.Index = Message.LParam)) or
          (Memo.BreakPoints.IndexOf(LineNumber) <> -1) then begin
    MoveCaretAndActivateMemo(Memo, LineNumber, True);
    HideError;
    SetStepLine(Memo, LineNumber);
    BringToForeground;
    { Tell Setup to pause }
    Message.Result := 1;
    FPaused := True;
    FPausedAtCodeLine := DebugEntry.Kind = Ord(deCodeLine);
    UpdateRunMenuItems;
    UpdateCaption;
  end;
end;

procedure TMainForm.WMDebuggerStepped(var Message: TMessage);
begin
  DebuggerStepped(Message, False);
end;

procedure TMainForm.WMDebuggerSteppedIntermediate(var Message: TMessage);
begin
  DebuggerStepped(Message, True);
end;

procedure TMainForm.WMDPIChanged(var Message: TMessage);
begin
  inherited;
  for var Memo in FMemos do
    Memo.DPIChanged(Message);
  FMinimap.DPIChanged(Message);
end;

procedure TMainForm.WMDebuggerException(var Message: TMessage);
var
  Memo: TIDEScintFileEdit;
  DebugEntry: PDebugEntry;
  LineNumber: Integer;
  S: String;
begin
  if FOptions.PauseOnDebuggerExceptions then begin
    GetMemoAndDebugEntryFromMessage(Integer(Message.WParam), Integer(Message.LParam), Memo, DebugEntry);

    if DebugEntry <> nil then
      LineNumber := DebugEntry.LineNumber
    else
      LineNumber := -1;

    if (Memo <> nil) and (LineNumber >= 0) then begin
      MoveCaretAndActivateMemo(Memo, LineNumber, True);
      SetStepLine(Memo, -1);
      SetErrorLine(Memo, LineNumber);
    end;

    BringToForeground;
    { Tell Setup to pause }
    Message.Result := 1;
    FPaused := True;
    FPausedAtCodeLine := (DebugEntry <> nil) and (DebugEntry.Kind = Ord(deCodeLine));
    UpdateRunMenuItems;
    UpdateCaption;

    ReplyMessage(Message.Result);  { so that Setup enters a paused state now }
    if LineNumber >= 0 then begin
      S := LFmtMessage(SRuntimeErrorLine, [LineNumber + 1, AddPeriod(FDebuggerException)]);
      if (Memo <> nil) and (Memo.Filename <> '') then
        S := Memo.Filename + SNewLine2 + S;
      MsgBox(S, LFmtMessage(SRuntimeErrorTitle), mbCriticalError, mb_Ok)
    end else
      MsgBox(AddPeriod(FDebuggerException), LFmtMessage(SRuntimeErrorTitle), mbCriticalError, mb_Ok);
  end;
end;

procedure TMainForm.WMDebuggerSetForegroundWindow(var Message: TMessage);
begin
  SetForegroundWindow(HWND(Message.WParam));
end;

procedure TMainForm.WMDebuggerCallStackCount(var Message: TMessage);
begin
  FCallStackCount := Cardinal(Message.WParam);
end;

procedure TMainForm.WMCopyData(var Message: TWMCopyData);
begin
  const CopyDataMsg = DWORD(Message.CopyDataStruct.dwData);
  case CopyDataMsg of
    CD_Debugger_ReplyW: begin
        FReplyString := '';
        SetString(FReplyString, PChar(Message.CopyDataStruct.lpData),
          Message.CopyDataStruct.cbData div SizeOf(Char));
        Message.Result := 1;
      end;
    CD_Debugger_ExceptionW: begin
        SetString(FDebuggerException, PChar(Message.CopyDataStruct.lpData),
          Message.CopyDataStruct.cbData div SizeOf(Char));
        Message.Result := 1;
      end;
    CD_Debugger_UninstExeW: begin
        SetString(FUninstExe, PChar(Message.CopyDataStruct.lpData),
          Message.CopyDataStruct.cbData div sizeOf(Char));
        Message.Result := 1;
      end;
    CD_Debugger_LogMessageW: begin
        var S: String;
        SetString(S, PChar(Message.CopyDataStruct.lpData),
          Message.CopyDataStruct.cbData div SizeOf(Char));
        DebugLogMessage(S);
        Message.Result := 1;
      end;
    CD_Debugger_TempDirW: begin
        { Paranoia: Store it in a local variable first. That way, if there's
          a problem reading the string FTempDir will be left unmodified.
          Gotta be extra careful when storing a path we'll be deleting. }
        var S: String;
        SetString(S, PChar(Message.CopyDataStruct.lpData),
          Message.CopyDataStruct.cbData div SizeOf(Char));
        { Extreme paranoia: If there are any embedded nulls, discard it. }
        if Pos(#0, S) <> 0 then
          S := '';
        FTempDir := S;
        Message.Result := 1;
      end;
    CD_Debugger_CallStackW: begin
        var S: String;
        SetString(S, PChar(Message.CopyDataStruct.lpData),
          Message.CopyDataStruct.cbData div SizeOf(Char));
        DebugShowCallStack(S, FCallStackCount);
        Message.Result := 1;
      end;
  end;
end;

function TMainForm.DestroyLineState(const AMemo: TIDEScintFileEdit): Boolean;
begin
  if Assigned(AMemo.LineState) then begin
    AMemo.LineStateCapacity := 0;
    AMemo.LineStateCount := 0;
    FreeMem(AMemo.LineState);
    AMemo.LineState := nil;
    Result := True;
  end else
    Result := False;
end;

procedure TMainForm.DestroyDebugInfo;
var
  HadDebugInfo: Boolean;
  Memo: TIDEScintFileEdit;
begin
  HadDebugInfo := False;
  for Memo in FFileMemos do
    if DestroyLineState(Memo) then
      HadDebugInfo := True;

  FDebugEntriesCount := 0;
  FreeMem(FDebugEntries);
  FDebugEntries := nil;

  FVariableDebugEntriesCount := 0;
  FreeMem(FVariableDebugEntries);
  FVariableDebugEntries := nil;

  FCompiledCodeText := '';
  FCompiledCodeDebugInfo := '';

  { Clear all dots and reset breakpoint icons (unless exiting; no point) }
  if HadDebugInfo and not(csDestroying in ComponentState) then
    UpdateAllMemosLineMarkers;
end;

var
  PrevCompilerFileIndex: Integer;
  PrevMemo: TIDEScintFileEdit;

procedure TMainForm.ParseDebugInfo(DebugInfo: Pointer);

  function GetMemoFromCompilerFileIndex(const CompilerFileIndex: Integer): TIDEScintFileEdit;
  var
    Memo: TIDEScintFileEdit;
  begin
    if (PrevCompilerFileIndex <> CompilerFileIndex) then begin
      PrevMemo := nil;
      for Memo in FFileMemos do begin
        if Memo.Used and (Memo.CompilerFileIndex = CompilerFileIndex) then begin
          PrevMemo := Memo;
          Break;
        end;
      end;
      PrevCompilerFileIndex := CompilerFileIndex;
    end;
    Result := PrevMemo;
  end;

{ This creates and fills the DebugEntries and Memo LineState arrays }
var
  Header: PDebugInfoHeader;
  Memo: TIDEScintFileEdit;
  I: Integer;
begin
  DestroyDebugInfo;

  Header := DebugInfo;
  if (Header.ID <> DebugInfoHeaderID) or
     (Header.Version <> DebugInfoHeaderVersion) then
    raise Exception.Create('Unrecognized debug info format');

  try
    for Memo in FFileMemos do begin
      if Memo.Used then begin
        I := Memo.Lines.Count;
        Memo.LineState := AllocMem(SizeOf(TLineState) * (I + LineStateGrowAmount));
        Memo.LineStateCapacity := I + LineStateGrowAmount;
        Memo.LineStateCount := I;
      end;
    end;

    Inc(PByte(DebugInfo), SizeOf(Header^));

    FDebugEntriesCount := Header.DebugEntryCount;
    var Size := FDebugEntriesCount * SizeOf(TDebugEntry);
    GetMem(FDebugEntries, Size);
    Move(DebugInfo^, FDebugEntries^, Size);
    for I := 0 to FDebugEntriesCount-1 do
      Dec(FDebugEntries[I].LineNumber);
    Inc(PByte(DebugInfo), Size);

    FVariableDebugEntriesCount := Header.VariableDebugEntryCount;
    Size := FVariableDebugEntriesCount * SizeOf(TVariableDebugEntry);
    GetMem(FVariableDebugEntries, Size);
    Move(DebugInfo^, FVariableDebugEntries^, Size);
    Inc(PByte(DebugInfo), Size);

    SetString(FCompiledCodeText, PAnsiChar(DebugInfo), Header.CompiledCodeTextLength);
    Inc(PByte(DebugInfo), Header.CompiledCodeTextLength);

    SetString(FCompiledCodeDebugInfo, PAnsiChar(DebugInfo), Header.CompiledCodeDebugInfoLength);

    PrevCompilerFileIndex := UnknownCompilerFileIndex;

    for I := 0 to FDebugEntriesCount-1 do begin
      if FDebugEntries[I].LineNumber >= 0 then begin
        Memo := GetMemoFromCompilerFileIndex(FDebugEntries[I].FileIndex);
        if (Memo <> nil) and (FDebugEntries[I].LineNumber < Memo.LineStateCount) then begin
          if Memo.LineState[FDebugEntries[I].LineNumber] = lnUnknown then
            Memo.LineState[FDebugEntries[I].LineNumber] := lnHasEntry;
        end;
      end;
    end;
    UpdateAllMemosLineMarkers;
  except
    DestroyDebugInfo;
    raise;
  end;
end;

procedure TMainForm.ResetAllMemosLineState;
{ Changes green dots back to grey dots }
var
  Memo: TIDEScintFileEdit;
  I: Integer;
begin
  for Memo in FFileMemos do begin
    if Memo.Used and Assigned(Memo.LineState) then begin
      for I := 0 to Memo.LineStateCount-1 do begin
        if Memo.LineState[I] = lnEntryProcessed then begin
          Memo.LineState[I] := lnHasEntry;
          UpdateLineMarkers(Memo, I);
        end;
      end;
    end;
  end;
end;

procedure TMainForm.CheckIfTerminated;
var
  H: THandle;
begin
  if FDebugging then begin
    { Check if the process hosting the debug client (e.g. Setup or the
      uninstaller second phase) has terminated. If the debug client hasn't
      connected yet, check the initial process (e.g. SetupLdr or the
      uninstaller first phase) instead. }
    if FDebugClientWnd <> 0 then
      H := FDebugClientProcessHandle
    else
      H := FProcessHandle;
    if WaitForSingleObject(H, 0) <> WAIT_TIMEOUT then
      DebuggingStopped(True);
  end;
end;

procedure TMainForm.DebuggingStopped(const WaitForTermination: Boolean);

  function GetExitCodeText: String;
  var
    ExitCode: DWORD;
  begin
    { Note: When debugging an uninstall, this will get the exit code off of
      the first phase process, since that's the exit code users will see when
      running the uninstaller outside the debugger. }
    case WaitForSingleObject(FProcessHandle, 0) of
      WAIT_OBJECT_0:
        begin
          if GetExitCodeProcess(FProcessHandle, ExitCode) then begin
            { If the high bit is set, the process was killed uncleanly (e.g.
              by a debugger). Show the exit code as hex in that case. }
            if ExitCode and $80000000 <> 0 then
              Result := LFmtMessage(SDebugExitCodeHex, [LFmtMessage(DebugTargetStrings[FDebugTarget]), Format('%.8x', [ExitCode])])
            else
              Result := LFmtMessage(SDebugExitCodeDecimal, [LFmtMessage(DebugTargetStrings[FDebugTarget]), Format('%u', [ExitCode])]);
          end
          else
            Result := LFmtMessage(SDebugExitCodeGetFailed, [LFmtMessage(DebugTargetStrings[FDebugTarget]), 'GetExitCodeProcess']);
        end;
      WAIT_TIMEOUT:
        Result := LFmtMessage(SDebugExitCodeStillRunning, [LFmtMessage(DebugTargetStrings[FDebugTarget])]);
    else
      Result := LFmtMessage(SDebugExitCodeWaitFailed, [LFmtMessage(DebugTargetStrings[FDebugTarget]), 'WaitForSingleObject']);
    end;
  end;

var
  ExitCodeText: String;
begin
  if WaitForTermination then begin
    { Give the initial process time to fully terminate so we can successfully
      get its exit code }  
    WaitForSingleObject(FProcessHandle, 5000);
  end;
  FDebugging := False;
  FDebugClientWnd := 0;
  ExitCodeText := GetExitCodeText;
  if FDebugClientProcessHandle <> 0 then begin
    CloseHandle(FDebugClientProcessHandle);
    FDebugClientProcessHandle := 0;
  end;
  CloseHandle(FProcessHandle);
  FProcessHandle := 0;
  FTempDir := '';
  CheckIfTerminatedTimer.Enabled := False;
  HideError;
  SetStepLine(FStepMemo, -1);
  UpdateRunMenuItems;
  UpdateCaption;
  DebugLogMessage(SLitStatusEventPrefix + ExitCodeText);
  StatusBar.Panels[spExtraStatus].Text := ' ' + ExitCodeText;
end;

procedure TMainForm.DetachDebugger;
begin
  CheckIfTerminated;
  if not FDebugging then Exit;
  SendNotifyMessage(FDebugClientWnd, WM_DebugClient_Detach, 0, 0);
  DebuggingStopped(False);
end;

function TMainForm.AskToDetachDebugger(const ReloadFilename: String): Boolean;
const
  StopDebugTargetMessages: array[Boolean] of String = (
    SCompilerStopDebugTargetBeforeCommand,
    SCompilerStopDebugTargetBeforeReload);
  DetachDebuggerMessages: array[Boolean] of String = (
    SCompilerDetachDebuggerConfirm,
    SCompilerDetachDebuggerConfirmBeforeReload);
begin
  const DebugTarget = LFmtMessage(DebugTargetStrings[FDebugTarget]);
  const BeforeReload = ReloadFilename <> '';
  if FDebugClientWnd = 0 then begin
    MsgBox(LFmtMessage(StopDebugTargetMessages[BeforeReload], [DebugTarget, ReloadFilename]),
      LFmtMessage(SCompilerFormCaption), mbError, MB_OK);
    Result := False;
  end else if MsgBox(LFmtMessage(DetachDebuggerMessages[BeforeReload], [DebugTarget, ReloadFilename]),
     LFmtMessage(SCompilerFormCaption), mbError, MB_OKCANCEL) = IDOK then begin
    DetachDebugger;
    Result := True;
  end else
    Result := False;
end;

procedure TMainForm.RMenuClick(Sender: TObject);
begin
  UpdateRunMenu(RMenu);
end;

procedure TMainForm.BreakPointsPopupMenuClick(Sender: TObject);
begin
  UpdateBreakPointsMenu(Sender as TMenuItem);
end;

procedure TMainForm.UpdateKeyMapping;

type
  TKeyMappedMenu = TPair<TMenuItem, TPair<TShortcut, TToolButton>>;

  function KMM(const MenuItem: TMenuItem; const DelphiKey: Word; const DelphiShift: TShiftState;
    const VisualStudioKey: Word; const VisualStudioShift: TShiftState;
    const ToolButton: TToolButton = nil): TKeyMappedMenu;
  begin
    var AShortCut: TShortCut;
    case FOptions.KeyMappingType of
      kmtDelphi: AShortCut := ShortCut(DelphiKey, DelphiShift);
      kmtVisualStudio: AShortCut := ShortCut(VisualStudioKey, VisualStudioShift);
    else
      raise Exception.Create('Unknown FOptions.KeyMappingType');
    end;

    Result := TKeyMappedMenu.Create(MenuItem, TPair<TShortcut, TToolButton>.Create(AShortcut, ToolButton)); { These are records so no need to free }
  end;

begin
  var KeyMappedMenus := [
    KMM(FPrint, Ord('P'), [ssCtrl], 0, []), { Also see EGotoFile below }
    KMM(EFindRegEx, Ord('R'), [ssCtrl, ssAlt], Ord('R'), [ssAlt]),
    KMM(EGotoFile, VK_F12, [ssCtrl], Ord('P'), [ssCtrl]), { Also see FPrint above }
    KMM(BCompile, VK_F9, [ssCtrl], Ord('B'), [ssCtrl], CompileButton), { Also FCompileShortCut2 below }
    KMM(RRun, VK_F9, [], VK_F5, [], RunButton),
    KMM(RRunToCursor, VK_F4, [], VK_F10, [ssCtrl]),
    KMM(RStepInto, VK_F7, [], VK_F11, []),
    KMM(RStepOver, VK_F8, [], VK_F10, []),
    KMM(RStepOut, VK_F8, [ssShift], VK_F11, [ssShift]),
    KMM(RToggleBreakPoint, VK_F5, [], VK_F9, []),
    KMM(RDeleteBreakPoints, VK_F5, [ssShift, ssCtrl], VK_F9, [ssShift, ssCtrl]),
    KMM(RTerminate, VK_F2, [ssCtrl], VK_F5, [ssShift], TerminateButton),
    KMM(REvaluate, VK_F7, [ssCtrl], VK_F9, [ssShift])];

  FKeyMappedMenus.Clear;

  for var KeyMappedMenu in KeyMappedMenus do begin
    var ShortCut := KeyMappedMenu.Value.Key;
    var ToolButton := KeyMappedMenu.Value.Value;
    KeyMappedMenu.Key.ShortCut := ShortCut;
    if ToolButton <> nil then begin
      var MenuItem := KeyMappedMenu.Key;
      ToolButton.Hint := Format('%s (%s)', [RemoveAccelChar(MenuItem.Caption), NewShortCutToText(ShortCut)]);
    end;
    FKeyMappedMenus.Add(ShortCut, ToolButton);
  end;

  { Set fake shortcuts on any duplicates of the above in popup menus }

  SetFakeShortCut(RToggleBreakPoint2, RToggleBreakPoint.ShortCut);
  SetFakeShortCut(RDeleteBreakPoints2, RDeleteBreakPoints.ShortCut);

  { Handle three special cases:
    -The Nav buttons have no corresponding menu item and also no ShortCut property
     so they need special handling
    -Visual Studio and Delphi have separate Compile and Build shortcuts and the
     Compile shortcut is displayed by the menu and is set above but we want to
     allow the Build shortcuts as well for our single Build/Compile command }

  FBackNavButtonShortCut := ShortCut(VK_LEFT, [ssAlt]);
  FForwardNavButtonShortCut := ShortCut(VK_RIGHT, [ssAlt]);

  case FOptions.KeyMappingType of
    kmtDelphi:
      begin
        FBackNavButtonShortCut2 := 0;
        FForwardNavButtonShortCut2 := 0;
        FCompileShortCut2 := ShortCut(VK_F9, [ssShift]);
      end;
    kmtVisualStudio:
      begin
        FBackNavButtonShortCut2 := ShortCut(VK_OEM_MINUS, [ssCtrl]);
        FForwardNavButtonShortCut2 := ShortCut(VK_OEM_MINUS, [ssCtrl, ssShift]);
        FCompileShortCut2 := ShortCut(VK_F7, []);
      end;
  else
    raise Exception.Create('Unknown FOptions.KeyMappingType');
  end;

  BackNavButton.Hint := LFmtMessage(SNavBack, [NewShortCutToText(FBackNavButtonShortCut)]);
  FKeyMappedMenus.Add(FBackNavButtonShortCut, nil);
  ForwardNavButton.Hint := LFmtMessage(SNavForward, [NewShortCutToText(FForwardNavButtonShortCut)]);
  FKeyMappedMenus.Add(FForwardNavButtonShortCut, nil);
end;

procedure TMainForm.CreateWnd;
begin
  inherited;
  if not FStartupCloakingFinished and not ClientAreaAnimationsActive then begin
    { Prevents flicker, especially in dark mode, but even in light mode.
      Also prevents movement due to things aligning. }
    FUncloakPending := SetWindowCloaked(Handle, True);
    if FUncloakPending then
      FStartupCloakingUsed := True;
  end;
end;

procedure TMainForm.WMWindowPosChanged(var Message: TWMWindowPosChanged);
begin
  { This prevents dark mode startup flicker if cloaking was not used because of
    ClientAreaAnimationsActive, or not available. Updates FStartupClientAreaFilled. }
  TIDEForm.HandleWMWindowPosChanged(Self, Message, FStartupClientAreaFilled,
    FStartupCloakingUsed, (FTheme <> nil) and FTheme.Dark);
  inherited;
end;

procedure TMainForm.WMMove(var Message: TWMMove);
begin
  { Based on SciTE 5.50's SciTEWin::WndProc WM_MOVE but also cancels autocomplete }
  inherited;
  if FActiveMemo <> nil then
    FActiveMemo.CancelAutoCompleteAndCallTip;
end;

procedure TMainForm.Uncloak;
begin
  if FStartupCloakingFinished then
    Exit;

  if FUncloakPending then begin
    if HandleAllocated then
      SetWindowCloaked(Handle, False);
    FUncloakPending := False;
  end;

  FStartupCloakingFinished := True;
  SetMessageBoxCallbackFunc(nil, 0);
end;

class procedure TMainForm.MessageBoxCallback(const Flags: Cardinal;
  const After: Boolean; const Param: NativeInt);
begin
  { A message box is about to be shown while the main form may still be cloaked;
    uncloak first so the dialog, which would inherit the cloak, is visible }
  if not After then
    TMainForm(Param).Uncloak;
end;

procedure TMainForm.UpdateTheme;

  procedure SetListBoxWindowTheme(const ListBox: TListBox);
  begin
    ListBox.Font.Color := FTheme.Colors[tcFore];
    ListBox.Color := FTheme.Colors[tcBack];
    ListBox.Invalidate;
    SetControlWindowTheme(ListBox, FTheme.Dark);
  end;

begin
  FTheme.Typ := FOptions.ThemeType;

  {$IF RtlVersion >= 36.0}
  { For MainForm the active style only impacts:
    - Message boxes
    - Tooltips
    - Scrollbars and StatusBar
    - The inspector's filter edit
    - The inspector's checkboxes, in-place editors, drop-down buttons, and drop-down lists
    - The navigator's comboboxes
    The following components (and any children) ignore the active style because
    their StyleName is set to 'Windows' always, either by the .dfm or by code:
    - FMemos
    - FMinimap
    - ToolbarPanel
    - UpdatePanel
    - StatusSplitPanel
    - InspectorSplitPanel, InspectorCaptionText, and InspectorNoteText
    - NavigatorCaptionText
    - The 4 ListBoxes
    Setting a control's StyleName to 'Windows' also prevents all its children
    from being styled. For that reason some controls set StyleElements to []
    instead of setting StyleName. This allows children to use the active style.
    This applies to:
    - MainForm itself, for styling of scrollbars and StatusBar
    - InspectorHeaderPanel, for styling of the inspector filter edit
    - InspectorPanel, for styling of the inspector elements named above (and InspectorHeaderPanel's children)
    - NavigatorPanel, for styling of the navigator's comboboxes
    Menus ignore the active style because shMenus is removed from TStyleManager.SystemHooks
    at startup. }
  if FTheme.Dark then begin
    { Which one is present depends on the .dproj, see README.md }
    if not TStyleManager.TrySetStyle('Windows Modern Dark SE', False) then
      TStyleManager.TrySetStyle('Windows11 Modern Dark');
  end else
    TStyleManager.TrySetStyle('Windows');
  { Because StyleElements is empty it needs this: with StyleName set to an empty string, dialog boxes
    it opens, such as MsgBox, look broken }
  StyleName := TStyleManager.ActiveStyle.Name;
  {$ENDIF}

  if not Application.ShowMainForm then
    Exit;

  SetHelpFileDark(FTheme.Dark);

  InitFormTheme(Self, True);
  if RichEditForm <> nil then begin
    {$IF RtlVersion >= 36.0}
    { See above }
    RichEditForm.StyleName := TStyleManager.ActiveStyle.Name;
    {$ENDIF}
    InitFormTheme(RichEditForm, True);
    RichEditForm.UpdateTheme;
  end;

  ToolbarPanel.Color := FTheme.Colors[tcToolBack];

  MemosTabSet.UpdateTheme;
  OutputTabSet.UpdateTheme;

  for var Memo in FMemos do begin
    Memo.UpdateThemeColorsAndStyleAttributes;
    SetControlWindowTheme(Memo, FTheme.Dark);
  end;
  FMinimap.UpdateThemeColorsAndStyleAttributes;
  SetListBoxWindowTheme(CompilerOutputList);
  SetListBoxWindowTheme(DebugOutputList);
  SetListBoxWindowTheme(DebugCallStackList);
  SetListBoxWindowTheme(FindResultsList);

  { TComboBoxStyleHook subclasses the drop-down window to paint its border,
    but only does so while the combobox's window is being created. A style
    change normally handles this by recreating all windows (see
    CM_CUSTOMSTYLECHANGED in TCustomForm.WndProc) but skips forms whose
    StyleElements is empty, like MainForm. So recreate here, using Perform
    because RecreateWnd is protected in Delphi 10.4 }
  NavigatorComboBox.Perform(CM_RECREATEWND, 0, 0);
  NavigatorComboBox2.Perform(CM_RECREATEWND, 0, 0);

  ThemedToolbarVirtualImageList.ImageCollection := ImagesModule.ToolBarImageCollection[FTheme.Dark];
  ThemedMarkersAndACVirtualImageList.ImageCollection := ImagesModule.MarkersAndACImageCollection[FTheme.Dark];

  UpdateThemeData(True);
  UpdateBevel1Visibility;
  UpdateImages;
  UpdateMarginsAndAutoCompleteIcons;

  StatusSplitPanel.ParentBackground := False;
  StatusSplitPanel.Color := FTheme.Colors[tcSplitterBack];
  InspectorSplitPanel.ParentBackground := False;
  InspectorSplitPanel.Color := FTheme.Colors[tcSplitterBack];

  if not FHighContrastActive then begin
    InspectorPanel.ParentBackground := False;
    InspectorPanel.Color := FTheme.Colors[tcToolBack];
    InspectorHeaderPanel.ParentColor := True;
    InspectorCaptionText.Font.Color := FTheme.Colors[tcFore];
    InspectorNoteText.Font.Color := FTheme.Colors[tcFore];
    InspectorFilterEdit.Font.Color := FTheme.Colors[tcFore];
    NavigatorPanel.ParentBackground := False;
    NavigatorPanel.Color := FTheme.Colors[tcToolBack];
    NavigatorCaptionText.Font.Color := FTheme.Colors[tcFore];
    NavigatorComboBox.Font.Color := FTheme.Colors[tcFore];
    NavigatorComboBox2.Font.Color := FTheme.Colors[tcFore];
  end;

  FInspector.UpdateTheme(FTheme, FHighContrastActive);
  FMenuDarkBackgroundBrush.Color := FTheme.Colors[tcToolBack];
  FMenuDarkHotOrSelectedBrush.Color := $2C2C2C; { Same as themed menu drawn by Windows 11, which is close to Colors[tcBack] }

  DrawMenuBar(Handle);

 { SetPreferredAppMode doesn't work without FlushMenuThemes here: it would have
   to be called before the form is created to have an effect without
   FlushMenuThemes. So don't call SetPreferredAppMode if FlushMenuThemes is
   missing. }
  if Assigned(SetPreferredAppMode) and Assigned(FlushMenuThemes) then begin
    FMenuImageList := ThemedToolbarVirtualImageList;
    if FTheme.Dark then
      SetPreferredAppMode(PAM_FORCEDARK)
    else
      SetPreferredAppMode(PAM_FORCELIGHT);
    FlushMenuThemes;
  end else
    FMenuImageList := LightToolbarVirtualImageList;
end;

procedure TMainForm.UpdateThemeData(const Open: Boolean);

  procedure CloseThemeDataIfNeeded(var ThemeData: HTHEME);
  begin
    if ThemeData <> 0 then begin
      CloseThemeData(ThemeData);
      ThemeData := 0;
    end;
  end;

begin
  CloseThemeDataIfNeeded(FProgressThemeData);
  CloseThemeDataIfNeeded(FMenuThemeData);
  CloseThemeDataIfNeeded(FToolbarThemeData);
  CloseThemeDataIfNeeded(FStatusBarThemeData);

  if Open and UseThemes then begin
    FProgressThemeData := OpenThemeData(Handle, 'Progress');
    FMenuThemeData := OpenThemeData(Handle, 'Menu');
    if FTheme.Dark then
      FToolbarThemeData := OpenThemeData(Handle, 'DarkMode::Toolbar');
    if FToolbarThemeData = 0 then
      FToolbarThemeData := OpenThemeData(Handle, 'Toolbar');
    FStatusBarThemeData := OpenThemeData(Handle, 'Status');
  end;
end;

procedure TMainForm.UpdateUpdatePanel;
begin
  UpdatePanel.Visible := FUpdatePanelMessages.Count > 0;
  if UpdatePanel.Visible then begin
    var MessageToShowIndex := FUpdatePanelMessages.Count-1;
    UpdateLinkLabel.Tag := MessageToShowIndex;
    UpdateLinkLabel.Caption := FUpdatePanelMessages[MessageToShowIndex].Msg;
    UpdateLinkLabel.TabStop := FUpdatePanelMessages[MessageToShowIndex].HasLink;
    if not FHighContrastActive then
      UpdatePanel.Color := FUpdatePanelMessages[MessageToShowIndex].Color;
    if FUpdatePanelMessages[MessageToShowIndex].ConfigIdent.StartsWith('Purchase') then
      FDonateImageMenuItem := HPurchase
    else
      FDonateImageMenuItem := HDonate;
    UpdatePanelDonateBitBtn.Hint := RemoveAccelChar(FDonateImageMenuItem.Caption)
  end;
  UpdateBevel1Visibility;
end;

procedure TMainForm.CompileIfNecessary;

  function UnopenedIncludedFileModifiedSinceLastCompile: Boolean;
  var
    IncludedFile: TIncludedFile;
    NewTime: TFileTime;
  begin
    Result := False;
    for IncludedFile in FIncludedFiles do begin
      if (IncludedFile.Memo = nil) and IncludedFile.HasLastWriteTimeWhenCompiled and
         GetLastWriteTimeOfFile(IncludedFile.Filename, @NewTime) and
         (CompareFileTime(IncludedFile.LastWriteTimeWhenCompiled, NewTime) <> 0) then begin
        Result := True;
        Exit;
      end;
    end;
  end;

begin
  CheckIfTerminated;

  { Display warning if the user modified the script while running - does not support unopened included files  }
  if FDebugging and FModifiedAnySinceLastCompileAndGo then begin
    if MsgBox(LFmtMessage(SCompilerModifiedWhileRunningWarning),
       LFmtMessage(SCompilerFormCaption), mbError, MB_YESNO) <> IDYES then
      Abort;
    FModifiedAnySinceLastCompileAndGo := False;
    { The process may have terminated while the message box was up; check,
      and if it has, we want to recompile below }
    CheckIfTerminated;
  end;

  if not FDebugging and (FModifiedAnySinceLastCompile or UnopenedIncludedFileModifiedSinceLastCompile) then
    CompileFile('', False);
end;

procedure TMainForm.Go(const AStepMode: TStepMode);

  procedure StartProcess;
  var
    RunFilename, RunParameters, WorkingDir: String;
    Info: TShellExecuteInfo;
    SaveFocusWindow: HWND;
    WindowList: Pointer;
    ShellExecuteResult: BOOL;
    ErrorCode: DWORD;
  begin
    if FDebugTarget = dtUninstall then begin
      if FUninstExe = '' then
        raise Exception.Create(LFmtMessage(SCompilerNeedUninstExe));
      RunFilename := FUninstExe;
    end else begin
      if FCompiledExe = '' then
        raise Exception.Create(LFmtMessage(SCompilerNeedCompiledExe));
      RunFilename := FCompiledExe;
    end;
    { The UInt32 cast prevents sign extension }
    RunParameters := Format('/DEBUGWND=$%x ', [UInt32(Handle)]) + FRunParameters;

    ResetAllMemosLineState;
    DebugOutputList.Clear;
    DebugOutputList.ScrollWidth := 0;
    DebugCallStackList.Clear;
    DebugCallStackList.ScrollWidth := 0;
    if not (OutputTabSet.TabIndex in [tiDebugOutput, tiDebugCallStack]) then
      OutputTabSet.TabIndex := tiDebugOutput;
    SetStatusPanelVisible(True);

    FillChar(Info, SizeOf(Info), 0);
    Info.cbSize := SizeOf(Info);
    Info.fMask := SEE_MASK_FLAG_NO_UI or SEE_MASK_FLAG_DDEWAIT or
      SEE_MASK_NOCLOSEPROCESS or SEE_MASK_NOZONECHECKS;
    Info.Wnd := Handle;
    if FOptions.RunAsDifferentUser then
      Info.lpVerb := 'runas'
    else
      Info.lpVerb := 'open';
    Info.lpFile := PChar(RunFilename);
    Info.lpParameters := PChar(RunParameters);
    WorkingDir := PathExtractDir(RunFilename);
    Info.lpDirectory := PChar(WorkingDir);
    Info.nShow := SW_SHOWNORMAL;
    { When the RunAsDifferentUser option is enabled, it's this process that
      waits on the UAC dialog, not Setup(Ldr), so we need to disable windows to
      prevent the user from clicking other things before the UAC dialog is
      dismissed (which is definitely a possibility if the "Switch to the secure
      desktop when prompting for elevation" setting is disabled in Group
      Policy). }
    SaveFocusWindow := GetFocus;
    WindowList := DisableTaskWindows(Handle);
    try
      { Also temporarily remove the focus since a disabled window's children can
        still receive keystrokes. This is needed if Windows doesn't switch to
        the secure desktop immediately and instead shows a flashing taskbar
        button that the user must click (which happened on Windows Vista; I'm
        unable to reproduce it on Windows 11). }
      Windows.SetFocus(0);
      ShellExecuteResult := ShellExecuteEx(@Info);
      ErrorCode := GetLastError;
    finally
      EnableTaskWindows(WindowList);
      Windows.SetFocus(SaveFocusWindow);
    end;
    if not ShellExecuteResult then begin
      { Don't display error message if user clicked Cancel at UAC dialog }
      if ErrorCode = ERROR_CANCELLED then
        Abort;
      raise Exception.Create(LFmtMessage(SCompilerExecuteSetupError2, [RunFilename,
        ErrorCode, Win32ErrorString(ErrorCode)]));
    end;
    FDebugging := True;
    FPaused := False;
    FProcessHandle := Info.hProcess;
    CheckIfTerminatedTimer.Enabled := True;
    UpdateRunMenuItems;
    UpdateCaption;
    DebugLogMessage(SLitStatusEventPrefix + LFmtMessage(SDebugTargetStarted, [LFmtMessage(DebugTargetStrings[FDebugTarget])]));
  end;

  procedure ContinueProcessIfPaused(const AStepMode: TStepMode);
  begin
    if FPaused then begin
      FPaused := False;
      UpdateRunMenuItems;
      UpdateCaption;
      if DebugCallStackList.Items.Count > 0 then begin
        DebugCallStackList.Clear;
        DebugCallStackList.ScrollWidth := 0;
        DebugCallStackList.Update;
      end;
      { Tell it to continue }
      SendNotifyMessage(FDebugClientWnd, WM_DebugClient_Continue,
        WPARAM(Ord(AStepMode = smStepOver)), 0);
    end;
  end;

begin
  CompileIfNecessary;
  FStepMode := AStepMode;
  HideError;
  SetStepLine(FStepMemo, -1);
  if FDebugging then
    ContinueProcessIfPaused(AStepMode)
  else
    StartProcess;
end;

function TMainForm.EvaluateConstant(const S: String;
  out Output: String): Integer;
begin
  { This is about evaluating constants like 'app' and not [Code] variables }
  FReplyString := '';
  Result := Integer(SendCopyDataMessageStr(FDebugClientWnd, Handle,
    CD_DebugClient_EvaluateConstantW, S));
  if Result > 0 then
    Output := FReplyString;
end;

function TMainForm.EvaluateVariableEntry(const DebugEntry: PVariableDebugEntry;
  out Output: String): Integer;
begin
  FReplyString := '';
  Result := Integer(SendCopyDataMessage(FDebugClientWnd, Handle, CD_DebugClient_EvaluateVariableEntry,
    DebugEntry, SizeOf(DebugEntry^)));
  if Result > 0 then
    Output := FReplyString;
end;

procedure TMainForm.RRunClick(Sender: TObject);
begin
  Go(smRun);
end;

procedure TMainForm.RParametersClick(Sender: TObject);
begin
  ReadMRUParametersList;
  InputQueryCombo(LFmtMessage(SCompilerRunParametersTitle), LFmtMessage(SCompilerRunParametersPrompt,
    [LFmtMessage(DebugTargetStrings[dtSetup]), LFmtMessage(DebugTargetStrings[dtUninstall])]), FRunParameters, FMRUParametersList);
  if FRunParameters <> '' then
    ModifyMRUParametersList(FRunParameters, True);
end;

procedure TMainForm.RPauseClick(Sender: TObject);
begin
  if FDebugging and not FPaused then begin
    if FStepMode <> smStepInto then begin
      FStepMode := smStepInto;
      UpdateCaption;
    end
    else
      MsgBox(LFmtMessage(SCompilerPauseAlreadyPending), LFmtMessage(SCompilerFormCaption), mbError,
        MB_OK);
  end;
end;

procedure TMainForm.RRunToCursorClick(Sender: TObject);

  function GetDebugEntryFromMemoAndLineNumber(Memo: TIDEScintFileEdit; LineNumber: Integer;
    var DebugEntry: TDebugEntry): Boolean;
  var
    I: Integer;
  begin
    Result := False;
    for I := 0 to FDebugEntriesCount-1 do begin
      if (FDebugEntries[I].FileIndex = Memo.CompilerFileIndex) and
         (FDebugEntries[I].LineNumber = LineNumber) then begin
        DebugEntry := FDebugEntries[I];
        Result := True;
        Break;
      end;
    end;
  end;

begin
  CompileIfNecessary;
  if not GetDebugEntryFromMemoAndLineNumber((FActiveMemo as TIDEScintFileEdit), FActiveMemo.CaretLine, FRunToCursorPoint) then begin
    MsgBox(LFmtMessage(SCompilerNoCodeGeneratedForLine), LFmtMessage(SCompilerFormCaption),
      mbError, MB_OK);
    Exit;
  end;
  Go(smRunToCursor);
end;

procedure TMainForm.RStepIntoClick(Sender: TObject);
begin
  Go(smStepInto);
end;

procedure TMainForm.RStepOutClick(Sender: TObject);
begin
  if FPausedAtCodeLine then
    Go(smStepOut)
  else
    Go(smStepInto);
end;

procedure TMainForm.RStepOverClick(Sender: TObject);
begin
  Go(smStepOver);
end;

procedure TMainForm.RTerminateClick(Sender: TObject);
var
  S, Dir: String;
begin
  S := LFmtMessage(SCompilerTerminateProcessConfirm, [LFmtMessage(DebugTargetStrings[FDebugTarget])]);

  if FDebugTarget = dtSetup then
    S := S + SNewLine2 + LFmtMessage(SCompilerTerminateProcessSetupNote, [LFmtMessage(DebugTargetStrings[FDebugTarget])]);

  if MsgBox(S, RemoveAccelChar(RTerminate.Caption), mbConfirmation, MB_YESNO or MB_DEFBUTTON2) <> IDYES then
    Exit;
  CheckIfTerminated;
  if FDebugging then begin
    DebugLogMessage(SLitStatusEventPrefix + LFmtMessage(SDebugTerminatingProcess));
    Win32Check(TerminateProcess(FDebugClientProcessHandle, 6));
    if (WaitForSingleObject(FDebugClientProcessHandle, 5000) <> WAIT_TIMEOUT) and
       (FTempDir <> '') then begin
      Dir := FTempDir;
      FTempDir := '';
      DebugLogMessage(SLitStatusEventPrefix + LFmtMessage(SDebugRemovingTempDir, [Dir]));
      { Sleep for a bit to allow files to be unlocked by Windows,
        otherwise it fails intermittently (with Hyper-Threading, at least) }
      Sleep(50);
      if not DeleteDirTree(Dir) and DirExists(Dir) then
        DebugLogMessage(SLitStatusEventPrefix + LFmtMessage(SDebugFailedToRemoveTempDir));
    end;
    DebuggingStopped(True);
  end;
end;

procedure TMainForm.REvaluateClick(Sender: TObject);
var
  Output: String;
begin
  if InputQueryEdit(LFmtMessage(SEvaluateTitle), LFmtMessage(SEvaluatePrompt, ['{app}']),
     FLastEvaluateConstantText) then begin
    case EvaluateConstant(FLastEvaluateConstantText, Output) of
      1: MsgBox(Output, LFmtMessage(SEvaluateResultTitle), mbInformation, MB_OK);
      2: MsgBox(Output, LFmtMessage(SEvaluateErrorTitle), mbError, MB_OK);
    else
      MsgBox(LFmtMessage(SEvaluateUnknownError), LFmtMessage(SEvaluateErrorTitle), mbError, MB_OK);
    end;
  end;
end;

procedure TMainForm.CheckIfTerminatedTimerTimer(Sender: TObject);
begin
  { In cases of normal Setup termination, we receive a WM_Debugger_Goodbye
    message. But in case we don't get that, use a timer to periodically check
    if the process is no longer running. }
  CheckIfTerminated;
end;

procedure TMainForm.POutputListCopyClick(Sender: TObject);
var
  ListBox: TListBox;
  Text: String;
  I: Integer;
begin
  if CompilerOutputList.Visible then
    ListBox := CompilerOutputList
  else if DebugOutputList.Visible then
    ListBox := DebugOutputList
  else if DebugCallStackList.Visible then
    ListBox := DebugCallStackList
  else
    ListBox := FindResultsList;
  Text := '';
  if ListBox.SelCount > 0 then begin
    for I := 0 to ListBox.Items.Count-1 do begin
      if ListBox.Selected[I] then begin
        if Text <> '' then
          Text := Text + SNewLine;
        Text := Text + ListBox.Items[I];
      end;
    end;
  end;
  Clipboard.AsText := Text;
end;

procedure TMainForm.POutputListSelectAllClick(Sender: TObject);
var
  ListBox: TListBox;
  I: Integer;
begin
  if CompilerOutputList.Visible then
    ListBox := CompilerOutputList
  else if DebugOutputList.Visible then
    ListBox := DebugOutputList
  else if DebugCallStackList.Visible then
    ListBox := DebugCallStackList
  else
    ListBox := FindResultsList;
  ListBox.Items.BeginUpdate;
  try
    for I := 0 to ListBox.Items.Count-1 do
      ListBox.Selected[I] := True;
  finally
    ListBox.Items.EndUpdate;
  end;
end;

procedure TMainForm.OutputListKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  if Shift = [ssCtrl] then begin
    if Key = Ord('C') then
      POutputListCopyClick(Sender)
    else if Key = Ord('A') then
      POutputListSelectAllClick(Sender);
  end;
end;

procedure TMainForm.AppOnIdle(Sender: TObject; var Done: Boolean);
begin
  { For an explanation of this, see the comment where HandleMessage is called }
  if FCompiling then
    Done := False;

  { Everything is now painted and settled, show the window (which is also
    maximized now if that was the loaded state) }
  Uncloak;
  FBecameIdle := True;
end;

procedure TMainForm.EGotoFileClick(Sender: TObject);
begin
  const GotoFileForm = TGotoFileForm.Create(Application);
  try
    var Files: TStringList := nil;
    var ImageNames: TStringList := nil;
    try
      Files := TStringList.Create;
      ImageNames := TStringList.Create;

      { Build file list }
      Files.Add(FMainMemo.Filename);
      ImageNames.Add('document');
      for var IncludedFile in FIncludedFiles do begin
        if IncludedFile.Memo <> nil then begin
          Files.Add(IncludedFile.Filename);
          ImageNames.Add('document-script');
        end;
      end;
      if FPreprocessorOutputMemo.Used then begin
        Files.Add(MemosTabSet.Tabs[MemoToTabIndex(FPreprocessorOutputMemo)]);
        ImageNames.Add('document-script-filled');
      end;

      { Show form }
      GotoFileForm.Files := Files;
      GotoFileForm.ImageNames := ImageNames;
      if GotoFileForm.ShowModal = mrOK then begin
        { Go to file }
        const FileIndex = GotoFileForm.FileIndex;
        var GotoMemo: TIDEScintEdit := nil;
        if FileIndex = 0 then
          GotoMemo := FMainMemo
        else if FPreprocessorOutputMemo.Used and (FileIndex = Files.Count-1) then
          GotoMemo := FPreprocessorOutputMemo
        else begin
          const HiddenFileIndex = FHiddenFiles.IndexOf(Files[FileIndex]);
          if HiddenFileIndex <> -1 then
            ReopenTabOrTabs(HiddenFileIndex, True) { This activates, so don't set GotoMemo }
          else begin
            for var Memo in FFileMemos do begin
              if Memo.Used and PathSame(Memo.Filename, Files[FileIndex]) then begin
                GotoMemo := Memo;
                Break;
              end;
            end;
          end;
        end;
        if GotoMemo <> nil then
          MemosTabSet.TabIndex := MemoToTabIndex(GotoMemo);
      end;
    finally
      ImageNames.Free;
      Files.Free;
    end;
  finally
    GotoFileForm.Free;
  end;
end;

procedure TMainForm.EGotoLineClick(Sender: TObject);
begin
  if FInspector.JvInspector.Focused then begin
    if not FInspector.GoToSelectedRow then
      FActiveMemo.SetFocus; { Attempt simple switch to allow going back and forth using F6 and Ctrl+G. }
  end else begin
    var S := IntToStr(FActiveMemo.CaretLine + 1);
    if InputQueryEdit(LFmtMessage(SGotoLineTitle), LFmtMessage(SGotoLinePrompt), S) then begin
      const L = StrToIntDef(S, Low(Integer));
      if L <> Low(Integer) then begin
        const Line = Min(Max(L - 1, 0), FActiveMemo.Lines.Count-1);
        FActiveMemo.EnsurePositionInViewVertically(FActiveMemo.GetPositionFromLine(Line));
        FActiveMemo.CaretLine := Line;
      end;
    end;
  end;
end;

procedure TMainForm.StatusBarClick(Sender: TObject);
begin
  if MemosTabSet.Visible and FOptions.OpenIncludedFiles and (FHiddenFiles.Count > 0) then begin
    var Point := SmallPointToPoint(TSmallPoint(GetMessagePos()));
    var X := StatusBar.ScreenToClient(Point).X;
    var W := 0;
    for var I := 0 to StatusBar.Panels.Count-1 do begin
      Inc(W, StatusBar.Panels[I].Width);
      if X < W then begin
        if I = spHiddenFilesCount then
          (MemosTabSet.PopupMenu as TMainFormPopupMenu).Popup(Point.X, Point.Y);
        Break;
      end else if I = spHiddenFilesCount then
        Break;
    end;
  end;
end;

procedure TMainForm.StatusBarCanvasDrawPanel(Canvas: TCanvas;
  Panel: TStatusPanel; const Rect: TRect);
const
  TP_DROPDOWNBUTTONGLYPH = 7;
  TS_NORMAL = 1;
begin
  case Panel.Index of
    spHiddenFilesCount:
      if MemosTabSet.Visible and FOptions.OpenIncludedFiles and (FHiddenFiles.Count > 0) then begin
        var RText := Rect;
        if FToolbarThemeData <> 0 then begin
          Dec(RText.Right, RText.Bottom - RText.Top);
          var RGlyph := Rect;
          RGlyph.Left := RText.Right; { RGlyph is now a square }
          DrawThemeBackground(FToolbarThemeData, Canvas.Handle, TP_DROPDOWNBUTTONGLYPH, TS_NORMAL, RGlyph, nil);
        end;
        var Color: TColor := FTheme.Colors[tcFore];
        const LStyle = TStyleManager.ActiveStyle;
        if not LStyle.IsSystemStyle then begin
          const Details = LStyle.GetElementDetails(tsPane);
          LStyle.GetElementColor(Details, ecTextColor, Color);
        end;
        Canvas.Font.Color := Color;
        var S := LFmtMessage(SStatusTabsClosed, [FHiddenFiles.Count]);
        Canvas.TextRect(RText, S, [tfCenter]);
      end;
    spCompileIcon:
      if FCompiling then begin
        var BuildImageList := ImagesModule.BuildImageList[FTheme.Dark];
        ImageList_Draw(BuildImageList.Handle, FBuildAnimationFrame, Canvas.Handle,
          Rect.Left + ((Rect.Right - Rect.Left) - BuildImageList.Width) div 2,
          Rect.Top + ((Rect.Bottom - Rect.Top) - BuildImageList.Height) div 2, ILD_NORMAL);
      end;
    spCompileProgress:
      if FCompiling and (FProgressMax > 0) then begin
        var R := Rect;
        InflateRect(R, -2, -2);
        var LStyle := StyleServices(Self);
        if not LStyle.Enabled or LStyle.IsSystemStyle then
          LStyle := nil;
        if LStyle <> nil then begin
          { See Vcl.ComCtrl's TProgressBarStyleHook.Paint, .PaintFrame, and .PaintBar }
          var Details: TThemedElementDetails;
          Details.Element := teProgress;
          if LStyle.HasTransparentParts(Details) then
            LStyle.DrawParentBackground(Handle, Canvas.Handle, Details, False, @R);
          Details := LStyle.GetElementDetails(tpBar);
          LStyle.DrawElement(Canvas.Handle, Details, R);
          InflateRect(R, -1, -1);
          const W = R.Width;
          const Pos = Integer(Round(W * (FProgress / FProgressMax)));
          var FillR := R;
          FillR.Right := FillR.Left + Pos;
          Details := LStyle.GetElementDetails(tpChunk);
          LStyle.DrawElement(Canvas.Handle, Details, FillR);
        end else if FProgressThemeData = 0 then begin
          { Border }
          Canvas.Pen.Color := clBtnShadow;
          Canvas.Brush.Style := bsClear;
          Canvas.Rectangle(R);
          InflateRect(R, -1, -1);
          { Filled part }
          var SaveRight := R.Right;
          R.Right := R.Left + Integer(MulDivInt64(FProgress, R.Right - R.Left,
            FProgressMax));
          Canvas.Brush.Color := clHighlight;
          Canvas.FillRect(R);
          { Unfilled part }
          R.Left := R.Right;
          R.Right := SaveRight;
          Canvas.Brush.Color := clBtnFace;
          Canvas.FillRect(R);
        end else begin
          DrawThemeBackground(FProgressThemeData, Canvas.Handle,
            PP_BAR, 0, R, nil);
          { PP_FILL drawing on Windows 11 (and probably 10) is bugged: when
            the width of the green bar is less than ~25 pixels, the bar is
            drawn over the left border. The same thing happens with
            TProgressBar, so I don't think the API is being used incorrectly.
            Work around the bug by passing a clipping rectangle that excludes
            the left edge when running on Windows 10/11 only. (I don't know if
            earlier versions need it, or if later versions will fix it.) }
          var CR := R;
          if (Win32MajorVersion = 10) and (Win32MinorVersion = 0) then
            Inc(CR.Left);  { does this need to be DPI-scaled? }
          R.Right := R.Left + Integer(MulDivInt64(FProgress, R.Right - R.Left,
            FProgressMax));
          DrawThemeBackground(FProgressThemeData, Canvas.Handle,
            PP_FILL, PBFS_NORMAL, R, @CR);
        end;
      end;
  end;
end;

procedure TMainForm.StatusBarDrawPanel(StatusBar: TStatusBar;
  Panel: TStatusPanel; const Rect: TRect);
begin
  StatusBarCanvasDrawPanel(StatusBar.Canvas, Panel, Rect);
end;

procedure TMainForm.InvalidateStatusPanel(const Index: Integer);
var
  R: TRect;
begin
  { For some reason, the VCL doesn't offer a method for this... }
  if SendMessage(StatusBar.Handle, SB_GETRECT, Index, LPARAM(@R)) <> 0 then begin
    InflateRect(R, -1, -1);
    InvalidateRect(StatusBar.Handle, @R, True);
  end;
end;

procedure TMainForm.UpdateCompileStatusPanels(const AProgress,
  AProgressMax: Cardinal; const ASecondsRemaining: Integer;
  const ABytesCompressedPerSecond: Cardinal);
begin
  var CurTick := GetTickCount;
  var LastTick := FLastAnimationTick;
  FLastAnimationTick := CurTick;

  { Icon and text panels - updated every 500ms }
  if CurTick div 500 <> LastTick div 500 then begin
    InvalidateStatusPanel(spCompileIcon);
    FBuildAnimationFrame := (FBuildAnimationFrame + 1) mod 4;
    if ASecondsRemaining >= 0 then
      StatusBar.Panels[spExtraStatus].Text := ' ' +
        LFmtMessage(SStatusEstimatedTimeRemaining, [Format('%.2d%s%.2d%s%.2d',
          [(ASecondsRemaining div 60) div 60, FormatSettings.TimeSeparator,
           (ASecondsRemaining div 60) mod 60, FormatSettings.TimeSeparator,
           ASecondsRemaining mod 60])]) +
        '     ' + LFmtMessage(SStatusAverage,
          [Format('%.0n', [ABytesCompressedPerSecond / 1024])])
    else
      StatusBar.Panels[spExtraStatus].Text := '';
  end;

  { Progress panel and taskbar progress bar - updated every 100ms }
  if (CurTick div 100 <> LastTick div 100) and
     ((FProgress <> AProgress) or (FProgressMax <> AProgressMax)) then begin
    FProgress := AProgress;
    FProgressMax := AProgressMax;
    InvalidateStatusPanel(spCompileProgress);

    { The taskbar progress updates are slow (on Windows 11). Limiting the
      range to 64 instead of 1024 improved compression KB/sec by about 4%
      (9000 to 9400) when the rate limit above is disabled. }
    var NewValue: Cardinal := 1;  { must be at least 1 for progress bar to show }
    if AProgressMax > 0 then begin
      { Not using MulDiv here to avoid rounding up }
      NewValue := (AProgress * 64) div AProgressMax;
      if NewValue = 0 then
        NewValue := 1;
    end;
    { Don't call the function if the value hasn't changed, just in case there's
      a performance penalty. (There doesn't appear to be on Windows 11.) }
    if FTaskbarProgressValue <> NewValue then begin
      FTaskbarProgressValue := NewValue;
      SetAppTaskbarProgressValue(NewValue, 64);
    end;
  end;
end;

procedure TMainForm.WMSettingChange(var Message: TMessage);
begin
  inherited;
  if (FTheme.Typ <> ttClassic) and IsWindows10 and (Message.LParam <> 0) and (StrIComp(PChar(Message.LParam), 'ImmersiveColorSet') = 0) then begin
    FOptions.ThemeType := GetDefaultThemeType;
    UpdateTheme;
  end;
  for var Memo in FMemos do
    Memo.SettingChange(Message);
  FMinimap.SettingChange(Message);
end;

procedure TMainForm.WMThemeChanged(var Message: TMessage);
begin
  { Do not use Run to Cursor inside this function, it will interrupt the theme change }
  UpdateThemeData(True);
  inherited;
end;

procedure TMainForm.WMUAHDrawMenu(var Message: TMessage);
begin
  if FTheme.Dark then
    UAHDrawMenu(PUAHMenu(Message.lParam))
  else
    inherited;
end;

procedure TMainForm.WMUAHDrawMenuItem(var Message: TMessage);
begin
  if FTheme.Dark then
    UAHDrawMenuItem(PUAHDrawMenuItem(Message.lParam))
    else
    inherited;
end;

procedure TMainForm.WMNCActivate(var Message: TMessage);
begin
  inherited;
  UAHDrawMenuBottomLine;
end;

procedure TMainForm.WMNCPaint(var Message: TMessage);
begin
  inherited;
  UAHDrawMenuBottomLine;
end;

procedure TMainForm.RTargetClick(Sender: TObject);
var
  NewTarget: TDebugTarget;
begin
  if (Sender = RTargetSetup) or (Sender = TargetSetupButton) then
    NewTarget := dtSetup
  else
    NewTarget := dtUninstall;
  if (FDebugTarget <> NewTarget) and (not FDebugging or AskToDetachDebugger) then
    FDebugTarget := NewTarget;

  { Update always even if the user decided not to switch so the states are restored }
  UpdateTargetMenuItems;
end;

procedure TMainForm.AppOnActivate(Sender: TObject);
const
  ReloadMessages: array[Boolean] of String = (
    SCompilerFileModifiedReload,
    SCompilerFileModifiedReloadChanged);

  function OfferReloadIfModifiedOutside(const Memo: TIDEScintFileEdit): Boolean;
  { Returns True if the main script was reloaded }
  begin
    Result := False;
    if (Memo.Filename = '') or not Memo.Used then
      Exit;

    { See if the file has been modified outside the editor }
    var Changed := False;
    var NewTime: TFileTime;
    if GetLastWriteTimeOfFile(Memo.Filename, @NewTime) then begin
      if not Memo.HasFileLastWriteTime or (CompareFileTime(Memo.FileLastWriteTime, NewTime) <> 0) then begin
        if FCompilePreprocMemosUpdatePending and (Memo <> FMainMemo) then begin
          Memo.HasFileLastWriteTime := False; { Triggers UpdatePreprocMemos to reload afterwards }
          FModifiedAnySinceLastCompile := True;
          Exit;
        end;
        Memo.FileLastWriteTime := NewTime;
        Memo.HasFileLastWriteTime := True;
        Changed := True;
      end;
    end;

    { If it has been, offer to reload it }
    if Changed then begin
      if Memo <> FMainMemo then begin
        { Set regardless of the answer to the reload question: unlike for the main
          script, the next compile uses the new file even if it is not reloaded }
        FModifiedAnySinceLastCompile := True;
      end;
      if IsWindowEnabled(Handle) then begin
        if (not Memo.Modified and FOptions.Autoreload) or
           (MsgBox(LFmtMessage(ReloadMessages[Memo.Modified], [Memo.Filename]),
              LFmtMessage(SCompilerFormCaption), mbConfirmation, MB_YESNO) = IDYES) then
          if ConfirmCloseFile(False, Memo.Filename) and ((Memo <> FMainMemo) or PromptToSaveIncludedFileMemos(True)) then begin
            OpenFile(Memo, Memo.Filename, False, FOptions.UndoAfterReload);
            Result := Memo = FMainMemo;
          end;
      end
      else begin
        { When a modal dialog is up, don't offer to reload the file. Probably
          not a good idea since the dialog might be manipulating the file. }
        MsgBox(LFmtMessage(SCompilerFileModifiedOutside, [Memo.Filename]),
          LFmtMessage(SCompilerFormCaption), mbInformation, MB_OK);
      end;
    end;
  end;

begin
  { A prompt below lets the user switch away and back, which calls this again }
  if FInAppOnActivate then
    Exit;
  FInAppOnActivate := True;
  try
    { Check included files with unsaved edits first, so the user sees any external
      change before a main script reload offers to save them }
    for var I := FirstIncludedFilesMemoIndex to FFileMemos.Count-1 do
      if FFileMemos[I].Modified then
        OfferReloadIfModifiedOutside(FFileMemos[I]);

    for var Memo in FFileMemos do
      if OfferReloadIfModifiedOutside(Memo) then
        Break; { The main script was reloaded, which also reloads all include files }
  finally
    FInAppOnActivate := False;
  end;
end;

procedure TMainForm.CompilerOutputListDrawItem(Control: TWinControl;
  Index: Integer; Rect: TRect; State: TOwnerDrawState);
const
  ThemeColors: array [TStatusMessageKind] of TThemeColor = (tcGreen, tcFore, tcOrange, tcRed);
begin
  const Canvas = CompilerOutputList.Canvas;
  const S = CompilerOutputList.Items[Index];

  Canvas.FillRect(Rect);
  Inc(Rect.Left, ToCurrentPPI(2));
  if FOptions.ColorizeCompilerOutput and not (odSelected in State) then begin
    const StatusMessageKind = TStatusMessageKind(CompilerOutputList.Items.Objects[Index]);
    Canvas.Font.Color := FTheme.Colors[ThemeColors[StatusMessageKind]];
  end;
  Canvas.TextOut(Rect.Left, Rect.Top, S);
end;

procedure TMainForm.DebugOutputListDrawItem(Control: TWinControl;
  Index: Integer; Rect: TRect; State: TOwnerDrawState);
begin
  const Canvas = DebugOutputList.Canvas;
  const S = DebugOutputList.Items[Index];

  Canvas.FillRect(Rect);
  Inc(Rect.Left, ToCurrentPPI(2));
  if (S <> '') and (S[1] = #9) then
    Canvas.TextOut(Rect.Left + FDebugLogListTimestampsWidth, Rect.Top, Copy(S, 2, Maxint))
  else begin
    if (Length(S) > 20) and (S[18] = '-') and (S[19] = '-') and (S[20] = ' ') then begin
      { Draw lines that begin with '-- ' (like '-- File entry --') in bold }
      Canvas.TextOut(Rect.Left, Rect.Top, Copy(S, 1, 17));
      Canvas.Font.Style := [fsBold];
      Canvas.TextOut(Rect.Left + FDebugLogListTimestampsWidth, Rect.Top, Copy(S, 18, Maxint));
    end else
      Canvas.TextOut(Rect.Left, Rect.Top, S);
  end;
end;

procedure TMainForm.DebugCallStackListDrawItem(Control: TWinControl; Index: Integer; Rect: TRect;
  State: TOwnerDrawState);
begin
  const Canvas = DebugCallStackList.Canvas;
  const S = DebugCallStackList.Items[Index];

  Canvas.FillRect(Rect);
  Inc(Rect.Left, ToCurrentPPI(2));
  Canvas.TextOut(Rect.Left, Rect.Top, S);
end;

procedure TMainForm.FindResultsListDblClick(Sender: TObject);
var
  FindResult: TFindResult;
  Memo: TIDEScintFileEdit;
  I: Integer;
begin
  I := FindResultsList.ItemIndex;
  if I <> -1 then begin
    FindResult := FindResultsList.Items.Objects[I] as TFindResult;
    if FindResult <> nil then begin
      for Memo in FFileMemos do begin
        if Memo.Used and PathSame(Memo.Filename, FindResult.Filename) then begin
          MoveCaretAndActivateMemo(Memo, FindResult.Line, True);
          Memo.SelectAndEnsureInView(FindResult.Range);
          ActiveControl := Memo;
          Exit;
        end;
      end;
      MsgBox(LFmtMessage(SCompilerFileNotOpened), LFmtMessage(SCompilerFormCaption), mbError, MB_OK);
    end;
  end;
end;

function TMainForm.FindResultsListItemIsHeader(const Index: Integer): Boolean;
begin
  Result := FindResultsList.Items.Objects[Index] = nil;
end;

procedure TMainForm.UpdateFindResultsListScrollWidth;
begin
  { FindResultsListDrawItem draws headers in bold }
  UpdateScrollWidth(FindResultsList, FindResultsListItemIsHeader);
end;

procedure TMainForm.FindResultsListDrawItem(Control: TWinControl; Index: Integer; Rect: TRect;
  State: TOwnerDrawState);
begin
  const Canvas = FindResultsList.Canvas;
  const S = FindResultsList.Items[Index];

  Canvas.FillRect(Rect);
  Inc(Rect.Left, ToCurrentPPI(2));
  if FindResultsListItemIsHeader(Index) then begin
    Canvas.Font.Style := [fsBold];
    Canvas.TextOut(Rect.Left, Rect.Top, S);
  end else if not (odSelected in State) then begin
    const FindResult = FindResultsList.Items.Objects[Index] as TFindResult;
    if FindResult.StartIndex > 1 then begin
      const Prefix = Copy(S, 1, FindResult.StartIndex-1);
      Canvas.TextOut(Rect.Left, Rect.Top, Prefix);
      Rect.Left := Canvas.PenPos.X;
    end;
    const SaveColor = Canvas.Brush.Color;
    if FTheme.Dark then
      Canvas.Brush.Color := FTheme.Colors[tcRed]
    else
      Canvas.Brush.Color := FTheme.Colors[tcSelBack];
    const Match = Copy(S, FindResult.StartIndex, FindResult.EndIndex-FindResult.StartIndex);
    Rect.Right := Rect.Left + Canvas.TextWidth(Match);
    Canvas.TextRect(Rect, Rect.Left, Rect.Top, Match); { TextRect instead of TextOut to avoid a margin around the text }
    if FindResult.EndIndex <= Length(S) then begin
      Canvas.Brush.Color := SaveColor;
      const Postfix = Copy(S, FindResult.EndIndex, MaxInt);
      Rect.Left := Rect.Right;
      Rect.Right := Rect.Left + Canvas.TextWidth(Postfix);
      Canvas.TextRect(Rect, Rect.Left, Rect.Top, Postfix);
    end;
  end else
    Canvas.TextOut(Rect.Left, Rect.Top, S)
end;

procedure TMainForm.OutputTabSetClick(Sender: TObject);
begin
  case OutputTabSet.TabIndex of
    tiCompilerOutput:
      begin
        CompilerOutputList.BringToFront;
        CompilerOutputList.Visible := True;
        DebugOutputList.Visible := False;
        DebugCallStackList.Visible := False;
        FindResultsList.Visible := False;
      end;
    tiDebugOutput:
      begin
        DebugOutputList.BringToFront;
        DebugOutputList.Visible := True;
        CompilerOutputList.Visible := False;
        DebugCallStackList.Visible := False;
        FindResultsList.Visible := False;
      end;
    tiDebugCallStack:
      begin
        DebugCallStackList.BringToFront;
        DebugCallStackList.Visible := True;
        CompilerOutputList.Visible := False;
        DebugOutputList.Visible := False;
        FindResultsList.Visible := False;
      end;
    tiFindResults:
      begin
        FindResultsList.BringToFront;
        FindResultsList.Visible := True;
        CompilerOutputList.Visible := False;
        DebugOutputList.Visible := False;
        DebugCallStackList.Visible := False;
      end;
  end;
end;

procedure TMainForm.ToggleBreakPoint(Line: Integer);
var
  Memo: TIDEScintFileEdit;
begin
  Memo := FActiveMemo as TIDEScintFileEdit;
  const I = Memo.BreakPoints.IndexOf(Line);
  if I = -1 then
    Memo.BreakPoints.Add(Line)
  else
    Memo.BreakPoints.Delete(I);
  UpdateLineMarkers(Memo, Line);
  BuildAndSaveBreakPointLines(Memo);
end;

procedure TMainForm.MemoMarginClick(Sender: TObject; MarginNumber: Integer;
  Line: Integer);
begin
  if (MarginNumber = 1) and RToggleBreakPoint.Enabled then
    ToggleBreakPoint(Line);
end;

procedure TMainForm.MemoMarginRightClick(Sender: TObject; MarginNumber: Integer;
  Line: Integer);
begin
  if MarginNumber = 1 then begin
    var Point := SmallPointToPoint(TSmallPoint(GetMessagePos()));
    var PopupMenu := TMainFormPopupMenu.Create(Self, BreakPointsPopupMenu);
    try
      PopupMenu.Popup(Point.X, Point.Y);
    finally
      PopupMenu.Free;
    end;
  end;
end;

procedure TMainForm.RToggleBreakPointClick(Sender: TObject);
begin
  ToggleBreakPoint(FActiveMemo.CaretLine);
end;

procedure TMainForm.RDeleteBreakPointsClick(Sender: TObject);
begin
  { Also see AnyMemoHasBreakPoint }
  for var Memo in FFileMemos do begin
    if Memo.Used and (Memo.BreakPoints.Count > 0) then begin
      ClearBreakPoints(Memo, True);
      BuildAndSaveBreakPointLines(Memo);
    end;
  end;
end;

procedure TMainForm.UpdateLineMarkers(const AMemo: TIDEScintFileEdit; const Line: Integer);
var
  NewMarker: Integer;
begin
  if Line >= AMemo.Lines.Count then
    Exit;

  var StepLine := AMemo.StepLine = Line;

  NewMarker := -1;
  if AMemo.BreakPoints.IndexOf(Line) <> -1 then begin
    if AMemo.LineState = nil then
      NewMarker := mmiBreakpoint
    else if (Line < AMemo.LineStateCount) and (AMemo.LineState[Line] <> lnUnknown) then
      NewMarker := IfThen(StepLine, mmiBreakpointStep, mmiBreakpointGood)
    else
      NewMarker := mmiBreakpointBad;
  end else if StepLine then
    NewMarker := mmiStep
  else begin
    if Line < AMemo.LineStateCount then begin
      case AMemo.LineState[Line] of
        lnHasEntry: NewMarker := mmiHasEntry;
        lnEntryProcessed: NewMarker := mmiEntryProcessed;
      end;
    end;
  end;

  { Delete all markers on the line. To flush out any possible duplicates,
    even the markers we'll be adding next are deleted. }
  if AMemo.GetMarkers(Line) <> [] then
    AMemo.DeleteAllMarkersOnLine(Line);

  if NewMarker <> -1 then
    AMemo.AddMarker(Line, TScintMarkerNumber(NewMarker));

  if StepLine then
    AMemo.AddMarker(Line, mlmStep)
  else if AMemo.ErrorLine = Line then
    AMemo.AddMarker(Line, mlmError)
  else if NewMarker = mmiBreakpointBad then
    AMemo.AddMarker(Line, mlmBreakpointBad);
end;

procedure TMainForm.UpdateLinkLabelLinkClick(Sender: TObject;
  const Link: string; LinkType: TSysLinkType);
begin
  if LinkType <> sltID then
    Exit;

  if Link = 'fexit' then
    FExit.Click
  else if Link = 'hpurchase' then
    HPurchase.Click
  else if Link = 'hunregister' then
    HUnregister.Click
  else if Link = 'hwhatsnew' then
    HWhatsNew.Click
  else if Link = 'tricheditor' then
    TRichEditor.Click
  else if Link = 'toptions-vscode' then begin
    TOptionsForm.DropDownOnNextShow := odMemoKeyMapping;
    TOptions.Click;
  end else if Link = 'toptions-language' then begin
    TOptionsForm.DropDownOnNextShow := odLanguage;
    TOptions.Click;
  end else if Link = 'ideas' then
    LaunchFileOrURL('https://ideas.innosetup.nl');
end;

procedure TMainForm.UpdatePanelCloseBitBtnClick(Sender: TObject);
begin
  const MessageToHideIndex = UpdateLinkLabel.Tag;
  const UpdatePanelMessage = FUpdatePanelMessages[MessageToHideIndex];
  if UpdatePanelMessage.ConfigIdent <> '' then begin
    const Ini = TConfigIniFile.Create;
    try
      Ini.WriteInteger('UpdatePanel', UpdatePanelMessage.ConfigIdent, UpdatePanelMessage.ConfigValue);
    finally
      Ini.Free;
    end;
  end;
  FUpdatePanelMessages.Delete(MessageToHideIndex);
  UpdateUpdatePanel;
end;

procedure TMainForm.UpdatePanelDonateBitBtnClick(Sender: TObject);
begin
  FDonateImageMenuItem.Click;
end;

procedure TMainForm.UpdatePanelCloseBitBtnPaint(Sender: TObject; Canvas: TCanvas; var ARect: TRect);
const
  MENU_SYSTEMCLOSE = 17;
  MSYSC_NORMAL = 1;
begin
  var R := ARect;
  if FMenuThemeData <> 0 then begin
    var Offset := MulDiv(2, CurrentPPI, 96);
    Inc(R.Left, Offset);
    DrawThemeBackground(FMenuThemeData, Canvas.Handle, MENU_SYSTEMCLOSE, MSYSC_NORMAL, R, nil);
  end else begin
    InflateRect(R, -MulDiv(6, CurrentPPI, 96), -MulDiv(6, CurrentPPI, 96));
    Canvas.Pen.Color := Canvas.Font.Color;
    Canvas.MoveTo(R.Left, R.Top);
    Canvas.LineTo(R.Right, R.Bottom);
    Canvas.MoveTo(R.Left, R.Bottom-1);
    Canvas.LineTo(R.Right, R.Top-1);
  end;
end;

procedure TMainForm.UpdateAllMemoLineMarkers(const AMemo: TIDEScintFileEdit);
begin
  for var Line := 0 to AMemo.Lines.Count-1 do
    UpdateLineMarkers(AMemo, Line);
end;

procedure TMainForm.UpdateAllMemosLineMarkers;
begin
  for var Memo in FFileMemos do
    if Memo.Used then
      UpdateAllMemoLineMarkers(Memo);
end;

procedure TMainForm.UpdateBevel1Visibility;
begin
  { Bevel1 is the line between the toolbar and memos when there's nothing in
    between and the color of the toolbar and memo margins is the same }
  Bevel1.Visible := (ToolBarPanel.Color = FTheme.Colors[tcMarginBack]) and
                    not UpdatePanel.Visible and not MemosTabSet.Visible;
end;

initialization
  Application.OnGetActiveFormHandle := TMainForm.AppOnGetActiveFormHandle;
  InitThemeLibrary;
  InitHtmlHelpLibrary;
  { For ClearType support, try to make the default font Microsoft Sans Serif }
  if DefFontData.Name = 'MS Sans Serif' then
    DefFontData.Name := AnsiString(GetPreferredUIFont);
  CoInitialize(nil);
finalization
  CoUninitialize();
end.
