unit ScintEdit;

{
  Inno Setup
  Copyright (C) 1997-2026 Jordan Russell
  Portions by Martijn Laan
  For conditions of distribution and use, see LICENSE.TXT.

  TScintEdit component: a VCL wrapper for Scintilla
}

interface

uses
  Windows, Messages, SysUtils, Classes, Graphics, Controls, Forms, Generics.Collections, ScintInt;

const
  StyleNumbers = 32; { The syntax highlighting can use up to 32 styles }
  StyleNumberBits = 5; { 5 bits are needed to store 32 values }
  StyleNumberMask = StyleNumbers-1; { To get the 5 bits from a byte it needs to be AND-ed with $1F = 31 }
  StyleNumberUnusedBits = 8-StyleNumberBits; { 3 bits of a byte are unused }

type
  TScintAutoCompleteOrder = (sacoPreSorted, sacoPerformSort, sacoCustom);
  TScintAutomaticFoldOption = (safShow, safClick, safChange);
  TScintAutomaticFoldOptions = set of TScintAutomaticFoldOption;
  TScintCaretStyle = (scsInvisible, scsLine, scsBlock);
  TScintChangeHistory = (schDisabled, schMarkers, schIndicators);
  TScintCommand = type NativeInt;
  TScintEditAutoCompleteSelectionEvent = TNotifyEvent;
  TScintEditCallTipArrowClick = procedure(Sender: TObject; const Up: Boolean) of object;
  TScintEditChangeInfo = record
    Inserting: Boolean;
    StartPos, Length, LinesDelta: Integer;
  end;
  TScintEditChangeEvent = procedure(Sender: TObject;
    const Info: TScintEditChangeInfo) of object;
  TScintEditCharAddedEvent = procedure(Sender: TObject; Ch: AnsiChar) of object;
  TScintEditDropFilesEvent = procedure(Sender: TObject; X, Y: Integer;
    AFiles: TStrings) of object;
  TScintHintInfo = Controls.THintInfo;
  TScintEditHintShowEvent = procedure(Sender: TObject;
    var Info: TScintHintInfo) of object;
  TScintEditMarginClickEvent = procedure(Sender: TObject; MarginNumber: Integer;
    Line: Integer) of object;
  TScintEditUpdate = (suContent, suSelection, suVScroll, suHScroll, suText, suLineCount, suFolding);
  TScintEditUpdates = set of TScintEditUpdate;
  TScintEditUpdateUIEvent = procedure(Sender: TObject; Updated: TScintEditUpdates) of object;
  TScintFindOption = (sfoMatchCase, sfoWholeWord, sfoRegEx);
  TScintFindOptions = set of TScintFindOption;
  TScintFoldFlag = (sffLineBeforeExpanded, sffLineBeforeContracted,
    sffLineAfterExpanded, sffLineAfterContracted, sffLevelNumbers, sffLineState);
  TScintFoldFlags = set of TScintFoldFlag;
  TScintFontQuality = (sfqDefault, sfqNonAntialiased, sfqAntialiased, sfqLcdOptimized);
  TScintIndentationGuides = (sigNone, sigReal, sigLookForward, sigLookBoth);
  TScintKeyCode = type Word;
  TScintKeyDefinition = type Cardinal;
  TScintReplaceMode = (srmNormal, srmMinimal, srmRegEx);
  TScintStyleByteIndicatorNumber = 0..1; { Could be increased to 0..StyleNumberUnusedBits-1 }
  TScintStyleByteIndicatorNumbers = set of TScintStyleByteIndicatorNumber;
  TScintIndicatorNumber = INDICATOR_CONTAINER..INDICATOR_MAX;
  TScintIndicatorStyle = (sisPlain, sisSquiggle, sisTT, sisDiagonal, sisStrike, sisHidden,
    sisBox, sisRoundBox, sisStraightBox, sisDash, sisDots, sisSquiggleLow, sisDotBox,
    sisSquigglePixmap, sisCompositionThick, sisCompositionThin, sisFullBox, sisTextFore,
    sisPoint, sisPointCharacter, sisGradient, sisGradientCenter, sisPointTop);
  TScintLineEndings = (sleCRLF, sleCR, sleLF);
  TScintLineRange = record
    StartLine, EndLine: Integer;
  end;
  TScintLineState = type Integer;
  TScintMarginType = (smtSymbol, smtNumber, smtBack, smtFore, smtText, smtRightText,
    smtColor);
  TScintMarkerNumber = 0..31;
  TScintMarkerNumbers = set of TScintMarkerNumber;
  TScintMarkerSymbol = (smsCircle, smsRoundRect, smsArrow, smsSmallRect, smsShortArrow,
    smsEmpty, smsArrowDown, smsMinus, smsPlus, smsVLine, smsLCorner, smsTCorner, smsBoxPlus,
    smsBoxPlusConnected, smsBoxMinus, smsBoxMinusConnected, smsLCornerCurve,
    smsTCornerCurve, smsCirclePlus, smsCirclePlusConnected, smsCircleMinus,
    smsCircleMinusConnected, smsBackground, smsDotDotDot, smsArrows, smsPixmap,
    smsFullRect, smsLeftRect, smsAvailable, smsUnderline, smsRgbaImage, smsBookmark,
    smsVerticalBookmark, smsBar, smsBackFore);
  TScintRange = record
    StartPos, EndPos: Integer;
    constructor Create(const AStartPos, AEndPos: Integer);
    function Empty: Boolean;
    function Overlaps(const ARange: TScintRange): Boolean;
    function Within(const ARange: TScintRange): Boolean;
  end;
  TScintRangeList = class(TList<TScintRange>)
    function Count: Integer;
    function Overlaps(const ARange: TScintRange;
      var AOverlappingRange: TScintRange): Boolean;
  end;
  TScintCaretAndAnchor = record
    CaretPos, AnchorPos: Integer;
    constructor Create(const ACaretPos, AAnchorPos: Integer);
    function Range: TScintRange;
  end;
  TScintCaretAndAnchorList = class(TList<TScintCaretAndAnchor>)
    function Count: Integer;
  end;
  TScintRawCharSet = set of AnsiChar;
  TScintRawString = type RawByteString;
  TScintRawStringHelper = record helper for TScintRawString
    function IsBlank: Boolean;
    function SameText(const S2: TScintRawString): Boolean;
    function Trim: TScintRawString;
    function TrimLeft: TScintRawString;
  end;
  TScintRectangle = record
    Left, Top, Right, Bottom: Integer;
  end;
  TScintSelectionMode = (ssmStream, ssmRectangular, ssmLines, ssmThinRectangular);
  TScintStyleNumber = 0..StyleNumbers-1;
  TScintVirtualSpaceOption = (svsRectangularSelection, svsUserAccessible,
    svsNoWrapLineStart);
  TScintVirtualSpaceOptions = set of TScintVirtualSpaceOption;
  PScintRangeToFormat = ^TScintRangeToFormat;
  TScintRangeToFormat = record
    hdc, hdcTarget: UINT_PTR;
    rc, rcPage: TScintRectangle;
    chrg: TScintRange;
  end;

  TScintEditStrings = class;
  TScintCustomStyler = class;

  EScintEditError = class(Exception);

  TScintEdit = class(TWinControl)
  private
    FAcceptDroppedFiles: Boolean;
    FAutoCompleteFontName: String;
    FAutoCompleteFontSize: Integer;
    FAutoCompleteStyle: Integer;
    FChangeHistory: TScintChangeHistory;
    FCodePage: Word;
    FDirectPtr: Pointer;
    FDirectStatusFunction: SciFnDirectStatus;
    FEffectiveCodePage: Word;
    FEffectiveCodePageDBCS: Boolean;
    FFillSelectionToEdge: Boolean;
    FFoldLevelNumbersOrLineState: Boolean;
    FForceModified: Boolean;
    FIndentationGuides: TScintIndentationGuides;
    FLeadBytes: TScintRawCharSet;
    FLineNumbers: Boolean;
    FLines: TScintEditStrings;
    FOnAutoCompleteSelection: TScintEditAutoCompleteSelectionEvent;
    FOnCallTipArrowClick: TScintEditCallTipArrowClick;
    FOnChange: TScintEditChangeEvent;
    FOnCharAdded: TScintEditCharAddedEvent;
    FOnDropFiles: TScintEditDropFilesEvent;
    FOnHintShow: TScintEditHintShowEvent;
    FOnLineNumbersWidthChange: TNotifyEvent;
    FOnMarginClick: TScintEditMarginClickEvent;
    FOnMarginRightClick: TScintEditMarginClickEvent;
    FOnModifiedChange: TNotifyEvent;
    FOnPainted: TNotifyEvent;
    FOnUpdateUI: TScintEditUpdateUIEvent;
    FOnZoom: TNotifyEvent;
    FReportCaretPositionToStyler: Boolean;
    FStyler: TScintCustomStyler;
    FTabWidth: Integer;
    FUseStyleAttributes: Boolean;
    FUseTabCharacter: Boolean;
    FVirtualSpaceOptions: TScintVirtualSpaceOptions;
    FWordChars: AnsiString;
    FWordWrap: Boolean;
    procedure ApplyOptions;
    procedure ForwardMessage(const Message: TMessage);
    function GetAnchorPosition: Integer;
    function GetAutoCompleteActive: Boolean;
    function GetCallTipActive: Boolean;
    function GetCaretColumn: Integer;
    function GetCaretColumnExpandedForTabs: Integer;
    function GetCaretLine: Integer;
    function GetCaretLineText: String;
    function GetCaretPosition: Integer;
    function GetCaretStyle: TScintCaretStyle;
    function GetCaretVirtualSpace: Integer;
    function GetChangeNotifications: Boolean;
    function GetDocumentPointer: Pointer;
    function GetFontQuality: TScintFontQuality;
    function GetHorizontalScrollBar: Boolean;
    function GetIndicatorStyle(const IndicatorNumber: TScintIndicatorNumber): TScintIndicatorStyle;
    function GetInsertMode: Boolean;
    function GetLeftBlankMarginWidth: Integer;
    function GetLineEndings: TScintLineEndings;
    function GetLineEndingString: TScintRawString;
    function GetLineHeight: Integer;
    function GetLinesInWindow: Integer;
    function GetMainSelText: String;
    function GetMarginCount: Integer;
    function GetMarginType(const Margin: Integer): TScintMarginType;
    function GetMarginWidth(const Margin: Integer): Integer;
    function GetMarkerSymbol(const Marker: TScintMarkerNumber): TScintMarkerSymbol;
    function GetModified: Boolean;
    function GetRawCaretLineText: TScintRawString;
    function GetRawMainSelText: TScintRawString;
    function GetRawSelText: TScintRawString;
    function GetRawText: TScintRawString;
    function GetReadOnly: Boolean;
    class function GetReplaceTargetMessage(const ReplaceMode: TScintReplaceMode): Cardinal; static;
    function GetRightBlankMarginWidth: Integer;
    function GetScrollWidth: Integer;
    class function GetSearchFlags(const Options: TScintFindOptions): Integer; static;
    function GetSelection: TScintRange;
    function GetSelectionAnchorPosition(Selection: Integer): Integer;
    function GetSelectionAnchorVirtualSpace(Selection: Integer): Integer;
    function GetSelectionCaretPosition(Selection: Integer): Integer;
    function GetSelectionCaretVirtualSpace(Selection: Integer): Integer;
    function GetSelectionEndPosition(Selection: Integer): Integer;
    function GetSelectionCount: Integer;
    function GetSelectionMode: TScintSelectionMode;
    function GetSelectionStartPosition(Selection: Integer): Integer;
    function GetSelText: String;
    function GetTabMinimumWidth: Integer;
    function GetTopLine: Integer;
    function GetUndoSelectionHistory: Boolean;
    function GetVerticalScrollBar: Boolean;
    function GetXOffset: Integer;
    function GetZoom: Integer;
    procedure SetAcceptDroppedFiles(const Value: Boolean);
    procedure SetAutoCompleteFontName(const Value: String);
    procedure SetAutoCompleteFontSize(const Value: Integer);
    procedure SetAutomaticFold(const Value: TScintAutomaticFoldOptions);
    procedure SetCodePage(const Value: Word);
    procedure SetCaretColumn(const Value: Integer);
    procedure SetCaretLine(const Value: Integer);
    procedure SetCaretPosition(const Value: Integer);
    procedure SetCaretPositionWithSelectFromAnchor(const Value: Integer);
    procedure SetCaretStyle(const Value: TScintCaretStyle);
    procedure SetCaretVirtualSpace(const Value: Integer);
    procedure SetChangeHistory(const Value: TScintChangeHistory);
    procedure SetChangeHistoryDisplay(const Value: TScintChangeHistory);
    procedure SetChangeNotifications(const Value: Boolean);
    procedure SetDocumentPointer(const Value: Pointer);
    procedure SetFillSelectionToEdge(const Value: Boolean);
    procedure SetFoldFlags(const Value: TScintFoldFlags);
    procedure SetFontQuality(const Value: TScintFontQuality);
    procedure SetHorizontalScrollBar(const Value: Boolean);
    procedure SetIndentationGuides(const Value: TScintIndentationGuides);
    procedure SetIndicatorStyle(const IndicatorNumber: TScintIndicatorNumber;
      const Value: TScintIndicatorStyle);
    procedure SetLeftBlankMarginWidth(const Value: Integer);
    procedure SetLineNumbers(const Value: Boolean);
    procedure SetMainSelection(const Value: Integer);
    procedure SetMainSelText(const Value: String);
    procedure SetMarginType(const Margin: Integer; const Value: TScintMarginType);
    procedure SetMarginWidth(const Margin, Value: Integer);
    procedure SetMarkerSymbol(const Marker: TScintMarkerNumber; const Value: TScintMarkerSymbol);
    procedure SetRawMainSelText(const Value: TScintRawString);
    procedure SetRawSelText(const Value: TScintRawString);
    procedure SetRawText(const Value: TScintRawString);
    procedure SetReadOnly(const Value: Boolean);
    procedure SetRightBlankMarginWidth(const Value: Integer);
    procedure SetScrollWidth(const Value: Integer);
    procedure SetSelection(const Value: TScintRange);
    procedure SetSelectionAnchorPosition(Selection: Integer; const Value: Integer);
    procedure SetSelectionAnchorVirtualSpace(Selection: Integer;
      const Value: Integer);
    procedure SetSelectionCaretPosition(Selection: Integer; const Value: Integer);
    procedure SetSelectionCaretVirtualSpace(Selection: Integer;
      const Value: Integer);
    procedure SetSelectionMode(const Value: TScintSelectionMode);
    procedure SetSelText(const Value: String);
    procedure SetStyler(const Value: TScintCustomStyler);
    procedure SetTabMinimumWidth(const Value: Integer);
    procedure SetTabWidth(const Value: Integer);
    procedure SetTopLine(const Value: Integer);
    procedure SetUndoSelectionHistory(const Value: Boolean);
    procedure SetUseStyleAttributes(const Value: Boolean);
    procedure SetUseTabCharacter(const Value: Boolean);
    procedure SetVerticalScrollBar(const Value: Boolean);
    procedure SetVirtualSpaceOptions(const Value: TScintVirtualSpaceOptions);
    procedure SetWordWrap(const Value: Boolean);
    procedure SetXOffset(const Value: Integer);
    procedure SetZoom(const Value: Integer);
    procedure UpdateCodePage;
    procedure UpdateLineNumbersWidth;
    procedure CMColorChanged(var Message: TMessage); message CM_COLORCHANGED;
    procedure CMFontChanged(var Message: TMessage); message CM_FONTCHANGED;
    procedure CMHintShow(var Message: TCMHintShow); message CM_HINTSHOW;
    procedure CMSysColorChange(var Message: TMessage); message CM_SYSCOLORCHANGE;
    procedure CNNotify(var Message: TWMNotify); message CN_NOTIFY;
    procedure WMDestroy(var Message: TWMDestroy); message WM_DESTROY;
    procedure WMDropFiles(var Message: TWMDropFiles); message WM_DROPFILES;
    procedure WMEraseBkgnd(var Message: TMessage); message WM_ERASEBKGND;
    procedure WMGetDlgCode(var Message: TWMGetDlgCode); message WM_GETDLGCODE;
    procedure WMMouseWheel(var Message: TMessage); message WM_MOUSEWHEEL;
  protected
    procedure Change(const AInserting: Boolean; const AStartPos, ALength,
      ALinesDelta: Integer); virtual;
    procedure ChangeScale(M, D: Integer; isDpiChange: Boolean); override;
    procedure CheckPosRange(const StartPos, EndPos: Integer);
    procedure CreateParams(var Params: TCreateParams); override;
    procedure CreateWnd; override;
    class function GetErrorException(const S: String): EScintEditError; static;
    class procedure Error(const S: String); static;
    class procedure ErrorFmt(const S: String; const Args: array of const); static;
    function GetMainSelection: Integer;
    function GetTarget: TScintRange;
    procedure InitRawString(var S: TScintRawString; const Len: Integer);
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
    procedure Notify(const N: TSCNotification); virtual;
    procedure Resize; override;
    procedure SetTarget(const StartPos, EndPos: Integer);
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure AddMarker(const Line: Integer; const Marker: TScintMarkerNumber);
    procedure AddSelection(const CaretPos, AnchorPos: Integer);
    function AllSelectionsEmpty: Boolean;
    procedure AssignCmdKey(const Key: AnsiChar; const Shift: TShiftState;
      const Command: TScintCommand); overload;
    procedure AssignCmdKey(const KeyCode: TScintKeyCode; const Shift: TShiftState;
      const Command: TScintCommand); overload;
    procedure BeginUndoAction;
    procedure BraceMatch;
    function Call(Msg: Cardinal; WParam: NativeInt; LParam: LPARAM): Integer; overload;
    function Call(Msg: Cardinal; WParam: WPARAM; LParam: LPARAM): Integer; overload;
    function Call(Msg: Cardinal; WParam: NativeInt; LParam: LPARAM; out WarnStatus: Integer): Integer; overload;
    function Call(Msg: Cardinal; WParam: WPARAM; LParam: LPARAM; out WarnStatus: Integer): Integer; overload;
    function Call(Msg: Cardinal; WParam: NativeInt; const LParamStr: TScintRawString): Integer; overload;
    function Call(Msg: Cardinal; WParam: WPARAM; const LParamStr: TScintRawString): Integer; overload;
    function Call(Msg: Cardinal; WParam: NativeInt; const LParamStr: TScintRawString; out WarnStatus: Integer): Integer; overload;
    function Call(Msg: Cardinal; WParam: WPARAM; const LParamStr: TScintRawString; out WarnStatus: Integer): Integer; overload;
    procedure CancelAutoComplete;
    procedure CancelAutoCompleteAndCallTip;
    procedure CancelCallTip;
    function CanPaste: Boolean;
    function CanRedo: Boolean;
    function CanUndo: Boolean;
    procedure ChooseCaretX;
    procedure ClearAll;
    procedure ClearCmdKey(const Key: AnsiChar; const Shift: TShiftState); overload;
    procedure ClearCmdKey(const KeyCode: TScintKeyCode; const Shift: TShiftState); overload;
    procedure ClearIndicators(const IndicatorNumber: TScintIndicatorNumber);
    procedure ClearSelection;
    procedure ClearUndo(const ClearChangeHistory: Boolean = True);
    function ConvertRawStringToString(const S: TScintRawString): String;
    function ConvertPCharToRawString(const Text: PChar;
      const TextLen: Integer): TScintRawString;
    function ConvertStringToRawString(const S: String): TScintRawString;
    procedure CopyToClipboard;
    procedure CutToClipboard;
    procedure DeleteAllMarkersOnLine(const Line: Integer);
    procedure DeleteMarker(const Line: Integer; const Marker: TScintMarkerNumber);
    procedure DPIChanged(const Message: TMessage);
    procedure EndUndoAction;
    procedure EnsureLineVisible(const Line: Integer);
    procedure EnsurePositionInViewVertically(const Pos: Integer);
    function FindRawText(const StartPos, EndPos: Integer; const S: TScintRawString;
      const Options: TScintFindOptions; out MatchRange: TScintRange): Boolean;
    function FindText(const StartPos, EndPos: Integer; const S: String;
      const Options: TScintFindOptions; out MatchRange: TScintRange): Boolean;
    procedure FoldLine(const Line: Integer; const Fold: Boolean);
    function FormatRange(const Draw: Boolean;
      const RangeToFormat: PScintRangeToFormat): Integer;
    procedure ForceModifiedState;
    function GetByteAtPosition(const Pos: Integer): AnsiChar;
    function GetCharacterCount(const StartPos, EndPos: Integer): Integer;
    function GetCodeUnitCount(const StartPos, EndPos: Integer): Integer;
    function GetColumnFromPosition(const Pos: Integer): Integer;
    function GetDefaultWordChars: AnsiString;
    function GetDocLineFromVisibleLine(const VisibleLine: Integer): Integer;
    function GetIndicatorAtPosition(const IndicatorNumber: TScintIndicatorNumber;
      const Pos: Integer): Boolean;
    function GetLineEndPosition(const Line: Integer): Integer;
    function GetLineFromPosition(const Pos: Integer): Integer;
    function GetLineIndentation(const Line: Integer): Integer;
    function GetLineIndentPosition(const Line: Integer): Integer;
    function GetMarkers(const Line: Integer): TScintMarkerNumbers;
    function GetNextContractedFoldHeader(const StartLine: Integer): Integer;
    function GetPointFromPosition(const Pos: Integer): TPoint;
    function GetPositionAfter(const Pos: Integer): Integer;
    function GetPositionBefore(const Pos: Integer): Integer;
    function GetPositionFromLine(const Line: Integer): Integer;
    function GetPositionFromLineColumn(const Line, Column: Integer): Integer;
    function GetPositionFromLineExpandedColumn(const Line, ExpandedColumn: Integer): Integer;
    function GetPositionFromPoint(const P: TPoint;
      const CharPosition, CloseOnly: Boolean): Integer;
    function GetPositionOfMatchingBrace(const Pos: Integer): Integer;
    function GetPositionRelative(const Pos, CharacterCount: Integer): Integer;
    function GetPositionRelativeCodeUnits(const Pos, CodeUnitCount: Integer): Integer;
    function GetRawTextLength: Integer;
    function GetRawTextRange(const StartPos, EndPos: Integer): TScintRawString;
    function GetSelectionLineRanges: TArray<TScintLineRange>; overload;
    function GetSelectionLineRanges(
      out AIndividualLineRanges: TArray<TScintLineRange>): TArray<TScintLineRange>; overload;
    procedure GetSelections(const RangeList: TScintRangeList); overload;
    procedure GetSelections(const CaretAndAnchorList: TScintCaretAndAnchorList); overload;
    procedure GetSelections(const CaretAndAnchorList, VirtualSpacesList: TScintCaretAndAnchorList); overload;
    function GetStyleAtPosition(const Pos: Integer): TScintStyleNumber;
    function GetTextRange(const StartPos, EndPos: Integer): String;
    function GetTextWidth(const StyleNumber: Integer; const S: TScintRawString): Integer;
    function GetVisibleLineFromDocLine(const DocLine: Integer): Integer;
    function GetWordEndPosition(const Pos: Integer; const OnlyWordChars: Boolean): Integer;
    function GetWordStartPosition(const Pos: Integer; const OnlyWordChars: Boolean): Integer;
    procedure HideLines(const StartLine, EndLine: Integer);
    function IsPositionInViewVertically(const Pos: Integer; const ExtraViewHeight: Integer = 0): Boolean;
    class function KeyCodeAndShiftToKeyDefinition(const KeyCode: TScintKeyCode;
      Shift: TShiftState): TScintKeyDefinition; static;
    function MainSelTextEquals(const S: String;
      const Options: TScintFindOptions): Boolean;
    class function KeyToKeyCode(const Key: AnsiChar): TScintKeyCode; static;
    procedure PasteFromClipboard;
    function RawMainSelTextEquals(const S: TScintRawString;
      const Options: TScintFindOptions): Boolean;
    procedure Redo;
    procedure RemoveAdditionalSelections;
    procedure RemoveSelection(const Selection: Integer);
    procedure ReplaceMainSelText(const S: String;
      const ReplaceMode: TScintReplaceMode = srmNormal);
    procedure ReplaceRawMainSelText(const S: TScintRawString;
      const ReplaceMode: TScintReplaceMode = srmNormal);
    function ReplaceRawTextRange(const StartPos, EndPos: Integer;
      const S: TScintRawString; const ReplaceMode: TScintReplaceMode = srmNormal): TScintRange;
    function ReplaceTextRange(const StartPos, EndPos: Integer; const S: String;
      const ReplaceMode: TScintReplaceMode = srmNormal): TScintRange;
    procedure RestyleLine(const Line: Integer);
    procedure ScrollCaretIntoView;
    procedure SelectAll;
    procedure SelectAllOccurrences(const Options: TScintFindOptions);
    procedure SelectAndEnsureInView(const Range: TScintRange);
    procedure SelectNextOccurrence(const Options: TScintFindOptions);
    function SelEmpty: Boolean;
    function SelNotEmpty(out Sel: TScintRange): Boolean;
    procedure SetAutoCompleteFillupChars(const FillupChars: AnsiString);
    procedure SetAutoCompleteOrder(const Order: TScintAutoCompleteOrder);
    procedure SetAutoCompleteSeparators(const Separator, TypeSeparator: AnsiChar);
    procedure SetAutoCompleteSelectedItem(const S: TScintRawString);
    procedure SetAutoCompleteStopChars(const StopChars: AnsiString);
    procedure SetBraceBadHighlighting(const Pos: Integer);
    procedure SetBraceHighlighting(const Pos1, Pos2: Integer);
    procedure SetCursorID(const CursorID: Integer);
    procedure SetCallTipHighlight(HighlightStart, HighlightEnd: Integer);
    procedure SetDefaultWordChars;
    procedure SetEmptySelection;
    procedure SetEmptySelections;
    procedure SetIndicators(const StartPos, EndPos: Integer;
      const IndicatorNumber: TScintIndicatorNumber; const Value: Boolean);
    procedure SetLineIndentation(const Line, Indentation: Integer);
    procedure SetSavePoint;
    procedure SetSingleSelection(const CaretPos, AnchorPos: Integer);
    procedure SettingChange(const Message: TMessage);
    procedure SetWordChars(const S: AnsiString);
    procedure ShowAutoComplete(const CharsEntered: Integer; const WordList: AnsiString);
    procedure ShowCallTip(const Pos: Integer; const Definition: AnsiString);
    procedure ShowLines(const StartLine, EndLine: Integer);
    procedure StyleNeeded(const EndPos: Integer);
    procedure SysColorChange(const Message: TMessage);
    function TestRegularExpression(const S: String): Boolean;
    function TestRawRegularExpression(const S: TScintRawString): Boolean;
    procedure Undo;
    procedure UpdateScrollBars;
    procedure UpdateStyleAttributes;
    function WordAtCaret: String;
    function WordAtCaretRange: TScintRange;
    procedure ZoomIn;
    procedure ZoomOut;
    property AnchorPosition: Integer read GetAnchorPosition;
    property AutoCompleteActive: Boolean read GetAutoCompleteActive;
    property AutomaticFold: TScintAutomaticFoldOptions write SetAutomaticFold;
    property CallTipActive: Boolean read GetCallTipActive;
    property CaretColumn: Integer read GetCaretColumn write SetCaretColumn;
    property CaretColumnExpandedForTabs: Integer read GetCaretColumnExpandedForTabs;
    property CaretLine: Integer read GetCaretLine write SetCaretLine;
    property CaretLineText: String read GetCaretLineText;
    property CaretPosition: Integer read GetCaretPosition write SetCaretPosition;
    property CaretPositionWithSelectFromAnchor: Integer write SetCaretPositionWithSelectFromAnchor;
    property CaretStyle: TScintCaretStyle read GetCaretStyle write SetCaretStyle;
    property CaretVirtualSpace: Integer read GetCaretVirtualSpace write SetCaretVirtualSpace;
    property ChangeHistoryDisplay: TScintChangeHistory write SetChangeHistoryDisplay;
    property ChangeNotifications: Boolean read GetChangeNotifications write SetChangeNotifications;
    property DocumentPointer: Pointer read GetDocumentPointer write SetDocumentPointer;
    property EffectiveCodePage: Word read FEffectiveCodePage;
    property FoldFlags: TScintFoldFlags write SetFoldFlags;
    property FontQuality: TScintFontQuality read GetFontQuality write SetFontQuality;
    property HorizontalScrollBar: Boolean read GetHorizontalScrollBar write SetHorizontalScrollBar;
    property IndicatorStyle[const IndicatorNumber: TScintIndicatorNumber]: TScintIndicatorStyle
      read GetIndicatorStyle write SetIndicatorStyle;
    property InsertMode: Boolean read GetInsertMode;
    property LeftBlankMarginWidth: Integer read GetLeftBlankMarginWidth write SetLeftBlankMarginWidth;
    property LineEndings: TScintLineEndings read GetLineEndings;
    property LineEndingString: TScintRawString read GetLineEndingString;
    property LineHeight: Integer read GetLineHeight;
    property Lines: TScintEditStrings read FLines;
    property LinesInWindow: Integer read GetLinesInWindow;
    property MainSelection: Integer read GetMainSelection write SetMainSelection;
    property MainSelText: String read GetMainSelText write SetMainSelText;
    property MarginCount: Integer read GetMarginCount;
    property MarginType[const Margin: Integer]: TScintMarginType read GetMarginType write SetMarginType;
    property MarginWidth[const Margin: Integer]: Integer read GetMarginWidth write SetMarginWidth;
    property MarkerSymbol[const Marker: TScintMarkerNumber]: TScintMarkerSymbol read GetMarkerSymbol
      write SetMarkerSymbol;
    property Modified: Boolean read GetModified;
    property RawCaretLineText: TScintRawString read GetRawCaretLineText;
    property RawMainSelText: TScintRawString read GetRawMainSelText write SetRawMainSelText;
    property RawSelText: TScintRawString read GetRawSelText write SetRawSelText;
    property RawText: TScintRawString read GetRawText write SetRawText;
    property RawTextLength: Integer read GetRawTextLength;
    property ReadOnly: Boolean read GetReadOnly write SetReadOnly;
    property RightBlankMarginWidth: Integer read GetRightBlankMarginWidth write SetRightBlankMarginWidth;
    property ScrollWidth: Integer read GetScrollWidth write SetScrollWidth;
    property Selection: TScintRange read GetSelection write SetSelection;
    property SelectionAnchorPosition[Selection: Integer]: Integer read GetSelectionAnchorPosition write SetSelectionAnchorPosition;
    property SelectionAnchorVirtualSpace[Selection: Integer]: Integer read GetSelectionAnchorVirtualSpace write SetSelectionAnchorVirtualSpace;
    property SelectionCaretPosition[Selection: Integer]: Integer read GetSelectionCaretPosition write SetSelectionCaretPosition;
    property SelectionCaretVirtualSpace[Selection: Integer]: Integer read GetSelectionCaretVirtualSpace write SetSelectionCaretVirtualSpace;
    property SelectionCount: Integer read GetSelectionCount;
    property SelectionEndPosition[Selection: Integer]: Integer read GetSelectionEndPosition;
    property SelectionMode: TScintSelectionMode read GetSelectionMode write SetSelectionMode;
    property SelectionStartPosition[Selection: Integer]: Integer read GetSelectionStartPosition;
    property SelText: String read GetSelText write SetSelText;
    property Styler: TScintCustomStyler read FStyler write SetStyler;
    property TabMinimumWidth: Integer read GetTabMinimumWidth write SetTabMinimumWidth;
    property Target: TScintRange read GetTarget;
    property TopLine: Integer read GetTopLine write SetTopLine;
    property UndoSelectionHistory: Boolean read GetUndoSelectionHistory write SetUndoSelectionHistory;
    property VerticalScrollBar: Boolean read GetVerticalScrollBar write SetVerticalScrollBar;
    property WordChars: AnsiString read FWordChars;
    property XOffset: Integer read GetXOffset write SetXOffset;
  published
    property AcceptDroppedFiles: Boolean read FAcceptDroppedFiles write SetAcceptDroppedFiles
      default False;
    property AutoCompleteFontName: String read FAutoCompleteFontName
      write SetAutoCompleteFontName;
    property AutoCompleteFontSize: Integer read FAutoCompleteFontSize
      write SetAutoCompleteFontSize default 0;
    property ChangeHistory: TScintChangeHistory read FChangeHistory write SetChangeHistory default schDisabled;
    property CodePage: Word read FCodePage write SetCodePage default CP_UTF8;
    property Color;
    property FillSelectionToEdge: Boolean read FFillSelectionToEdge write SetFillSelectionToEdge
      default False;
    property Font;
    property IndentationGuides: TScintIndentationGuides read FIndentationGuides
      write SetIndentationGuides default sigNone;
    property LineNumbers: Boolean read FLineNumbers write SetLineNumbers default False;
    property ParentFont;
    property PopupMenu;
    property ReportCaretPositionToStyler: Boolean read FReportCaretPositionToStyler
      write FReportCaretPositionToStyler;
    property TabStop default True;
    property TabWidth: Integer read FTabWidth write SetTabWidth default 8;
    property UseStyleAttributes: Boolean read FUseStyleAttributes write SetUseStyleAttributes
      default True;
    property UseTabCharacter: Boolean read FUseTabCharacter write SetUseTabCharacter
      default True;
    property VirtualSpaceOptions: TScintVirtualSpaceOptions read FVirtualSpaceOptions
      write SetVirtualSpaceOptions default [];
    property WordWrap: Boolean read FWordWrap write SetWordWrap default False;
    property Zoom: Integer read GetZoom write SetZoom default 0;
    property OnAutoCompleteSelection: TScintEditAutoCompleteSelectionEvent read FOnAutoCompleteSelection write FOnAutoCompleteSelection;
    property OnCallTipArrowClick: TScintEditCallTipArrowClick read FOnCallTipArrowClick write FOnCallTipArrowClick;
    property OnChange: TScintEditChangeEvent read FOnChange write FOnChange;
    property OnCharAdded: TScintEditCharAddedEvent read FOnCharAdded write FOnCharAdded;
    property OnDropFiles: TScintEditDropFilesEvent read FOnDropFiles write FOnDropFiles;
    property OnHintShow: TScintEditHintShowEvent read FOnHintShow write FOnHintShow;
    property OnKeyDown;
    property OnKeyPress;
    property OnKeyUp;
    property OnLineNumbersWidthChange: TNotifyEvent read FOnLineNumbersWidthChange write FOnLineNumbersWidthChange;
    property OnMarginClick: TScintEditMarginClickEvent read FOnMarginClick write FOnMarginClick;
    property OnMarginRightClick: TScintEditMarginClickEvent read FOnMarginRightClick write FOnMarginRightClick;
    property OnModifiedChange: TNotifyEvent read FOnModifiedChange write FOnModifiedChange;
    property OnMouseDown;
    property OnMouseMove;
    property OnMouseUp;
    property OnPainted: TNotifyEvent read FOnPainted write FOnPainted;
    property OnResize;
    property OnUpdateUI: TScintEditUpdateUIEvent read FOnUpdateUI write FOnUpdateUI;
    property OnZoom: TNotifyEvent read FOnZoom write FOnZoom;
  end;

  TScintEditStrings = class(TStrings)
  private
    FEdit: TScintEdit;
    function GetLineEndingLength(const Index: Integer): Integer;
    function GetRawLine(Index: Integer): TScintRawString;
    function GetRawLineWithEnding(Index: Integer): TScintRawString;
    function GetRawLineLength(Index: Integer): Integer;
    function GetRawLineLengthWithEnding(Index: Integer): Integer;
    function GetState(Index: Integer): TScintLineState;
    procedure PutRawLine(Index: Integer; const S: TScintRawString);
  protected
    procedure CheckIndexRange(const Index: Integer);
    procedure CheckIndexRangePlusOne(const Index: Integer);
    function Get(Index: Integer): String; override;
    function GetCount: Integer; override;
    function GetTextStr: String; override;
    procedure Put(Index: Integer; const S: String); override;
    procedure SetTextStr(const Value: String); override;
  public
    procedure Clear; override;
    procedure Delete(Index: Integer); override;
    procedure Insert(Index: Integer; const S: String); override;
    procedure InsertRawLine(Index: Integer; const S: TScintRawString);
    procedure SetText(Text: PChar); override;
    property RawLineLengths[Index: Integer]: Integer read GetRawLineLength;
    property RawLineLengthsWithEnding[Index: Integer]: Integer read GetRawLineLengthWithEnding;
    property RawLines[Index: Integer]: TScintRawString read GetRawLine write PutRawLine;
    property RawLinesWithEnding[Index: Integer]: TScintRawString read GetRawLineWithEnding;
    property State[Index: Integer]: TScintLineState read GetState;
  end;

  TScintStyleAttributes = record
    FontName: String;
    FontSize: Integer;
    FontStyle: TFontStyles;
    FontCharset: TFontCharset;
    ForeColor: TColor;
    BackColor: TColor;
  end;

  TScintCustomStyler = class(TComponent)
  private
    FCaretIndex: Integer;
    FCurIndex: Integer;
    FFirstLine: Integer;
    FLineState: TScintLineState;
    FStyleStartIndex: Integer;
    FStyleStr: AnsiString;
    FText: TScintRawString;
    FTextLen: Integer;
    function GetCurChar: AnsiChar;
    function GetEndOfLine: Boolean;
  protected
    procedure ApplyStyleByteIndicators(const Indicators: TScintStyleByteIndicatorNumbers;
      StartIndex, EndIndex: Integer);
    procedure ApplyStyle(const Style: TScintStyleNumber;
      StartIndex, EndIndex: Integer);
    procedure CommitStyle(const Style: TScintStyleNumber);
    function ConsumeAllRemaining: Boolean;
    function ConsumeChar(const C: AnsiChar): Boolean;
    function ConsumeCharIn(const Chars: TScintRawCharSet): Boolean;
    function ConsumeChars(const Chars: TScintRawCharSet): Boolean;
    function ConsumeCharsNot(const Chars: TScintRawCharSet): Boolean;
    function ConsumeString(const Chars: TScintRawCharSet): TScintRawString;
    function CurCharIn(const Chars: TScintRawCharSet): Boolean;
    function CurCharIs(const C: AnsiChar): Boolean;
    procedure GetFoldLevel(const LineState, PreviousLineState: TScintLineState;
      var Level: Integer; var EnableHeaderOnPrevious: Boolean); virtual; abstract;
    procedure GetStyleAttributes(const Style: Integer;
      var Attributes: TScintStyleAttributes); virtual; abstract;
    function LineTextSpans(const S: TScintRawString): Boolean; virtual;
    function NextCharIs(const C: AnsiChar): Boolean;
    function PreviousCharIn(const Chars: TScintRawCharSet): Boolean;
    procedure ResetCurIndexTo(Index: Integer);
    procedure ReplaceText(StartIndex, EndIndex: Integer; const C: AnsiChar);
    procedure StyleNeeded; virtual; abstract;
    property CaretIndex: Integer read FCaretIndex;
    property CurChar: AnsiChar read GetCurChar;
    property CurIndex: Integer read FCurIndex;
    property EndOfLine: Boolean read GetEndOfLine;
    property FirstLine: Integer read FFirstLine;
    property LineState: TScintLineState read FLineState write FLineState;
    property StyleStartIndex: Integer read FStyleStartIndex;
    property Text: TScintRawString read FText;
    property TextLength: Integer read FTextLen;
  end;

  TScintPixmap = class
  private
    type
      TPixmap = array of AnsiString;
    class var
      ColorCodes: String;
    var
      FPixmap: TPixmap;
    class constructor Create;
    function GetPixmap: Pointer;
  public
    procedure InitializeFromBitmap(const ABitmap: TBitmap; const TransparentColor: TColorRef);
    property Pixmap: Pointer read GetPixmap;
  end;

implementation

uses
  ShellAPI, RTLConsts, Generics.Defaults, Math, UITypes, GraphUtil, ScintInt.InnoSetup;

{ TScintEdit }

constructor TScintEdit.Create(AOwner: TComponent);
begin
  inherited;
  FCodePage := CP_UTF8;
  FLines := TScintEditStrings.Create;
  FLines.FEdit := Self;
  FTabWidth := 8;
  FUseStyleAttributes := True;
  FUseTabCharacter := True;
  SetBounds(0, 0, 257, 193);
  ParentColor := False;
  TabStop := True;
end;

destructor TScintEdit.Destroy;
begin
  SetStyler(nil);
  FLines.Free;
  FLines := nil;
  inherited;
end;

procedure TScintEdit.AddMarker(const Line: Integer;
  const Marker: TScintMarkerNumber);
begin
  FLines.CheckIndexRange(Line);
  Call(SCI_MARKERADD, Line, Marker);
end;

procedure TScintEdit.AddSelection(const CaretPos, AnchorPos: Integer);
{ Adds a new selection as the main selection retaining all other selections as
  additional selections without scrolling the caret into view. The first
  selection should be added with SetSingleSelection. }
begin
  Call(SCI_ADDSELECTION, CaretPos, AnchorPos);
end;

function TScintEdit.AllSelectionsEmpty: Boolean;
begin
  Result := Call(SCI_GETSELECTIONEMPTY, 0, 0) <> 0;
end;

procedure TScintEdit.ApplyOptions;
const
  IndentationGuides: array [TScintIndentationGuides] of Integer = (SC_IV_NONE, SC_IV_REAL,
    SC_IV_LOOKFORWARD, SC_IV_LOOKBOTH);
var
  Flags: Integer;
begin
  if not HandleAllocated then
    Exit;
  Call(SCI_SETSELEOLFILLED, Ord(FFillSelectionToEdge), 0);
  Call(SCI_SETTABWIDTH, FTabWidth, 0);
  Call(SCI_SETUSETABS, Ord(FUseTabCharacter), 0);
  Flags := 0;
  if svsRectangularSelection in VirtualSpaceOptions then
    Flags := Flags or SCVS_RECTANGULARSELECTION;
  if svsUserAccessible in VirtualSpaceOptions then
    Flags := Flags or SCVS_USERACCESSIBLE;
  if svsNoWrapLineStart in VirtualSpaceOptions then
    Flags := Flags or SCVS_NOWRAPLINESTART;
  Call(SCI_SETVIRTUALSPACEOPTIONS, Flags, 0);
  Call(SCI_SETWRAPMODE, Ord(FWordWrap), 0);
  Call(SCI_SETINDENTATIONGUIDES, IndentationGuides[FIndentationGuides], 0);
  { If FChangeHistory is not schDisabled then next call to ClearUndo will enable
    change history and else we should disable it now }
  if FChangeHistory = schDisabled then
    Call(SCI_SETCHANGEHISTORY, SC_CHANGE_HISTORY_DISABLED, 0);
end;

procedure TScintEdit.AssignCmdKey(const Key: AnsiChar; const Shift: TShiftState;
  const Command: TScintCommand);
begin
  AssignCmdKey(KeyToKeyCode(Key), Shift, Command);
end;

procedure TScintEdit.AssignCmdKey(const KeyCode: TScintKeyCode;
  const Shift: TShiftState; const Command: TScintCommand);
begin
  Call(SCI_ASSIGNCMDKEY, KeyCodeAndShiftToKeyDefinition(KeyCode, Shift), Command);
end;

procedure TScintEdit.BeginUndoAction;
begin
  Call(SCI_BEGINUNDOACTION, 0, 0);
end;

procedure TScintEdit.BraceMatch;
begin
  var Selections: TScintCaretAndAnchorList := nil;
  var VirtualSpaces: TScintCaretAndAnchorList := nil;
  try
    Selections := TScintCaretAndAnchorList.Create;
    VirtualSpaces := TScintCaretAndAnchorList.Create;
    GetSelections(Selections, VirtualSpaces);
    const MainSel = MainSelection;
    for var I := 0 to Selections.Count-1 do begin
      if VirtualSpaces[I].CaretPos = 0 then begin
        var Pos := Selections[I].CaretPos;
        var MatchPos := GetPositionOfMatchingBrace(Pos);
        if MatchPos = -1 then begin
          Pos := GetPositionBefore(Pos);
          MatchPos := GetPositionOfMatchingBrace(Pos)
        end;
        if MatchPos <> -1 then begin
          SelectionCaretPosition[I] := MatchPos;
          SelectionAnchorPosition[I] := MatchPos;
          if I = MainSel then
            ScrollCaretIntoView;
        end;
      end;
    end;
  finally
    VirtualSpaces.Free;
    Selections.Free;
  end;
end;

function TScintEdit.Call(Msg: Cardinal; WParam: NativeInt; LParam: LPARAM): Integer;
begin
  var Dummy: Integer;
  Result := Call(Msg, NativeUInt(WParam), LParam, Dummy);
end;

function TScintEdit.Call(Msg: Cardinal; WParam: WPARAM; LParam: LPARAM): Integer;
begin
  var Dummy: Integer;
  Result := Call(Msg, WParam, LParam, Dummy);
end;

function TScintEdit.Call(Msg: Cardinal; WParam: NativeInt; LParam: LPARAM;
  out WarnStatus: Integer): Integer;
begin
  Result := Call(Msg, NativeUInt(WParam), LParam, WarnStatus);
end;

function TScintEdit.Call(Msg: Cardinal; WParam: WPARAM; LParam: LPARAM;
  out WarnStatus: Integer): Integer;

  {$IFDEF DEBUG}
  function MsgReturnsPointer: Boolean;
  begin
    Result :=
      (Msg = SCI_GETDIRECTFUNCTION) or (Msg = SCI_GETDIRECTSTATUSFUNCTION) or (Msg = SCI_GETDIRECTPOINTER) or
      (Msg = SCI_GETCHARACTERPOINTER) or (Msg = SCI_GETRANGEPOINTER) or (Msg = SCI_GETDOCPOINTER) or
      (Msg = SCI_CREATEDOCUMENT) or (Msg = SCI_CREATELOADER) or (Msg = SCI_PRIVATELEXERCALL);
  end;
  {$ENDIF}

begin
  HandleNeeded;
  if FDirectPtr = nil then
    Error('Call: FDirectPtr is nil');
  if not Assigned(FDirectStatusFunction) then
    Error('Call: FDirectStatusFunction is nil');
  {$IFDEF DEBUG}
  if MsgReturnsPointer then
    Error('Call: Use SendMessage');
  {$ENDIF}
  var ErrorStatus: Integer;
  Result := Integer(FDirectStatusFunction(FDirectPtr, Msg, WParam, LParam, ErrorStatus));

  if ErrorStatus <> 0 then begin
    var Dummy: Integer;
    FDirectStatusFunction(FDirectPtr, SCI_SETSTATUS, 0, 0, Dummy);
    if ErrorStatus < SC_STATUS_WARN_START then
      ErrorFmt('Error status %d returned after Call(%u, %d, %d) = %d',
        [ErrorStatus, Msg, WParam, LParam, Result]);
  end;

  WarnStatus := ErrorStatus;
end;

function TScintEdit.Call(Msg: Cardinal; WParam: NativeInt;
  const LParamStr: TScintRawString): Integer;
begin
  var Dummy: Integer;
  Result := Call(Msg, NativeUInt(WParam), LParamStr, Dummy);
end;

function TScintEdit.Call(Msg: Cardinal; WParam: WPARAM;
  const LParamStr: TScintRawString): Integer;
begin
  var Dummy: Integer;
  Result := Call(Msg, WParam, LParamStr, Dummy);
end;

function TScintEdit.Call(Msg: Cardinal; WParam: NativeInt;
  const LParamStr: TScintRawString; out WarnStatus: Integer): Integer;
begin
  Result := Call(Msg, NativeUInt(WParam), LPARAM(PAnsiChar(LParamStr)), WarnStatus);
end;

function TScintEdit.Call(Msg: Cardinal; WParam: WPARAM;
  const LParamStr: TScintRawString; out WarnStatus: Integer): Integer;
begin
  Result := Call(Msg, WParam, LPARAM(PAnsiChar(LParamStr)), WarnStatus);
end;

procedure TScintEdit.CancelAutoComplete;
begin
  Call(SCI_AUTOCCANCEL, 0, 0);
end;

procedure TScintEdit.CancelAutoCompleteAndCallTip;
begin
  CancelAutoComplete;
  CancelCallTip;
end;

procedure TScintEdit.CancelCallTip;
begin
  Call(SCI_CALLTIPCANCEL, 0, 0);
end;

function TScintEdit.CanPaste: Boolean;
begin
  Result := Call(SCI_CANPASTE, 0, 0) <> 0;
end;

function TScintEdit.CanRedo: Boolean;
begin
  Result := Call(SCI_CANREDO, 0, 0) <> 0;
end;

function TScintEdit.CanUndo: Boolean;
begin
  Result := Call(SCI_CANUNDO, 0, 0) <> 0;
end;

procedure TScintEdit.Change(const AInserting: Boolean;
  const AStartPos, ALength, ALinesDelta: Integer);
var
  Info: TScintEditChangeInfo;
begin
  inherited Changed;
  if Assigned(FOnChange) then begin
    Info.Inserting := AInserting;
    Info.StartPos := AStartPos;
    Info.Length := ALength;
    Info.LinesDelta := ALinesDelta;
    FOnChange(Self, Info);
  end;
end;

procedure TScintEdit.ChangeScale(M, D: Integer; isDpiChange: Boolean);
begin
  const FontSize = Font.Size;
  inherited;
  { The VCL scales the font's height, which can round its size, for example from
    10 to 11. Scintilla uses the size and scales it itself, so keep the size. }
  if isDpiChange and not ParentFont then
    Font.Size := FontSize;
end;

procedure TScintEdit.CheckPosRange(const StartPos, EndPos: Integer);
begin
  if (StartPos < 0) or (StartPos > EndPos) or (EndPos > GetRawTextLength) then
    ErrorFmt('CheckPosRange: Invalid range (%d, %d)', [StartPos, EndPos]);
end;

procedure TScintEdit.ChooseCaretX;
begin
  Call(SCI_CHOOSECARETX, 0, 0);
end;

procedure TScintEdit.ClearAll;
begin
  Call(SCI_CLEARALL, 0, 0);
  ChooseCaretX;
end;

procedure TScintEdit.ClearCmdKey(const Key: AnsiChar; const Shift: TShiftState);
begin
  ClearCmdKey(KeyToKeyCode(Key), Shift);
end;

procedure TScintEdit.ClearCmdKey(const KeyCode: TScintKeyCode; const Shift: TShiftState);
begin
  Call(SCI_CLEARCMDKEY, KeyCodeAndShiftToKeyDefinition(KeyCode, Shift), 0);
end;

procedure TScintEdit.ClearIndicators(
  const IndicatorNumber: TScintIndicatorNumber);
begin
  Call(SCI_SETINDICATORCURRENT, IndicatorNumber, 0);
  Call(SCI_INDICATORCLEARRANGE, 0, RawTextLength);
end;

procedure TScintEdit.ClearSelection;
begin
  Call(SCI_CLEAR, 0, 0);
end;

procedure TScintEdit.ClearUndo(const ClearChangeHistory: Boolean);
begin
  { SCI_EMPTYUNDOBUFFER resets the save point but doesn't send a
    SCN_SAVEPOINTREACHED notification. Call SetSavePoint manually to get
    that. SetSavePoint additionally resets FForceModified. }
  SetSavePoint;
  Call(SCI_EMPTYUNDOBUFFER, 0, 0);

  { Clearing change history requires one to disable and re-enable it. But
    also, from Scintilla docs: "Change history depends on the undo history
    and can only be enabled when undo history is enabled and empty." This
    is why the following code is here. }
  if ClearChangeHistory and (FChangeHistory <> schDisabled) then begin
    Call(SCI_SETCHANGEHISTORY, SC_CHANGE_HISTORY_DISABLED, 0);
    var Flags := SC_CHANGE_HISTORY_ENABLED;
    if FChangeHistory = schMarkers then
      Flags := Flags or SC_CHANGE_HISTORY_MARKERS
    else
      Flags := Flags or SC_CHANGE_HISTORY_INDICATORS;
    Call(SCI_SETCHANGEHISTORY, Flags, 0);
  end;
end;

function TScintEdit.ConvertRawStringToString(const S: TScintRawString): String;
var
  SrcLen, DestLen: Integer;
  DestStr: UnicodeString;
begin
  SrcLen := Length(S);
  if SrcLen > 0 then begin
    DestLen := MultiByteToWideChar(FCodePage, 0, PAnsiChar(S), SrcLen, nil, 0);
    if DestLen <= 0 then
      Error('MultiByteToWideChar failed');
    SetString(DestStr, nil, DestLen);
    if MultiByteToWideChar(FCodePage, 0, PAnsiChar(S), SrcLen, @DestStr[1],
       Length(DestStr)) <> DestLen then
      Error('Unexpected result from MultiByteToWideChar');
  end;
  Result := DestStr;
end;

function TScintEdit.ConvertPCharToRawString(const Text: PChar;
  const TextLen: Integer): TScintRawString;
var
  DestLen: Integer;
  DestStr: TScintRawString;
begin
  if TextLen > 0 then begin
    DestLen := WideCharToMultiByte(FCodePage, 0, Text, TextLen, nil, 0, nil, nil);
    if DestLen <= 0 then
      Error('WideCharToMultiByte failed');
    InitRawString(DestStr, DestLen);
    if WideCharToMultiByte(FCodePage, 0, Text, TextLen, @DestStr[1], Length(DestStr),
       nil, nil) <> DestLen then
      Error('Unexpected result from WideCharToMultiByte');
  end;
  Result := DestStr;
end;

function TScintEdit.ConvertStringToRawString(const S: String): TScintRawString;
begin
  Result := ConvertPCharToRawString(PChar(S), Length(S));
end;

procedure TScintEdit.CopyToClipboard;
begin
  Call(SCI_COPY, 0, 0);
end;

procedure TScintEdit.CreateParams(var Params: TCreateParams);
begin
  inherited;
  CreateSubClass(Params, 'Scintilla');
  //Params.ExStyle := Params.ExStyle or WS_EX_CLIENTEDGE;
  Params.WindowClass.style := Params.WindowClass.style and
    not (CS_HREDRAW or CS_VREDRAW);
end;

procedure TScintEdit.CreateWnd;
begin
  if IsscintLibrary = 0 then
    Error('CreateWnd: IsscintLibrary is 0');
  inherited;
  FDirectPtr := Pointer(SendMessage(Handle, SCI_GETDIRECTPOINTER, 0, 0));
  if FDirectPtr = nil then
    Error('CreateWnd: FDirectPtr is nil');
  FDirectStatusFunction := SciFnDirectStatus(SendMessage(Handle, SCI_GETDIRECTSTATUSFUNCTION, 0, 0));
  if not Assigned(FDirectStatusFunction) then
    Error('CreateWnd: FDirectStatusFunction is nil');
  UpdateCodePage;
  Call(SCI_SETCOMMANDEVENTS, 0, 0);
  SetChangeNotifications(True);
  Call(SCI_SETCARETPERIOD, GetCaretBlinkTime, 0);
  SetScrollWidth(1);
  Call(SCI_SETSCROLLWIDTHTRACKING, 1, 0);
  { The default popup menu conflicts with the VCL's PopupMenu }
  Call(SCI_USEPOPUP, 0, 0);
  SetDefaultWordChars;
  ApplyOptions;
  UpdateStyleAttributes;
  UpdateLineNumbersWidth;
  if FAcceptDroppedFiles then
    DragAcceptFiles(Handle, True);
end;

procedure TScintEdit.CutToClipboard;
begin
  Call(SCI_CUT, 0, 0);
end;

procedure TScintEdit.DeleteAllMarkersOnLine(const Line: Integer);
begin
  FLines.CheckIndexRange(Line);
  Call(SCI_MARKERDELETE, Line, -1);
end;

procedure TScintEdit.DeleteMarker(const Line: Integer;
  const Marker: TScintMarkerNumber);
begin
  FLines.CheckIndexRange(Line);
  Call(SCI_MARKERDELETE, Line, Marker);
end;

procedure TScintEdit.EndUndoAction;
begin
  Call(SCI_ENDUNDOACTION, 0, 0);
end;

procedure TScintEdit.EnsureLineVisible(const Line: Integer);
begin
  FLines.CheckIndexRange(Line);
  Call(SCI_ENSUREVISIBLE, Line, 0);
end;

procedure TScintEdit.EnsurePositionInViewVertically(const Pos: Integer);
{ If the line is in a contracted section expand it, and if it isn't in
  view, scroll so that it's in the center. Doesn't move the caret. }
begin
  const Line = GetLineFromPosition(Pos);
  EnsureLineVisible(Line);
  if not IsPositionInViewVertically(Pos) then begin
    const DisplayLine = TopLine + GetPointFromPosition(Pos).Y div LineHeight;
    TopLine := DisplayLine - (LinesInWindow div 2);
  end;
end;

class function TScintEdit.GetErrorException(const S: String): EScintEditError;
 { Can be used when just calling Error would cause a compiler warning because it doesn't realize Error always raises }
begin
  Result := EScintEditError.Create('TScintEdit error: ' + S);
end;

class procedure TScintEdit.Error(const S: String);
begin
  raise GetErrorException(S);
end;

class procedure TScintEdit.ErrorFmt(const S: String; const Args: array of const);
begin
  Error(Format(S, Args));
end;

function TScintEdit.FindRawText(const StartPos, EndPos: Integer;
  const S: TScintRawString; const Options: TScintFindOptions;
  out MatchRange: TScintRange): Boolean;
begin
  SetTarget(StartPos, EndPos);
  Call(SCI_SETSEARCHFLAGS, GetSearchFlags(Options), 0);
  Result := Call(SCI_SEARCHINTARGET, Length(S), S) >= 0;
  if Result then
    MatchRange := GetTarget;
end;

function TScintEdit.FindText(const StartPos, EndPos: Integer; const S: String;
  const Options: TScintFindOptions; out MatchRange: TScintRange): Boolean;
begin
  Result := FindRawText(StartPos, EndPos, ConvertStringToRawString(S),
    Options, MatchRange);
end;

procedure TScintEdit.FoldLine(const Line: Integer; const Fold: Boolean);
begin
  FLines.CheckIndexRange(Line);
  { If the line is not part of a fold the following will return False }
  var Folded := Call(SCI_GETFOLDEXPANDED, Line, 0) = 0;
  if Fold <> Folded then begin
    { If the line is not part of a fold the following will do nothing
      and else if the line is not the header Scintilla will lookup the
      header for us }
    Call(SCI_TOGGLEFOLD, Line, 0);
  end;
end;

procedure TScintEdit.ForceModifiedState;
begin
  if not FForceModified then begin
    FForceModified := True;
    if Assigned(FOnModifiedChange) then
      FOnModifiedChange(Self);
  end;
end;

function TScintEdit.FormatRange(const Draw: Boolean;
  const RangeToFormat: PScintRangeToFormat): Integer;
begin
  Result := Call(SCI_FORMATRANGE, Ord(Draw), LPARAM(RangeToFormat));
end;

procedure TScintEdit.ForwardMessage(const Message: TMessage);
begin
  if HandleAllocated then
    CallWindowProc(DefWndProc, Handle, Message.Msg, Message.WParam, Message.LParam);
end;

function TScintEdit.GetAnchorPosition: Integer;
begin
  Result := Call(SCI_GETANCHOR, 0, 0);
end;

function TScintEdit.GetAutoCompleteActive: Boolean;
begin
  Result := Call(SCI_AUTOCACTIVE, 0, 0) <> 0;
end;

function TScintEdit.GetByteAtPosition(const Pos: Integer): AnsiChar;
begin
  Result := AnsiChar(Call(SCI_GETCHARAT, Pos, 0));
end;

function TScintEdit.GetCallTipActive: Boolean;
begin
  Result := Call(SCI_CALLTIPACTIVE, 0, 0) <> 0;
end;

function TScintEdit.GetCaretColumn: Integer;
begin
  Result := GetColumnFromPosition(GetCaretPosition);
end;

function TScintEdit.GetCaretColumnExpandedForTabs: Integer;
begin
  Result := Call(SCI_GETCOLUMN, GetCaretPosition, 0);
  Inc(Result, GetCaretVirtualSpace);
end;

function TScintEdit.GetCaretLine: Integer;
begin
  Result := GetLineFromPosition(GetCaretPosition);
end;

function TScintEdit.GetCaretLineText: String;
begin
  Result := ConvertRawStringToString(GetRawCaretLineText);
end;

function TScintEdit.GetCaretPosition: Integer;
begin
  Result := Call(SCI_GETCURRENTPOS, 0, 0);
end;

function TScintEdit.GetCaretStyle: TScintCaretStyle;
begin
  case Call(SCI_GETCARETSTYLE, 0, 0) and CARETSTYLE_INS_MASK of
    CARETSTYLE_INVISIBLE: Result := scsInvisible;
    CARETSTYLE_LINE: Result := scsLine;
    CARETSTYLE_BLOCK: Result := scsBlock;
  else
    raise GetErrorException('Unexpected SCI_GETCARETSTYLE result');
  end;
end;

function TScintEdit.GetCaretVirtualSpace: Integer;
begin
  Result := GetSelectionCaretVirtualSpace(GetMainSelection);
end;

function TScintEdit.GetChangeNotifications: Boolean;
begin
  Result := Call(SCI_GETMODEVENTMASK, 0, 0) <> 0;
end;

function TScintEdit.GetCharacterCount(const StartPos, EndPos: Integer): Integer;
begin
  CheckPosRange(StartPos, EndPos);
  Result := Call(SCI_COUNTCHARACTERS, StartPos, EndPos);
end;

function TScintEdit.GetCodeUnitCount(const StartPos, EndPos: Integer): Integer;
{ Unlike GetCharacterCount this counts UTF-16 code units. So for a basic
  smiley emoji this returns 2, same as the length of the string that would be
  returned by GetTextRange. GetCharacterCount returns 1 instead. }
begin
  CheckPosRange(StartPos, EndPos);
  Result := Call(SCI_COUNTCODEUNITS, StartPos, EndPos);
end;

function TScintEdit.GetColumnFromPosition(const Pos: Integer): Integer;
var
  Line: Integer;
begin
  Line := GetLineFromPosition(Pos);
  Result := Pos - GetPositionFromLine(Line);
end;

function TScintEdit.GetDefaultWordChars: AnsiString;
begin
  Result := 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_';
end;

function TScintEdit.GetDocLineFromVisibleLine(const VisibleLine: Integer): Integer;
begin
  Result := Call(SCI_DOCLINEFROMVISIBLE, VisibleLine, 0);
end;

function TScintEdit.GetDocumentPointer: Pointer;
begin
  { Not using Call: its Integer result can't hold a pointer }
  Result := Pointer(SendMessage(Handle, SCI_GETDOCPOINTER, 0, 0));
end;

function TScintEdit.GetFontQuality: TScintFontQuality;
begin
  case Call(SCI_GETFONTQUALITY, 0, 0) of
    SC_EFF_QUALITY_DEFAULT: Result := sfqDefault;
    SC_EFF_QUALITY_NON_ANTIALIASED: Result := sfqNonAntialiased;
    SC_EFF_QUALITY_ANTIALIASED: Result := sfqAntialiased;
    SC_EFF_QUALITY_LCD_OPTIMIZED: Result := sfqLcdOptimized;
  else
    raise GetErrorException('Unexpected SCI_GETFONTQUALITY result');
  end;
end;

function TScintEdit.GetHorizontalScrollBar: Boolean;
begin
  Result := Call(SCI_GETHSCROLLBAR, 0, 0) <> 0;
end;

function TScintEdit.GetIndicatorAtPosition(
  const IndicatorNumber: TScintIndicatorNumber; const Pos: Integer): Boolean;
begin
  Result := Call(SCI_INDICATORVALUEAT, IndicatorNumber, Pos) <> 0;
end;

function TScintEdit.GetIndicatorStyle(const IndicatorNumber: TScintIndicatorNumber): TScintIndicatorStyle;
begin
  case Call(SCI_INDICGETSTYLE, IndicatorNumber, 0) of
    INDIC_PLAIN: Result := sisPlain;
    INDIC_SQUIGGLE: Result := sisSquiggle;
    INDIC_TT: Result := sisTT;
    INDIC_DIAGONAL: Result := sisDiagonal;
    INDIC_STRIKE: Result := sisStrike;
    INDIC_HIDDEN: Result := sisHidden;
    INDIC_BOX: Result := sisBox;
    INDIC_ROUNDBOX: Result := sisRoundBox;
    INDIC_STRAIGHTBOX: Result := sisStraightBox;
    INDIC_DASH: Result := sisDash;
    INDIC_DOTS: Result := sisDots;
    INDIC_SQUIGGLELOW: Result := sisSquiggleLow;
    INDIC_DOTBOX: Result := sisDotBox;
    INDIC_SQUIGGLEPIXMAP: Result := sisSquigglePixmap;
    INDIC_COMPOSITIONTHICK: Result := sisCompositionThick;
    INDIC_COMPOSITIONTHIN: Result := sisCompositionThin;
    INDIC_FULLBOX: Result := sisFullBox;
    INDIC_TEXTFORE: Result := sisTextFore;
    INDIC_POINT: Result := sisPoint;
    INDIC_POINTCHARACTER: Result := sisPointCharacter;
    INDIC_GRADIENT: Result := sisGradient;
    INDIC_GRADIENTCENTRE: Result := sisGradientCenter;
    INDIC_POINT_TOP: Result := sisPointTop;
  else
    raise GetErrorException('Unexpected SCI_INDICGETSTYLE result');
  end;
end;

function TScintEdit.GetInsertMode: Boolean;
begin
  Result := Call(SCI_GETOVERTYPE, 0, 0) = 0;
end;

function TScintEdit.GetLeftBlankMarginWidth: Integer;
begin
  Result := Call(SCI_GETMARGINLEFT, 0, 0);
end;

function TScintEdit.GetLineEndings: TScintLineEndings;
begin
  case Call(SCI_GETEOLMODE, 0, 0) of
    SC_EOL_CR: Result := sleCR;
    SC_EOL_LF: Result := sleLF;
    SC_EOL_CRLF: Result := sleCRLF;
  else
    raise GetErrorException('Unexpected SCI_GETEOLMODE result');
  end;
end;

function TScintEdit.GetLineEndingString: TScintRawString;
const
  EndingStrs: array[TScintLineEndings] of TScintRawString =
    (#13#10, #13, #10);
begin
  Result := EndingStrs[LineEndings];
end;

function TScintEdit.GetLineEndPosition(const Line: Integer): Integer;
{ Returns the position at the end of the line, before any line end characters. }
begin
  FLines.CheckIndexRange(Line);
  Result := Call(SCI_GETLINEENDPOSITION, Line, 0);
end;

function TScintEdit.GetLineFromPosition(const Pos: Integer): Integer;
begin
  Result := Call(SCI_LINEFROMPOSITION, Pos, 0);
end;

function TScintEdit.GetLineHeight: Integer;
begin
  Result := Call(SCI_TEXTHEIGHT, 0, 0);
end;

function TScintEdit.GetLineIndentation(const Line: Integer): Integer;
begin
  FLines.CheckIndexRange(Line);
  Result := Call(SCI_GETLINEINDENTATION, Line, 0);
end;

function TScintEdit.GetLineIndentPosition(const Line: Integer): Integer;
begin
  FLines.CheckIndexRange(Line);
  Result := Call(SCI_GETLINEINDENTPOSITION, Line, 0);
end;

function TScintEdit.GetLinesInWindow: Integer;
begin
  { SCI_LINESONSCREEN doesn't update the line height after a style change,
    calling SCI_TEXTHEIGHT for any line does }
  Call(SCI_TEXTHEIGHT, 0, 0);
  Result := Call(SCI_LINESONSCREEN, 0, 0);
end;

function TScintEdit.GetMainSelection: Integer;
begin
  Result := Call(SCI_GETMAINSELECTION, 0, 0);
end;

function TScintEdit.GetMainSelText: String;
begin
  Result := ConvertRawStringToString(GetRawMainSelText);
end;

function TScintEdit.GetMarginCount: Integer;
begin
  Result := Call(SCI_GETMARGINS, 0, 0);
end;

function TScintEdit.GetMarginType(const Margin: Integer): TScintMarginType;
begin
  case Call(SCI_GETMARGINTYPEN, Margin, 0) of
    SC_MARGIN_SYMBOL: Result := smtSymbol;
    SC_MARGIN_NUMBER: Result := smtNumber;
    SC_MARGIN_BACK: Result := smtBack;
    SC_MARGIN_FORE: Result := smtFore;
    SC_MARGIN_TEXT: Result := smtText;
    SC_MARGIN_RTEXT: Result := smtRightText;
    SC_MARGIN_COLOUR: Result := smtColor;
  else
    raise GetErrorException('Unexpected SCI_GETMARGINTYPEN result');
  end;
end;

function TScintEdit.GetMarginWidth(const Margin: Integer): Integer;
begin
  Result := Call(SCI_GETMARGINWIDTHN, Margin, 0);
end;

function TScintEdit.GetMarkers(const Line: Integer): TScintMarkerNumbers;
begin
  FLines.CheckIndexRange(Line);
  Integer(Result) := Call(SCI_MARKERGET, Line, 0);
end;

function TScintEdit.GetMarkerSymbol(const Marker: TScintMarkerNumber): TScintMarkerSymbol;
begin
  case Call(SCI_MARKERSYMBOLDEFINED, Marker, 0) of
    SC_MARK_CIRCLE: Result := smsCircle;
    SC_MARK_ROUNDRECT: Result := smsRoundRect;
    SC_MARK_ARROW: Result := smsArrow;
    SC_MARK_SMALLRECT: Result := smsSmallRect;
    SC_MARK_SHORTARROW: Result := smsShortArrow;
    SC_MARK_EMPTY: Result := smsEmpty;
    SC_MARK_ARROWDOWN: Result := smsArrowDown;
    SC_MARK_MINUS: Result := smsMinus;
    SC_MARK_PLUS: Result := smsPlus;
    SC_MARK_VLINE: Result := smsVLine;
    SC_MARK_LCORNER: Result := smsLCorner;
    SC_MARK_TCORNER: Result := smsTCorner;
    SC_MARK_BOXPLUS: Result := smsBoxPlus;
    SC_MARK_BOXPLUSCONNECTED: Result := smsBoxPlusConnected;
    SC_MARK_BOXMINUS: Result := smsBoxMinus;
    SC_MARK_BOXMINUSCONNECTED: Result := smsBoxMinusConnected;
    SC_MARK_LCORNERCURVE: Result := smsLCornerCurve;
    SC_MARK_TCORNERCURVE: Result := smsTCornerCurve;
    SC_MARK_CIRCLEPLUS: Result := smsCirclePlus;
    SC_MARK_CIRCLEPLUSCONNECTED: Result := smsCirclePlusConnected;
    SC_MARK_CIRCLEMINUS: Result := smsCircleMinus;
    SC_MARK_CIRCLEMINUSCONNECTED: Result := smsCircleMinusConnected;
    SC_MARK_BACKGROUND: Result := smsBackground;
    SC_MARK_DOTDOTDOT: Result := smsDotDotDot;
    SC_MARK_ARROWS: Result := smsArrows;
    SC_MARK_PIXMAP: Result := smsPixmap;
    SC_MARK_FULLRECT: Result := smsFullRect;
    SC_MARK_LEFTRECT: Result := smsLeftRect;
    SC_MARK_AVAILABLE: Result := smsAvailable;
    SC_MARK_UNDERLINE: Result := smsUnderline;
    SC_MARK_RGBAIMAGE: Result := smsRgbaImage;
    SC_MARK_BOOKMARK: Result := smsBookmark;
    SC_MARK_VERTICALBOOKMARK: Result := smsVerticalBookmark;
    SC_MARK_BAR: Result := smsBar;
    SC_MARK_BACKFORE: Result := smsBackFore;
  else
    raise GetErrorException('Unexpected SCI_MARKERSYMBOLDEFINED result');
  end;
end;

function TScintEdit.GetModified: Boolean;
begin
  Result := FForceModified or (Call(SCI_GETMODIFY, 0, 0) <> 0);
end;

function TScintEdit.GetNextContractedFoldHeader(const StartLine: Integer): Integer;
{ Returns the first contracted fold header from StartLine on, or -1 if there's
  none. StartLine can be Lines.Count, which gives -1. }
begin
  FLines.CheckIndexRangePlusOne(StartLine);
  Result := Call(SCI_CONTRACTEDFOLDNEXT, StartLine, 0);
end;

function TScintEdit.GetPointFromPosition(const Pos: Integer): TPoint;
begin
  Result.X := Call(SCI_POINTXFROMPOSITION, 0, Pos);
  Result.Y := Call(SCI_POINTYFROMPOSITION, 0, Pos);
end;

function TScintEdit.GetPositionAfter(const Pos: Integer): Integer;
begin
  Result := Call(SCI_POSITIONAFTER, Pos, 0);
end;

function TScintEdit.GetPositionBefore(const Pos: Integer): Integer;
begin
  Result := Call(SCI_POSITIONBEFORE, Pos, 0);
end;

function TScintEdit.GetPositionFromLine(const Line: Integer): Integer;
begin
  FLines.CheckIndexRangePlusOne(Line);
  Result := Call(SCI_POSITIONFROMLINE, Line, 0);
end;

function TScintEdit.GetPositionFromLineColumn(const Line, Column: Integer): Integer;
var
  Col, Len: Integer;
begin
  Col := Column;
  Result := GetPositionFromLine(Line);
  Len := GetLineEndPosition(Line) - Result;
  if Col > Len then
    Col := Len;
  if Col > 0 then
    Inc(Result, Col);
end;

function TScintEdit.GetPositionFromLineExpandedColumn(const Line,
  ExpandedColumn: Integer): Integer;
begin
  FLines.CheckIndexRange(Line);
  Result := Call(SCI_FINDCOLUMN, Line, ExpandedColumn);
end;

function TScintEdit.GetPositionFromPoint(const P: TPoint;
  const CharPosition, CloseOnly: Boolean): Integer;
begin
  if CharPosition then begin
    if CloseOnly then
      Result := Call(SCI_CHARPOSITIONFROMPOINTCLOSE, P.X, P.Y)
    else
      Result := Call(SCI_CHARPOSITIONFROMPOINT, P.X, P.Y);
  end
  else begin
    if CloseOnly then
      Result := Call(SCI_POSITIONFROMPOINTCLOSE, P.X, P.Y)
    else
      Result := Call(SCI_POSITIONFROMPOINT, P.X, P.Y);
  end;
end;

function TScintEdit.GetPositionOfMatchingBrace(const Pos: Integer): Integer;
begin
  Result := Call(SCI_BRACEMATCH, Pos, 0);
end;

function TScintEdit.GetPositionRelative(const Pos,
  CharacterCount: Integer): Integer;
begin
  Result := Call(SCI_POSITIONRELATIVE, Pos, CharacterCount);
end;

function TScintEdit.GetPositionRelativeCodeUnits(const Pos,
  CodeUnitCount: Integer): Integer;
{ See GetCodeUnitCount }
begin
  Result := Call(SCI_POSITIONRELATIVECODEUNITS, Pos, CodeUnitCount);
end;

function TScintEdit.GetRawCaretLineText: TScintRawString;
begin
  var Line := CaretLine;
  Result := GetRawTextRange(GetPositionFromLine(Line), GetPositionFromLine(Line+1));
end;

function TScintEdit.GetRawMainSelText: TScintRawString;
begin
  var MainSel := MainSelection;
  var CaretPos := SelectionCaretPosition[MainSel];
  var AnchorPos := SelectionAnchorPosition[MainSel];
  if AnchorPos < CaretPos then
    Result := GetRawTextRange(AnchorPos, CaretPos)
  else
    Result := GetRawTextRange(CaretPos, AnchorPos);
end;

function TScintEdit.GetRawSelText: TScintRawString;
{ Gets the combined text of *all* selections }
var
  Len: Integer;
  S: TScintRawString;
begin
  Len := Call(SCI_GETSELTEXT, 0, 0); { Returned length does not include null terminator }
  if Len > 0 then begin
    InitRawString(S, Len);
    Call(SCI_GETSELTEXT, 0, LPARAM(PAnsiChar(@S[1])));
  end;
  Result := S;
end;

function TScintEdit.GetRawText: TScintRawString;
begin
  Result := GetRawTextRange(0, GetRawTextLength);
end;

function TScintEdit.GetRawTextLength: Integer;
begin
  Result := Call(SCI_GETLENGTH, 0, 0);
end;

function TScintEdit.GetRawTextRange(const StartPos, EndPos: Integer): TScintRawString;
var
  S: TScintRawString;
  Range: TSci_TextRange;
begin
  CheckPosRange(StartPos, EndPos);
  if EndPos > StartPos then begin
    InitRawString(S, EndPos - StartPos);
    Range.chrg.cpMin := StartPos;
    Range.chrg.cpMax := EndPos;
    Range.lpstrText := @S[1];
    if Call(SCI_GETTEXTRANGE, 0, LPARAM(@Range)) <> EndPos - StartPos then
      Error('Unexpected result from SCI_GETTEXTRANGE');
  end;
  Result := S;
end;

function TScintEdit.GetReadOnly: Boolean;
begin
  Result := Call(SCI_GETREADONLY, 0, 0) <> 0;
end;

class function TScintEdit.GetReplaceTargetMessage(
  const ReplaceMode: TScintReplaceMode): Cardinal;
begin
  case ReplaceMode of
    srmNormal: Result := SCI_REPLACETARGET;
    srmMinimal: Result := SCI_REPLACETARGETMINIMAL;
    srmRegEx: Result := SCI_REPLACETARGETRE;
  else
    raise GetErrorException('Unknown ReplaceMode');
  end;
end;

function TScintEdit.GetRightBlankMarginWidth: Integer;
begin
  Result := Call(SCI_GETMARGINRIGHT, 0, 0);
end;

function TScintEdit.GetScrollWidth: Integer;
begin
  Result := Call(SCI_GETSCROLLWIDTH, 0, 0);
end;

class function TScintEdit.GetSearchFlags(const Options: TScintFindOptions): Integer;
begin
  { Note: Scintilla ignores SCFIND_WHOLEWORD when SCFIND_REGEXP is set }
  Result := 0;
  if sfoMatchCase in Options then
    Result := Result or SCFIND_MATCHCASE;
  if sfoWholeWord in Options then
    Result := Result or SCFIND_WHOLEWORD;
  if sfoRegEx in Options then
    Result := Result or (SCFIND_REGEXP or SCFIND_CXX11REGEX);
end;

function TScintEdit.GetSelection: TScintRange;
begin
  Result.StartPos := Call(SCI_GETSELECTIONSTART, 0, 0);
  Result.EndPos := Call(SCI_GETSELECTIONEND, 0, 0);
end;

procedure TScintEdit.GetSelections(const RangeList: TScintRangeList);
begin
  RangeList.Clear;
  for var I := 0 to SelectionCount-1 do begin
    var StartPos := GetSelectionStartPosition(I);
    var EndPos := GetSelectionEndPosition(I);
    RangeList.Add(TScintRange.Create(StartPos, EndPos));
  end;
end;

procedure TScintEdit.GetSelections(const CaretAndAnchorList: TScintCaretAndAnchorList);
begin
  CaretAndAnchorList.Clear;
  for var I := 0 to SelectionCount-1 do begin
    var CaretPos := GetSelectionCaretPosition(I);
    var AnchorPos := GetSelectionAnchorPosition(I);
    CaretAndAnchorList.Add(TScintCaretAndAnchor.Create(CaretPos, AnchorPos));
  end;
end;

procedure TScintEdit.GetSelections(const CaretAndAnchorList, VirtualSpacesList: TScintCaretAndAnchorList);
begin
  GetSelections(CaretAndAnchorList);
  VirtualSpacesList.Clear;
  for var I := 0 to SelectionCount-1 do begin
    var CaretPos := GetSelectionCaretVirtualSpace(I);
    var AnchorPos := GetSelectionAnchorVirtualSpace(I);
    VirtualSpacesList.Add(TScintCaretAndAnchor.Create(CaretPos, AnchorPos));
  end;
end;

function TScintEdit.GetSelectionAnchorPosition(Selection: Integer): Integer;
begin
  Result := Call(SCI_GETSELECTIONNANCHOR, Selection, 0);
end;

function TScintEdit.GetSelectionAnchorVirtualSpace(Selection: Integer): Integer;
begin
  Result := Call(SCI_GETSELECTIONNANCHORVIRTUALSPACE, Selection, 0);
end;

function TScintEdit.GetSelectionCaretPosition(Selection: Integer): Integer;
begin
  Result := Call(SCI_GETSELECTIONNCARET, Selection, 0);
end;

function TScintEdit.GetSelectionCaretVirtualSpace(Selection: Integer): Integer;
begin
  Result := Call(SCI_GETSELECTIONNCARETVIRTUALSPACE, Selection, 0);
end;

function TScintEdit.GetSelectionCount: Integer;
{ Returns the number of selections currently active. Rectangular selections are
  handled (and returned) as multiple selections, one for each line. }
begin
  Result := Call(SCI_GETSELECTIONS, 0, 0);
end;

function TScintEdit.GetSelectionEndPosition(Selection: Integer): Integer;
begin
  Result := Call(SCI_GETSELECTIONNEND, Selection, 0)
end;

function TScintEdit.GetSelectionLineRanges: TArray<TScintLineRange>;
begin
  var IndividualLineRanges: TArray<TScintLineRange>;
  Result := GetSelectionLineRanges(IndividualLineRanges);
end;

function TScintEdit.GetSelectionLineRanges(
  out AIndividualLineRanges: TArray<TScintLineRange>): TArray<TScintLineRange>;
{ Returns the line ranges of all selections, sorted, with overlapping and
  adjacent ranges merged into one, also returning the individual line ranges
  before merging, equally sorted. For multi-line selections the end line is
  dropped when the selection ends at the start of that line.
  Note: Returned ranges may reference same array storage, so don't edit them. }

  function GetSelectionLineRange(const Selection: Integer): TScintLineRange;
  begin
    const EndPos = GetSelectionEndPosition(Selection);
    Result.StartLine := GetLineFromPosition(GetSelectionStartPosition(Selection));
    Result.EndLine := GetLineFromPosition(EndPos);
    if (Result.EndLine > Result.StartLine) and (GetPositionFromLine(Result.EndLine) = EndPos) then
      Dec(Result.EndLine);
  end;

begin
  const SelectionCount = GetSelectionCount;
  var LineRanges: TArray<TScintLineRange>;
  { Collect }
  SetLength(LineRanges, SelectionCount);
  for var I := 0 to SelectionCount-1 do
    LineRanges[I] := GetSelectionLineRange(I);
  if SelectionCount > 1 then begin
    { Sort }
    TArray.Sort<TScintLineRange>(LineRanges, TComparer<TScintLineRange>.Construct(
      function(const Left, Right: TScintLineRange): Integer
      begin
        Result := CompareValue(Left.StartLine, Right.StartLine);
      end));
    { Keep the individual line ranges: a copy because merging edits elements }
    AIndividualLineRanges := Copy(LineRanges);
    { Merge overlapping and adjacent ranges }
    var MergedCount := 1;
    for var I := 1 to SelectionCount-1 do begin
      if LineRanges[I].StartLine <= LineRanges[MergedCount-1].EndLine + 1 then begin
        if LineRanges[I].EndLine > LineRanges[MergedCount-1].EndLine then
          LineRanges[MergedCount-1].EndLine := LineRanges[I].EndLine;
      end else begin
        LineRanges[MergedCount] := LineRanges[I];
        Inc(MergedCount);
      end;
    end;
    SetLength(LineRanges, MergedCount);
  end else
    AIndividualLineRanges := LineRanges;
  Result := LineRanges;
end;

function TScintEdit.GetSelectionMode: TScintSelectionMode;
begin
  case Call(SCI_GETSELECTIONMODE, 0, 0) of
    SC_SEL_STREAM: Result := ssmStream;
    SC_SEL_RECTANGLE: Result := ssmRectangular;
    SC_SEL_LINES: Result := ssmLines;
    SC_SEL_THIN: Result := ssmThinRectangular;
  else
    raise GetErrorException('Unexpected SCI_GETSELECTIONMODE result');
  end;
end;

function TScintEdit.GetSelectionStartPosition(Selection: Integer): Integer;
begin
  Result := Call(SCI_GETSELECTIONNSTART, Selection, 0);
end;

function TScintEdit.GetSelText: String;
begin
  Result := ConvertRawStringToString(GetRawSelText);
end;

function TScintEdit.GetStyleAtPosition(const Pos: Integer): TScintStyleNumber;
begin
  Result := TScintStyleNumber(Call(SCI_GETSTYLEAT, Pos, 0));
end;

function TScintEdit.GetTabMinimumWidth: Integer;
begin
  Result := Call(SCI_GETTABMINIMUMWIDTH, 0, 0);
end;

function TScintEdit.GetTarget: TScintRange;
begin
  Result.StartPos := Call(SCI_GETTARGETSTART, 0, 0);
  Result.EndPos := Call(SCI_GETTARGETEND, 0, 0);
end;

function TScintEdit.GetTextRange(const StartPos, EndPos: Integer): String;
begin
  Result := ConvertRawStringToString(GetRawTextRange(StartPos, EndPos));
end;

function TScintEdit.GetTextWidth(const StyleNumber: Integer; const S: TScintRawString): Integer;
begin
  Result := Call(SCI_TEXTWIDTH, StyleNumber, S);
end;

function TScintEdit.GetTopLine: Integer;
begin
  Result := Call(SCI_GETFIRSTVISIBLELINE, 0, 0);
end;

function TScintEdit.GetUndoSelectionHistory: Boolean;
begin
  Result := Call(SCI_GETUNDOSELECTIONHISTORY, 0, 0) and SC_UNDO_SELECTION_HISTORY_ENABLED <> 0;
end;

function TScintEdit.GetVerticalScrollBar: Boolean;
begin
  Result := Call(SCI_GETVSCROLLBAR, 0, 0) <> 0;
end;

function TScintEdit.GetVisibleLineFromDocLine(const DocLine: Integer): Integer;
{ DocLine can be Lines.Count, which gives the number of visible lines }
begin
  FLines.CheckIndexRangePlusOne(DocLine);
  Result := Call(SCI_VISIBLEFROMDOCLINE, DocLine, 0);
end;

function TScintEdit.GetWordEndPosition(const Pos: Integer;
  const OnlyWordChars: Boolean): Integer;
begin
  Result := Call(SCI_WORDENDPOSITION, Pos, Ord(OnlyWordChars));
end;

function TScintEdit.GetWordStartPosition(const Pos: Integer;
  const OnlyWordChars: Boolean): Integer;
begin
  Result := Call(SCI_WORDSTARTPOSITION, Pos, Ord(OnlyWordChars));
end;

function TScintEdit.GetXOffset: Integer;
begin
  Result := Call(SCI_GETXOFFSET, 0, 0);
end;

function TScintEdit.GetZoom: Integer;
begin
  Result := Call(SCI_GETZOOM, 0, 0);
end;

procedure TScintEdit.HideLines(const StartLine, EndLine: Integer);
{ Does nothing if EndLine is before StartLine }
begin
  Call(SCI_HIDELINES, StartLine, EndLine);
end;

procedure TScintEdit.InitRawString(var S: TScintRawString; const Len: Integer);
begin
  SetString(S, nil, Len);
  //experimental, dont need this ATM:
  if FCodePage <> 0 then
    System.SetCodePage(RawByteString(S), FCodePage, False);
end;

function TScintEdit.IsPositionInViewVertically(const Pos, ExtraViewHeight: Integer): Boolean;
{ ExtraViewHeight is the height below the client area to count as in view too }
var
  P: TPoint;
begin
  { Pos can be on a hidden line, like the caret's position after a fold }
  if Call(SCI_GETLINEVISIBLE, GetLineFromPosition(Pos), 0) = 0 then
    Exit(False);

  P := GetPointFromPosition(Pos);
  Result := (P.Y >= 0) and (P.Y + GetLineHeight <= ClientHeight + ExtraViewHeight);
end;

class function TScintEdit.KeyCodeAndShiftToKeyDefinition(
  const KeyCode: TScintKeyCode; Shift: TShiftState): TScintKeyDefinition;
begin
  Result := KeyCode;
  if ssShift in Shift then
    Result := Result or (SCMOD_SHIFT shl 16);
  if ssAlt in Shift then
    Result := Result or (SCMOD_ALT shl 16);
  if ssCtrl in Shift then
    Result := Result or (SCMOD_CTRL shl 16);
end;

class function TScintEdit.KeyToKeyCode(const Key: AnsiChar): TScintKeyCode;
begin
  Result := Ord(UpCase(Key));
end;

function TScintEdit.MainSelTextEquals(const S: String;
  const Options: TScintFindOptions): Boolean;
begin
  Result := RawMainSelTextEquals(ConvertStringToRawString(S), Options);
end;

procedure TScintEdit.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited;
  if Operation = opRemove then
    if AComponent = FStyler then
      SetStyler(nil);
end;

procedure TScintEdit.Notify(const N: TSCNotification);
begin
  case N.nmhdr.code of
    SCN_AUTOCSELECTION:
      begin
        if Assigned(FOnAutoCompleteSelection) then
          FOnAutoCompleteSelection(Self);
      end;
    SCN_CALLTIPCLICK:
      begin
        if (N.position in [1, 2]) and Assigned(FOnCallTipArrowClick) then
          FOnCallTipArrowClick(Self, N.position = 1);
      end;
    SCN_CHARADDED:
      begin
        if Assigned(FOnCharAdded) and (N.ch <= Ord(High(AnsiChar))) then
          FOnCharAdded(Self, AnsiChar(N.ch));
      end;
    SCN_MARGINCLICK:
      begin
        if Assigned(FOnMarginClick) then
          FOnMarginClick(Self, N.margin, GetLineFromPosition(Integer(N.position)));
      end;
    SCN_MARGINRIGHTCLICK:
      begin
        if Assigned(FOnMarginRightClick) then
          FOnMarginRightClick(Self, N.margin, GetLineFromPosition(Integer(N.position)));
      end;
    SCN_MODIFIED:
      begin
        { SetChangeNotifications limits SCN_MODIFIED to INSERTTEXT and DELETETEXT }
        if N.modificationType and SC_MOD_INSERTTEXT <> 0 then
          Change(True, Integer(N.position), Integer(N.length), Integer(N.linesAdded))
        else if N.modificationType and SC_MOD_DELETETEXT <> 0 then
          Change(False, Integer(N.position), Integer(N.length), Integer(N.linesAdded));

        if (N.linesAdded <> 0) and FLineNumbers then
          UpdateLineNumbersWidth;
      end;
    SCN_PAINTED:
      begin
        if Assigned(FOnPainted) then
          FOnPainted(Self);
      end;
    SCN_SAVEPOINTLEFT,
    SCN_SAVEPOINTREACHED:
      begin
        if Assigned(FOnModifiedChange) then
          FOnModifiedChange(Self);
      end;
    SCN_STYLENEEDED: StyleNeeded(Integer(N.position));
    SCN_UPDATEUI:
      begin
        if Assigned(FOnUpdateUI) then
          FOnUpdateUI(Self, TScintEditUpdates(Byte(N.updated)));
      end;
    SCN_ZOOM:
      begin
        if FLineNumbers or FFoldLevelNumbersOrLineState then
          UpdateLineNumbersWidth; { Before OnZoom, so that its handler sees the final margin width }
        if Assigned(FOnZoom) then
          FOnZoom(Self);
      end;
  end;
end;

procedure TScintEdit.PasteFromClipboard;
begin
  Call(SCI_PASTE, 0, 0);
end;

function TScintEdit.RawMainSelTextEquals(const S: TScintRawString;
  const Options: TScintFindOptions): Boolean;
begin
  Call(SCI_TARGETFROMSELECTION, 0, 0);
  Call(SCI_SETSEARCHFLAGS, GetSearchFlags(Options), 0);
  Result := False;
  if Call(SCI_SEARCHINTARGET, Length(S), S) >= 0 then begin
    var Target := GetTarget;
    var Sel := GetSelection;
    if (Target.StartPos = Sel.StartPos) and (Target.EndPos = Sel.EndPos) then
      Result := True;
  end;
end;

procedure TScintEdit.Redo;
begin
  Call(SCI_REDO, 0, 0);
end;

procedure TScintEdit.RemoveAdditionalSelections;
{ Removes additional selections without scrolling the caret into view }
begin
  var MainSel := MainSelection;
  var CaretPos := SelectionCaretPosition[MainSel];
  var AnchorPos := SelectionAnchorPosition[MainSel];
  SetSingleSelection(CaretPos, AnchorPos);
end;

procedure TScintEdit.RemoveSelection(const Selection: Integer);
begin
  Call(SCI_DROPSELECTIONN, Selection, 0);
end;

procedure TScintEdit.ReplaceMainSelText(const S: String;
  const ReplaceMode: TScintReplaceMode);
begin
  ReplaceRawMainSelText(ConvertStringToRawString(S), ReplaceMode);
end;

procedure TScintEdit.ReplaceRawMainSelText(const S: TScintRawString;
  const ReplaceMode: TScintReplaceMode);
{ Replaces the main selection just like SetRawSelText/SCI_REPLACESEL but
  without removing additional selections }
begin
  { First replace the selection }
  Call(SCI_TARGETFROMSELECTION, 0, 0);
  const OldEndPos = GetTarget.EndPos;
  const OldLength = GetRawTextLength;
  Call(GetReplaceTargetMessage(ReplaceMode), Length(S), S);
  { Then make the main selection an empty selection at the end of the inserted
    text, just like SCI_REPLACESEL }
  var Pos: Integer;
  if ReplaceMode = srmMinimal then
    Pos := OldEndPos + GetRawTextLength - OldLength { The updated target can end too early }
  else
    Pos := GetTarget.EndPos; { SCI_REPLACETARGET* updates the target }
  var MainSel := MainSelection;
  SetSelectionCaretPosition(MainSel, Pos);
  SetSelectionAnchorPosition(MainSel, Pos);
  { Switch to stream mode so that typing keeps the selections in place, also just
    like SCI_REPLACESEL. Done after replacing so that undo restores a rectangular
    selection. }
  SelectionMode := ssmStream;
  { Finally call Editor::SetLastXChosen and scroll caret into view, also just
    like SCI_REPLACESEL }
  ChooseCaretX;
  ScrollCaretIntoView;
end;

function TScintEdit.ReplaceRawTextRange(const StartPos, EndPos: Integer;
  const S: TScintRawString; const ReplaceMode: TScintReplaceMode): TScintRange;
begin
  CheckPosRange(StartPos, EndPos);
  const OldLength = GetRawTextLength;
  SetTarget(StartPos, EndPos);
  Call(GetReplaceTargetMessage(ReplaceMode), Length(S), S);
  if ReplaceMode = srmMinimal then
    Result := TScintRange.Create(StartPos, EndPos + GetRawTextLength - OldLength) { The updated target can begin too late and/or end too early }
  else
    Result := GetTarget;
end;

function TScintEdit.ReplaceTextRange(const StartPos, EndPos: Integer;
  const S: String; const ReplaceMode: TScintReplaceMode): TScintRange;
begin
  Result := ReplaceRawTextRange(StartPos, EndPos, ConvertStringToRawString(S), ReplaceMode);
end;

procedure TScintEdit.Resize;
begin
  { The window receives WM_SIZE while it's being created, before Call works }
  if FDirectPtr <> nil then
    inherited;
end;

procedure TScintEdit.RestyleLine(const Line: Integer);
begin
  var StartPos := GetPositionFromLine(Line);
  var EndPos := GetPositionFromLine(Line + 1);
  { Back up the 'last styled position' if necessary using SCI_STARTSTYLINE
    (SCI_SETENDSTYLED would have been a clearer name because setting the
    'last styled position' is all it does) }
  if StartPos < Call(SCI_GETENDSTYLED, 0, 0) then
    Call(SCI_STARTSTYLING, StartPos, 0);
  StyleNeeded(EndPos);
end;

procedure TScintEdit.ScrollCaretIntoView;
{ Works on the main selection }
begin
  Call(SCI_SCROLLCARET, 0, 0);
end;

procedure TScintEdit.SelectAllOccurrences(const Options: TScintFindOptions);
{ At the moment this does not automatically expand folds, unlike VSCode. Also
  see SelectNextOccurrence. }
begin
  Call(SCI_TARGETWHOLEDOCUMENT, 0, 0);
  Call(SCI_SETSEARCHFLAGS, GetSearchFlags(Options), 0);
  Call(SCI_MULTIPLESELECTADDEACH, 0, 0);
end;

procedure TScintEdit.SelectAndEnsureInView(const Range: TScintRange);
begin
  CheckPosRange(Range.StartPos, Range.EndPos);

  { If the range is in a contracted section, expand it }
  var StartLine := GetLineFromPosition(Range.StartPos);
  var EndLine := GetLineFromPosition(Range.EndPos);
  for var Line := StartLine to EndLine do
    EnsureLineVisible(Line);

  { Make sure it's in view vertically. }
  EnsurePositionInViewVertically(Range.StartPos);

  { Select. A range taller than the window scrolls the start back out of
    view again, but we don't handle that here. This also makes sure
    it's in view horizontally. }
  Selection := Range;
end;

procedure TScintEdit.SelectNextOccurrence(const Options: TScintFindOptions);
{ At the moment this does not automatically expand folds, unlike VSCode. Also
  see SelectAllOccurrences. }
begin
  Call(SCI_TARGETWHOLEDOCUMENT, 0, 0);
  Call(SCI_SETSEARCHFLAGS, GetSearchFlags(Options), 0);
  Call(SCI_MULTIPLESELECTADDNEXT, 0, 0);
end;

function TScintEdit.SelEmpty: Boolean;
{ Returns True if the main selection is empty even if there are additional
  selections. }
begin
  var Sel: TScintRange;
  Result := not SelNotEmpty(Sel);
end;

function TScintEdit.SelNotEmpty(out Sel: TScintRange): Boolean;
begin
  Sel := GetSelection;
  Result := Sel.EndPos > Sel.StartPos;
end;

procedure TScintEdit.SelectAll;
begin
  Call(SCI_SELECTALL, 0, 0);
end;

procedure TScintEdit.SetAcceptDroppedFiles(const Value: Boolean);
begin
  if FAcceptDroppedFiles <> Value then begin
    FAcceptDroppedFiles := Value;
    if HandleAllocated then
      DragAcceptFiles(Handle, Value);
  end;
end;

procedure TScintEdit.SetAutoCompleteFillupChars(const FillupChars: AnsiString);
begin
  Call(SCI_AUTOCSETFILLUPS, 0, FillupChars);
end;

procedure TScintEdit.SetAutoCompleteFontName(const Value: String);
begin
  if FAutoCompleteFontName <> Value then begin
    FAutoCompleteFontName := Value;
    UpdateStyleAttributes;
  end;
end;

procedure TScintEdit.SetAutoCompleteFontSize(const Value: Integer);
begin
  if FAutoCompleteFontSize <> Value then begin
    FAutoCompleteFontSize := Value;
    UpdateStyleAttributes;
  end;
end;

procedure TScintEdit.SetAutoCompleteOrder(const Order: TScintAutoCompleteOrder);
const
  Orders: array[TScintAutoCompleteOrder] of Integer =
    (SC_ORDER_PRESORTED, SC_ORDER_PERFORMSORT, SC_ORDER_CUSTOM);
begin
  Call(SCI_AUTOCSETORDER, Orders[Order], 0);
end;

procedure TScintEdit.SetAutoCompleteSelectedItem(const S: TScintRawString);
begin
  Call(SCI_AUTOCSELECT, 0, S);
end;

procedure TScintEdit.SetAutoCompleteSeparators(const Separator, TypeSeparator: AnsiChar);
begin
  Call(SCI_AUTOCSETSEPARATOR, WParam(Separator), 0);
  Call(SCI_AUTOCSETTYPESEPARATOR, WParam(TypeSeparator), 0);
end;

procedure TScintEdit.SetAutoCompleteStopChars(const StopChars: AnsiString);
begin
  Call(SCI_AUTOCSTOPS, 0, StopChars);
end;

procedure TScintEdit.SetAutomaticFold(const Value: TScintAutomaticFoldOptions);
begin
  var Flags := SC_AUTOMATICFOLD_NONE;
  if safShow in Value then
    Flags := Flags or SC_AUTOMATICFOLD_SHOW;
  if safClick in Value then
    Flags := Flags or SC_AUTOMATICFOLD_CLICK;
  if safChange in Value then
    Flags := Flags or SC_AUTOMATICFOLD_CHANGE;
  Call(SCI_SETAUTOMATICFOLD, Flags, 0);
end;

procedure TScintEdit.SetBraceBadHighlighting(const Pos: Integer);
begin
  Call(SCI_BRACEBADLIGHT, Pos, 0);
end;

procedure TScintEdit.SetBraceHighlighting(const Pos1, Pos2: Integer);
begin
  Call(SCI_BRACEHIGHLIGHT, Pos1, Pos2);
end;

procedure TScintEdit.SetCallTipHighlight(HighlightStart, HighlightEnd: Integer);
begin
  Call(SCI_CALLTIPSETHLT, HighlightStart, HighlightEnd);
end;

procedure TScintEdit.SetCaretColumn(const Value: Integer);
begin
  SetCaretPosition(GetPositionFromLineColumn(GetCaretLine, Value));
end;

procedure TScintEdit.SetCaretLine(const Value: Integer);
begin
  Call(SCI_GOTOLINE, Value, 0);
  ChooseCaretX;
end;

procedure TScintEdit.SetCaretPosition(const Value: Integer);
begin
  Call(SCI_GOTOPOS, Value, 0);
  ChooseCaretX;
end;

procedure TScintEdit.SetCaretPositionWithSelectFromAnchor(const Value: Integer);
{ Sets the caret position and creates a selection between the anchor and the
  caret position without scrolling the caret into view. }
begin
  Call(SCI_SETCURRENTPOS, Value, 0);
end;

procedure TScintEdit.SetCaretStyle(const Value: TScintCaretStyle);
const
  CaretStyles: array[TScintCaretStyle] of Integer = (CARETSTYLE_INVISIBLE,
    CARETSTYLE_LINE, CARETSTYLE_BLOCK);
begin
  Call(SCI_SETCARETSTYLE, (Call(SCI_GETCARETSTYLE, 0, 0) and not CARETSTYLE_INS_MASK) or
    CaretStyles[Value], 0);
end;

procedure TScintEdit.SetCaretVirtualSpace(const Value: Integer);
{ Also sets the anchor's virtual space! }
var
  Pos, LineEndPos, MainSel: Integer;
begin
  { Weird things happen if a non-zero virtual space is set when the caret
    isn't at the end of a line, so don't allow it }
  Pos := GetCaretPosition;
  LineEndPos := GetLineEndPosition(GetLineFromPosition(Pos));
  if (Pos = LineEndPos) or (Value = 0) then begin
    MainSel := GetMainSelection;
    SetSelectionAnchorVirtualSpace(MainSel, Value);
    SetSelectionCaretVirtualSpace(MainSel, Value);
    ChooseCaretX;
  end;
end;

procedure TScintEdit.SetChangeHistory(const Value: TScintChangeHistory);
begin
  if FChangeHistory <> Value then begin
    FChangeHistory := Value;
    ApplyOptions;
  end;
end;

procedure TScintEdit.SetChangeHistoryDisplay(const Value: TScintChangeHistory);
const
  Flags: array[TScintChangeHistory] of Integer = (SC_CHANGE_HISTORY_DISABLED,
    SC_CHANGE_HISTORY_MARKERS, SC_CHANGE_HISTORY_INDICATORS);
begin
  Call(SCI_SETCHANGEHISTORY, Flags[Value], 0);
end;

procedure TScintEdit.SetChangeNotifications(const Value: Boolean);
begin
  if Value then
    Call(SCI_SETMODEVENTMASK, SC_MOD_INSERTTEXT or SC_MOD_DELETETEXT, 0)
  else
    Call(SCI_SETMODEVENTMASK, 0, 0);
end;

procedure TScintEdit.SetCodePage(const Value: Word);
begin
  if FCodePage <> Value then begin
    FCodePage := Value;
    UpdateCodePage;
  end;
end;

procedure TScintEdit.SetCursorID(const CursorID: Integer);
begin
  Call(SCI_SETCURSOR, CursorID, 0);
end;

procedure TScintEdit.SetDefaultWordChars;
begin
  SetWordChars(GetDefaultWordChars);
end;

procedure TScintEdit.SetDocumentPointer(const Value: Pointer);
{ Makes this view (this TScintEdit) show the document of another: set it to
  the DocumentPointer of that view. Set it to nil to show a new, empty
  document, with the Scintilla defaults for its document-level settings.
  Resets the selections, the target, brace highlighting, folding, and
  extended styles of this view.

  Each setting is either document-level (shared by all views of a document), or
  view-level (kept by each view). The Scintilla documentation tells the level of
  only a few settings, such as SCI_SETREADONLY: "the read-only flag for the
  document", and folding: "Line visibility is a property of the view". For the
  other settings, find the message in Editor::WndProc in Scintilla's Editor.cxx,
  or in ScintillaBase::WndProc for autocompletion and call tips. If the message
  changes pdoc, the setting is document-level. If it changes vs, sel, pcs or
  another field of the editor, the setting is view-level.

  Document-level: RawText, Lines, Lines.State, ReadOnly, LineEndings,
  TabWidth, UseTabCharacter, WordChars, SetLineIndentation, and the undo
  history: Undo, Redo, BeginUndoAction, EndUndoAction, ClearUndo and
  SetSavePoint.

  View-level: AcceptDroppedFiles, AnchorPosition, AutoCompleteActive,
  AutoCompleteFontName, AutoCompleteFontSize, AutomaticFold, CallTipActive,
  ChangeNotifications, Color, FillSelectionToEdge, FoldFlags, Font,
  FontQuality, HorizontalScrollBar, IndentationGuides, IndicatorStyle,
  InsertMode, LeftBlankMarginWidth, LineHeight, LineNumbers, LinesInWindow,
  MainSelection, MarkerSymbol, RawCaretLineText, RightBlankMarginWidth, ScrollWidth,
  TabMinimumWidth, Target, TopLine, UndoSelectionHistory, UseStyleAttributes,
  VerticalScrollBar, VirtualSpaceOptions, WordWrap, XOffset, Zoom, and the
  Caret*, Margin* and Selection* properties. Also what AddSelection,
  AssignCmdKey, BraceMatch, CancelAutoComplete*, CancelCallTip, ChooseCaretX,
  ClearCmdKey, EnsureLineVisible, EnsurePositionInViewVertically, FoldLine,
  HideLines, RemoveAdditionalSelections, RemoveSelection, ScrollCaretIntoView,
  Select*, SetAutoComplete*, SetBraceBadHighlighting, SetBraceHighlighting,
  SetCallTipHighlight, SetCursorID, SetEmptySelection*, SetSingleSelection,
  ShowAutoComplete, ShowCallTip, ShowLines, ZoomIn and ZoomOut set, and what
  DPIChanged, SettingChange and SysColorChange forward. And what
  AllSelectionsEmpty, GetDocLineFromVisibleLine, GetNextContractedFoldHeader,
  GetPointFromPosition, GetPositionFromPoint, GetSelection*,
  GetVisibleLineFromDocLine, IsPositionInViewVertically, MainSelTextEquals,
  RawMainSelTextEquals, SelEmpty, SelNotEmpty and WordAtCaret* return, what
  FormatRange formats, and what GetTextWidth measures.

  Special:
  -AddMarker, DeleteMarker, GetMarkers, SetIndicators, ClearIndicators and
   GetIndicatorAtPosition are document-level, but GetMarkers also returns
   change history markers if this view shows change history as markers. The
   appearance of markers and indicators, such as MarkerSymbol and
   IndicatorStyle, is view-level.
  -ChangeHistory: recording changes is document-level, showing them is
   view-level. A view starts showing them only at ClearUndo, which clears the
   undo history of the document for all its views. ChangeHistoryDisplay shows
   them without recording them, but also disables change history for the
   current document.
  -Styler: its styling, line states and fold levels are document-level, its
   style attributes are view-level. Only one of the views does the styling,
   using its own Styler and ReportCaretPositionToStyler. Give all views the
   same Styler, and assign it before the handle is allocated: else it clears
   the styling of the document.
  -CodePage, EffectiveCodePage, TabWidth, UseTabCharacter and WordChars: each
   TScintEdit keeps its own copy, which setting DocumentPointer doesn't
   update. Give all views of a document the same values. Also, ApplyOptions
   sets all its options together. Thus, a change to a view-level option such
   as WordWrap also sets TabWidth and UseTabCharacter for the document. If
   ChangeHistory is schDisabled, the change also disables change history for
   the document.
  -Modified is document-level, except for ForceModifiedState, which is
   view-level.
  -OnChange and OnModifiedChange occur for each view, because changes to the
   document notify all its views.
  -MainSelText, RawMainSelText, RawSelText and SelText read the selections of
   this view, but setting them edits the document.
  -View-level too, but without a TScintEdit member yet, so sent with Call:
   SCI_AUTOC*, SCI_CALLTIP*, SCI_FOLDALL, SCI_LINESCROLL,
   SCI_MARKERDEFINERGBAIMAGE, SCI_MARKERSETBACK, SCI_MARKERSETFORE,
   SCI_REGISTERRGBAIMAGE, SCI_RESETALLCMDKEYS, SCI_RGBAIMAGESET*,
   SCI_SETADDITIONALSELECTIONTYPING, SCI_SETCARETWIDTH,
   SCI_SETCOPYSEPARATOR, SCI_SETELEMENTCOLOUR, SCI_SETFOLDMARGIN*,
   SCI_SETMARGINCURSORN, SCI_SETMARGINMASKN, SCI_SETMARGINSENSITIVEN,
   SCI_SETMOUSEMAPPING, SCI_SETMULTIPASTE, SCI_SETMULTIPLESELECTION,
   SCI_SETVIEWWS, SCI_SETWHITESPACESIZE,
   SCI_TARGETWHOLEDOCUMENT, and the SCI_INDICSET* messages other than
   SCI_INDICSETSTYLE. }
begin
  { Add temporary reference, otherwise assigning the document of this view to
    itself could free the document }
  if Value <> nil then
    Call(SCI_ADDREFDOCUMENT, 0, LPARAM(Value));
  try
    Call(SCI_SETDOCPOINTER, 0, LPARAM(Value));
  finally
    if Value <> nil then
      Call(SCI_RELEASEDOCUMENT, 0, LPARAM(Value));
  end;
  UpdateLineNumbersWidth; { The line count of the new document can differ }
end;

procedure TScintEdit.SetEmptySelection;
{ Make the main selection empty and removes additional selections without
  scrolling the caret into view }
begin
  Call(SCI_SETEMPTYSELECTION, GetCaretPosition, 0);
end;

procedure TScintEdit.SetEmptySelections;
{ Makes all selections empty without scrolling the caret into view }
begin
  for var Selection := 0 to SelectionCount-1 do begin
    SelectionAnchorPosition[Selection] := SelectionCaretPosition[Selection];
    SelectionAnchorVirtualSpace[Selection] := SelectionCaretVirtualSpace[Selection];
  end;
end;

procedure TScintEdit.SetFillSelectionToEdge(const Value: Boolean);
begin
  if FFillSelectionToEdge <> Value then begin
    FFillSelectionToEdge := Value;
    ApplyOptions;
  end;
end;

procedure TScintEdit.SetFoldFlags(const Value: TScintFoldFlags);
begin
  var Flags := 0;
  if sffLineBeforeExpanded in Value then
    Flags := Flags or SC_FOLDFLAG_LINEBEFORE_EXPANDED;
  if sffLineBeforeContracted in Value then
    Flags := Flags or SC_FOLDFLAG_LINEBEFORE_CONTRACTED;
  if sffLineAfterExpanded in Value then
    Flags := Flags or SC_FOLDFLAG_LINEAFTER_EXPANDED;
  if sffLineAfterContracted in Value then
    Flags := Flags or SC_FOLDFLAG_LINEAFTER_CONTRACTED;

  if sffLevelNumbers in Value then
    Flags := Flags or SC_FOLDFLAG_LEVELNUMBERS
  else if sffLineState in Value then
    Flags := Flags or SC_FOLDFLAG_LINESTATE;

  Call(SCI_SETFOLDFLAGS, Flags, 0);

  var FoldLevelNumbersOrLineState := Value * [sffLevelNumbers, sffLineState] <> [];
  if FoldLevelNumbersOrLineState <> FFoldLevelNumbersOrLineState then begin
    FFoldLevelNumbersOrLineState := FoldLevelNumbersOrLineState;
    UpdateLineNumbersWidth;
  end;
end;

procedure TScintEdit.SetFontQuality(const Value: TScintFontQuality);
const
  FontQualities: array[TScintFontQuality] of Integer = (SC_EFF_QUALITY_DEFAULT,
    SC_EFF_QUALITY_NON_ANTIALIASED, SC_EFF_QUALITY_ANTIALIASED,
    SC_EFF_QUALITY_LCD_OPTIMIZED);
begin
  Call(SCI_SETFONTQUALITY, FontQualities[Value], 0);
end;

procedure TScintEdit.SetHorizontalScrollBar(const Value: Boolean);
begin
  Call(SCI_SETHSCROLLBAR, Ord(Value), 0);
end;

procedure TScintEdit.SetIndicators(const StartPos, EndPos: Integer;
  const IndicatorNumber: TScintIndicatorNumber; const Value: Boolean);
begin
  CheckPosRange(StartPos, EndPos);
  Call(SCI_SETINDICATORCURRENT, IndicatorNumber, 0);
  if Value then begin
    Call(SCI_SETINDICATORVALUE, 1, 0);
    Call(SCI_INDICATORFILLRANGE, StartPos, EndPos - StartPos);
  end else
    Call(SCI_INDICATORCLEARRANGE, StartPos, EndPos - StartPos);
end;

procedure TScintEdit.SetIndicatorStyle(const IndicatorNumber: TScintIndicatorNumber;
  const Value: TScintIndicatorStyle);
const
  IndicatorStyles: array[TScintIndicatorStyle] of Integer = (INDIC_PLAIN,
    INDIC_SQUIGGLE, INDIC_TT, INDIC_DIAGONAL, INDIC_STRIKE, INDIC_HIDDEN, INDIC_BOX,
    INDIC_ROUNDBOX, INDIC_STRAIGHTBOX, INDIC_DASH, INDIC_DOTS, INDIC_SQUIGGLELOW,
    INDIC_DOTBOX, INDIC_SQUIGGLEPIXMAP, INDIC_COMPOSITIONTHICK, INDIC_COMPOSITIONTHIN,
    INDIC_FULLBOX, INDIC_TEXTFORE, INDIC_POINT, INDIC_POINTCHARACTER, INDIC_GRADIENT,
    INDIC_GRADIENTCENTRE, INDIC_POINT_TOP);
begin
  Call(SCI_INDICSETSTYLE, IndicatorNumber, IndicatorStyles[Value]);
end;

procedure TScintEdit.SetLineIndentation(const Line, Indentation: Integer);
begin
  FLines.CheckIndexRange(Line);
  Call(SCI_SETLINEINDENTATION, Line, Indentation);
end;

procedure TScintEdit.SetIndentationGuides(const Value: TScintIndentationGuides);
begin
  if FIndentationGuides <> Value then begin
    FIndentationGuides := Value;
    ApplyOptions;
  end;
end;

procedure TScintEdit.SetLeftBlankMarginWidth(const Value: Integer);
begin
  Call(SCI_SETMARGINLEFT, 0, Value);
end;

procedure TScintEdit.SetLineNumbers(const Value: Boolean);
begin
  if FLineNumbers <> Value then begin
    FLineNumbers := Value;
    UpdateLineNumbersWidth;
  end;
end;

procedure TScintEdit.SetMainSelection(const Value: Integer);
begin
  Call(SCI_SETMAINSELECTION, Value, 0);
end;

procedure TScintEdit.SetMainSelText(const Value: String);
begin
  SetRawMainSelText(ConvertStringToRawString(Value));
end;

procedure TScintEdit.SetMarginType(const Margin: Integer; const Value: TScintMarginType);
const
  MarginTypes: array[TScintMarginType] of Integer = (SC_MARGIN_SYMBOL,
    SC_MARGIN_NUMBER, SC_MARGIN_BACK, SC_MARGIN_FORE, SC_MARGIN_TEXT,
    SC_MARGIN_RTEXT, SC_MARGIN_COLOUR);
begin
  Call(SCI_SETMARGINTYPEN, Margin, MarginTypes[Value]);
end;

procedure TScintEdit.SetMarginWidth(const Margin, Value: Integer);
begin
  Call(SCI_SETMARGINWIDTHN, Margin, Value);
end;

procedure TScintEdit.SetMarkerSymbol(const Marker: TScintMarkerNumber;
  const Value: TScintMarkerSymbol);
const
  MarkerSymbols: array[TScintMarkerSymbol] of Integer = (SC_MARK_CIRCLE,
    SC_MARK_ROUNDRECT, SC_MARK_ARROW, SC_MARK_SMALLRECT, SC_MARK_SHORTARROW,
    SC_MARK_EMPTY, SC_MARK_ARROWDOWN, SC_MARK_MINUS, SC_MARK_PLUS, SC_MARK_VLINE,
    SC_MARK_LCORNER, SC_MARK_TCORNER, SC_MARK_BOXPLUS, SC_MARK_BOXPLUSCONNECTED,
    SC_MARK_BOXMINUS, SC_MARK_BOXMINUSCONNECTED, SC_MARK_LCORNERCURVE,
    SC_MARK_TCORNERCURVE, SC_MARK_CIRCLEPLUS, SC_MARK_CIRCLEPLUSCONNECTED,
    SC_MARK_CIRCLEMINUS, SC_MARK_CIRCLEMINUSCONNECTED, SC_MARK_BACKGROUND,
    SC_MARK_DOTDOTDOT, SC_MARK_ARROWS, SC_MARK_PIXMAP, SC_MARK_FULLRECT,
    SC_MARK_LEFTRECT, SC_MARK_AVAILABLE, SC_MARK_UNDERLINE, SC_MARK_RGBAIMAGE,
    SC_MARK_BOOKMARK, SC_MARK_VERTICALBOOKMARK, SC_MARK_BAR, SC_MARK_BACKFORE);
begin
  Call(SCI_MARKERDEFINE, Marker, MarkerSymbols[Value]);
end;

procedure TScintEdit.SetRawMainSelText(const Value: TScintRawString);
begin
  ReplaceRawMainSelText(Value, srmMinimal);
end;

procedure TScintEdit.SetRawSelText(const Value: TScintRawString);
{ Replaces the main selection's text and *clears* additional selections }
begin
  Call(SCI_REPLACESEL, 0, Value);
end;

procedure TScintEdit.SetRawText(const Value: TScintRawString);
begin
  { Workaround: Without this call, if the caret is on line 0 and out in
    virtual space, it'll remain in virtual space after the replacement }
  Call(SCI_CLEARSELECTIONS, 0, 0);
  { Using ReplaceRawTextRange instead of SCI_SETTEXT for embedded null support }
  ReplaceRawTextRange(0, GetRawTextLength, Value);
  ChooseCaretX;
end;

procedure TScintEdit.SetReadOnly(const Value: Boolean);
begin
  Call(SCI_SETREADONLY, Ord(Value), 0);
end;

procedure TScintEdit.SetRightBlankMarginWidth(const Value: Integer);
begin
  Call(SCI_SETMARGINRIGHT, 0, Value);
end;

procedure TScintEdit.SetSavePoint;
begin
  if FForceModified then begin
    FForceModified := False;
    if Assigned(FOnModifiedChange) then
      FOnModifiedChange(Self);
  end;
  Call(SCI_SETSAVEPOINT, 0, 0);
end;

procedure TScintEdit.SetScrollWidth(const Value: Integer);
begin
  Call(SCI_SETSCROLLWIDTH, Value, 0);
end;

procedure TScintEdit.SetSelection(const Value: TScintRange);
{ Sets the main selection and removes additional selections. Very similar
  to SetSingleSelection, not sure why both messages exist and are slightly
  different }
begin
  Call(SCI_SETSEL, Value.StartPos, Value.EndPos);
end;

procedure TScintEdit.SetSelectionAnchorPosition(Selection: Integer;
  const Value: Integer);
{ Also sets anchors's virtual space to 0 }
begin
  Call(SCI_SETSELECTIONNANCHOR, Selection, Value);
end;

procedure TScintEdit.SetSelectionAnchorVirtualSpace(Selection: Integer;
  const Value: Integer);
begin
  Call(SCI_SETSELECTIONNANCHORVIRTUALSPACE, Selection, Value);
end;

procedure TScintEdit.SetSelectionCaretPosition(Selection: Integer;
  const Value: Integer);
{ Also sets caret's virtual space to 0 }
begin
  Call(SCI_SETSELECTIONNCARET, Selection, Value);
end;

procedure TScintEdit.SetSelectionCaretVirtualSpace(Selection: Integer;
  const Value: Integer);
begin
  Call(SCI_SETSELECTIONNCARETVIRTUALSPACE, Selection, Value);
end;

procedure TScintEdit.SetSelectionMode(const Value: TScintSelectionMode);
begin
  var Mode: Integer;
  if Value = ssmStream then
    Mode := SC_SEL_STREAM
  else if Value = ssmRectangular then
    Mode := SC_SEL_RECTANGLE
  else if Value = ssmLines then
    Mode := SC_SEL_LINES
  else
    Mode := SC_SEL_THIN;
  { Note this uses *CHANGE* and not *SET* }
  Call(SCI_CHANGESELECTIONMODE, Mode, 0);
end;

procedure TScintEdit.SetSelText(const Value: String);
begin
  SetRawSelText(ConvertStringToRawString(Value));
end;

procedure TScintEdit.SetSingleSelection(const CaretPos, AnchorPos: Integer);
{ Sets the main selection and removes additional selections without scrolling
  the caret into view }
begin
  Call(SCI_SETSELECTION, CaretPos, AnchorPos);
end;

procedure TScintEdit.SetStyler(const Value: TScintCustomStyler);
begin
  if FStyler <> Value then begin
    if Assigned(Value) then
      Value.FreeNotification(Self);
    FStyler := Value;
    if HandleAllocated then begin
      Call(SCI_CLEARDOCUMENTSTYLE, 0, 0);
      Call(SCI_STARTSTYLING, 0, 0);
      UpdateStyleAttributes;
      UpdateLineNumbersWidth;
    end;
  end;
end;

procedure TScintEdit.SetTabMinimumWidth(const Value: Integer);
begin
  Call(SCI_SETTABMINIMUMWIDTH, Value, 0);
end;

procedure TScintEdit.SetTabWidth(const Value: Integer);
begin
  if (FTabWidth <> Value) and (Value > 0) and (Value < 100) then begin
    FTabWidth := Value;
    ApplyOptions;
  end;
end;

procedure TScintEdit.SetTarget(const StartPos, EndPos: Integer);
begin
  Call(SCI_SETTARGETSTART, StartPos, 0);
  Call(SCI_SETTARGETEND, EndPos, 0);
end;

procedure TScintEdit.SetTopLine(const Value: Integer);
begin
  Call(SCI_SETFIRSTVISIBLELINE, Value, 0);
end;

procedure TScintEdit.SetUndoSelectionHistory(const Value: Boolean);
begin
  if Value then
    Call(SCI_SETUNDOSELECTIONHISTORY, SC_UNDO_SELECTION_HISTORY_ENABLED, 0)
  else
    Call(SCI_SETUNDOSELECTIONHISTORY, SC_UNDO_SELECTION_HISTORY_DISABLED, 0);
end;

procedure TScintEdit.SetUseStyleAttributes(const Value: Boolean);
begin
  if FUseStyleAttributes <> Value then begin
    FUseStyleAttributes := Value;
    UpdateStyleAttributes;
  end;
end;

procedure TScintEdit.SetUseTabCharacter(const Value: Boolean);
begin
  if FUseTabCharacter <> Value then begin
    FUseTabCharacter := Value;
    ApplyOptions;
  end;
end;

procedure TScintEdit.SetVerticalScrollBar(const Value: Boolean);
begin
  Call(SCI_SETVSCROLLBAR, Ord(Value), 0);
end;

procedure TScintEdit.SetVirtualSpaceOptions(const Value: TScintVirtualSpaceOptions);
begin
  if FVirtualSpaceOptions <> Value then begin
    FVirtualSpaceOptions := Value;
    ApplyOptions;
  end;
end;

procedure TScintEdit.SetWordChars(const S: AnsiString);
begin
  FWordChars := S;
  Call(SCI_SETWORDCHARS, 0, S);
end;

procedure TScintEdit.SetWordWrap(const Value: Boolean);
begin
  if FWordWrap <> Value then begin
    FWordWrap := Value;
    ApplyOptions;
  end;
end;

procedure TScintEdit.SetXOffset(const Value: Integer);
begin
  Call(SCI_SETXOFFSET, Value, 0);
end;

procedure TScintEdit.SetZoom(const Value: Integer);
begin
  Call(SCI_SETZOOM, Value, 0);
end;

procedure TScintEdit.ShowAutoComplete(const CharsEntered: Integer;
  const WordList: AnsiString);
begin
  Call(SCI_AUTOCSHOW, CharsEntered, WordList);
end;

procedure TScintEdit.ShowCallTip(const Pos: Integer;
  const Definition: AnsiString);
begin
  Call(SCI_CALLTIPSHOW, Pos, Definition);
end;

procedure TScintEdit.ShowLines(const StartLine, EndLine: Integer);
{ Does nothing if EndLine is before StartLine }
begin
  Call(SCI_SHOWLINES, StartLine, EndLine);
end;

procedure TScintEdit.StyleNeeded(const EndPos: Integer);

  function CalcCaretIndex(const FirstLine, LastLine: Integer): Integer;
  var
    CaretPos, StartPos, EndPos: Integer;
  begin
    Result := 0;
    if FReportCaretPositionToStyler then begin
      CaretPos := GetCaretPosition;
      StartPos := GetPositionFromLine(FirstLine);
      EndPos := GetLineEndPosition(LastLine);
      if (CaretPos >= StartPos) and (CaretPos <= EndPos) then
        Result := CaretPos - StartPos + 1;
    end;
  end;

  procedure MaskDoubleByteCharacters(var S: TScintRawString);
  var
    Len, I: Integer;
  begin
    { This replaces all lead and trail bytes in S with #$80 and #$81 to
      ensure that stylers do not mistake trail bytes for single-byte ASCII
      characters (e.g. #131'A' is a valid combination on CP 932). }
    if not FEffectiveCodePageDBCS then
      Exit;
    Len := Length(S);
    I := 1;
    while I <= Len do begin
      if S[I] in FLeadBytes then begin
        S[I] := #$80;
        if I < Len then begin
          Inc(I);
          S[I] := #$81;
        end;
      end;
      Inc(I);
    end;
  end;

  function LineSpans(const Line: Integer): Boolean;
  var
    S: TScintRawString;
  begin
    S := FLines.RawLines[Line];
    MaskDoubleByteCharacters(S);
    Result := FStyler.LineTextSpans(S);
  end;

  function StyleLine(const FirstLine: Integer; const StartStylingPos: Integer): Integer;
  begin
    { Find final line in series of spanned lines }
    var LastLine := FirstLine;
    while (LastLine < Lines.Count - 1) and LineSpans(LastLine) do
      Inc(LastLine);

    { We don't pass line endings to the styler, because when the style of a
      line ending changes, Scintilla assumes it must be a 'hanging' style and
      immediately repaints all subsequent lines. (To see this in the IS IDE,
      insert and remove a ';' character before a [Setup] directive, i.e.
      toggle comment styling.) }

    FStyler.FFirstLine := FirstLine;
    FStyler.FCaretIndex := CalcCaretIndex(FirstLine, LastLine);
    FStyler.FCurIndex := 1;
    FStyler.FStyleStartIndex := 1;
    FStyler.FLineState := 0;
    if FirstLine > 0 then
      FStyler.FLineState := FLines.GetState(FirstLine-1);
    FStyler.FText := GetRawTextRange(GetPositionFromLine(FirstLine),
      GetLineEndPosition(LastLine));
    MaskDoubleByteCharacters(FStyler.FText);
    FStyler.FTextLen := Length(FStyler.FText);
    FStyler.FStyleStr := StringOfChar(AnsiChar(0), FStyler.FTextLen +
      FLines.GetLineEndingLength(LastLine));

    var PreviousLineState := FStyler.LineState;

    FStyler.StyleNeeded;

    var N := Length(FStyler.FStyleStr);
    if N > 0 then begin
      var HadStyleByteIndicators := False;

      { Apply style byte indicators. Add first as INDICATOR_CONTAINER and so on. }
      for var Indicator := 0 to High(TScintStyleByteIndicatorNumber) do begin
        var PrevI := 1;
        var PrevValue := Indicator in TScintStyleByteIndicatorNumbers(Byte(Ord(FStyler.FStyleStr[1]) shr StyleNumberBits));
        for var CurI := 2 to N do begin
          var CurValue := Indicator in TScintStyleByteIndicatorNumbers(Byte(Ord(FStyler.FStyleStr[CurI]) shr StyleNumberBits));
          if CurValue <> PrevValue then begin
            SetIndicators(StartStylingPos+PrevI-1, StartStylingPos+CurI-1, TScintIndicatorNumber(Ord(Indicator)+INDICATOR_CONTAINER), PrevValue);
            HadStyleByteIndicators := HadStyleByteIndicators or PrevValue;
            PrevI := CurI;
            PrevValue := CurValue;
          end;
        end;
        SetIndicators(StartStylingPos+PrevI-1, StartStylingPos+N, TScintIndicatorNumber(Ord(Indicator)+INDICATOR_CONTAINER), PrevValue);
        HadStyleByteIndicators := HadStyleByteIndicators or PrevValue;
      end;

      { Apply styles after removing any style byte indicators }
      if HadStyleByteIndicators then
        for var I := 1 to N do
          FStyler.FStyleStr[I] := AnsiChar(Ord(FStyler.FStyleStr[I]) and StyleNumberMask);
      Call(SCI_SETSTYLINGEX, Length(FStyler.FStyleStr), FStyler.FStyleStr);

      FStyler.FStyleStr := '';
      FStyler.FText := '';
    end;

    { Get fold level }

    var LineState := FStyler.LineState;
    var FoldLevel: Integer;
    var EnableFoldHeaderOnPrevious: Boolean;

    FStyler.GetFoldLevel(LineState, PreviousLineState, FoldLevel, EnableFoldHeaderOnPrevious);

    Inc(FoldLevel, SC_FOLDLEVELBASE);

    { Apply line state and fold level }

    for var I := FirstLine to LastLine do begin
      var OldState := FLines.GetState(I);
      if FStyler.FLineState <> OldState then
        Call(SCI_SETLINESTATE, I, FStyler.FLineState);
      var OldLevel := Call(SCI_GETFOLDLEVEL, I, 0);
      var NewLevel := FoldLevel;
      { The span's last line keeps its header flag: removing it would expand the
        line if it's contracted. Styling the line after it sets or removes the
        flag, see below, so until then the flag can be outdated. The document's
        last line has no line after it. A level change also removes it: Scintilla
        then expands using the old level. Removing it later would expand using
        the new level, which can leave lines hidden. }
      if (I = LastLine) and (LastLine < Lines.Count - 1) and
         ((OldLevel and SC_FOLDLEVELNUMBERMASK) = FoldLevel) then
        NewLevel := NewLevel or (OldLevel and SC_FOLDLEVELHEADERFLAG);
      { Setting SC_FOLDLEVELWHITEFLAG on empty lines causes a problem: when
        Scintilla auto expands a contracted section (for example after removing ']'
        from a section header) all the empty lines stay invisible, even any which
        are in the middle of the section. See https://sourceforge.net/p/scintilla/bugs/2442/ }
      //if FLines.GetRawLineLength(I) = 0 then
      //  NewLevel := NewLevel or SC_FOLDLEVELWHITEFLAG;
      if NewLevel <> OldLevel then
        Call(SCI_SETFOLDLEVEL, I, NewLevel);
    end;

    { Retroactively set or remove header on previous line. Must be
      *after* the loop above. Not sure why. Problem reproduction: move code above
      the loop, run it, open Debug.iss, change [Setup] to [Set up] and notice
      styling of the [Languages] section below it is now broken. If you turn on
      sffLevelNumbers you will also see that the first entry in that section got
      a header flag. }

    if FirstLine > 0 then begin
      var PreviousLine := FirstLine-1;
      var OldLevel := Call(SCI_GETFOLDLEVEL, PreviousLine, 0);
      var NewLevel := OldLevel and not SC_FOLDLEVELHEADERFLAG;
      if EnableFoldHeaderOnPrevious then
        NewLevel := NewLevel or SC_FOLDLEVELHEADERFLAG;
      if NewLevel <> OldLevel then
        Call(SCI_SETFOLDLEVEL, PreviousLine, NewLevel);
    end;

    Result := LastLine;
  end;

  procedure DefaultStyleLine(const Line: Integer);
  var
    StyleStr: AnsiString;
  begin
    { Note: Using SCI_SETSTYLINGEX because it only redraws the part of the
      range that changed, whereas SCI_SETSTYLING redraws the entire range. }
    StyleStr := StringOfChar(AnsiChar(0), FLines.GetRawLineLengthWithEnding(Line));
    Call(SCI_SETSTYLINGEX, Length(StyleStr), StyleStr);
  end;

var
  StartPos, StartLine, EndLine, Line: Integer;
begin
  StartPos := Call(SCI_GETENDSTYLED, 0, 0);
  StartLine := GetLineFromPosition(StartPos);
  { EndPos (always?) points to the position *after* the last character of the
    last line needing styling (usually an LF), so subtract 1 to avoid
    restyling one extra line unnecessarily.
    But don't do this if we're being asked to style all the way to the end.
    When the document's last line is empty, 'EndPos - 1' will point to the
    line preceding the last line, so StyleLine() will never be called on the
    last line, and it will never be assigned a LINESTATE. This causes IS's
    autocompletion to think the last line's section is scNone. }
  if EndPos < GetRawTextLength then
    EndLine := GetLineFromPosition(EndPos - 1)
  else
    EndLine := GetLineFromPosition(EndPos);

  //outputdebugstring('-----');
  //outputdebugstring(pchar(format('StyleNeeded poses: %d, %d', [StartPos, EndPos])));
  //outputdebugstring(pchar(format('StyleNeeded lines: %d, %d', [StartLine, EndLine])));

  { If StartLine is within a series of spanned lines, back up }
  if Assigned(FStyler) then
    while (StartLine > 0) and (LineSpans(StartLine - 1)) do
      Dec(StartLine);

  Line := StartLine;
  while Line <= EndLine do begin
    var StartStylingPos := GetPositionFromLine(Line);
    Call(SCI_STARTSTYLING, StartStylingPos, 0);
    if Assigned(FStyler) then
      Line := StyleLine(Line, StartStylingPos)
    else
      DefaultStyleLine(Line);
    Inc(Line);
  end;
end;

procedure TScintEdit.SysColorChange(const Message: TMessage);
begin
  ForwardMessage(Message);
end;

function TScintEdit.TestRawRegularExpression(const S: TScintRawString): Boolean;
{ Example invalid regular expression: ( }
begin
  Call(SCI_SETTARGETRANGE, 0, 0);
  Call(SCI_SETSEARCHFLAGS, GetSearchFlags([sfoRegEx]), 0);
  var WarnStatus: Integer;
  var Res := Call(SCI_SEARCHINTARGET, Length(S), S, WarnStatus);
  Result := not ((Res = -1) and (WarnStatus = SC_STATUS_WARN_REGEX));
end;

function TScintEdit.TestRegularExpression(const S: String): Boolean;
begin
  Result := TestRawRegularExpression(ConvertStringToRawString(S));
end;

procedure TScintEdit.Undo;
begin
  Call(SCI_UNDO, 0, 0);
end;

procedure TScintEdit.UpdateCodePage;

  procedure InitLeadBytes;
  var
    Info: TCPInfo;
    I: Integer;
    J: Byte;
  begin
    FLeadBytes := [];
    if FEffectiveCodePageDBCS and GetCPInfo(FEffectiveCodePage, Info) then begin
      I := 0;
      while (I < MAX_LEADBYTES) and ((Info.LeadByte[I] or Info.LeadByte[I+1]) <> 0) do begin
        for J := Info.LeadByte[I] to Info.LeadByte[I+1] do
          Include(FLeadBytes, AnsiChar(J));
        Inc(I, 2);
      end;
    end;
  end;

begin
  if HandleAllocated then begin
    { To Scintilla, code page 0 does not mean the current ANSI code page, but
      an unspecified single byte code page. So that DBCS support is properly
      enabled when running on a DBCS ANSI code page, replace 0 with GetACP. }
    var CP := FCodePage;
    if CP = 0 then
      CP := Word(GetACP);
    Call(SCI_SETCODEPAGE, CP, 0);

    { Scintilla ignores attempts to set a code page it has no special support
      for. But the editor could currently be set for UTF-8 or DBCS, so get it
      out of that mode by setting the code page to 0 (a value it does
      recognize). }
    if Call(SCI_GETCODEPAGE, 0, 0) <> CP then
      Call(SCI_SETCODEPAGE, 0, 0);

    FEffectiveCodePage := Word(Call(SCI_GETCODEPAGE, 0, 0));
    FEffectiveCodePageDBCS := (FEffectiveCodePage <> 0) and
      (FEffectiveCodePage <> SC_CP_UTF8);
    InitLeadBytes;
  end;
end;

procedure TScintEdit.UpdateLineNumbersWidth;
var
  LineCount, PixelWidth: Integer;
  Nines: String;
begin
  if not HandleAllocated then
    Exit;

  if FLineNumbers or FFoldLevelNumbersOrLineState then begin
    { Note: Based on SciTE's SciTEBase::SetLineNumberWidth. }

    if FFoldLevelNumbersOrLineState then
      Nines := StringOfChar('9', 12)
    else begin
      LineCount := Call(SCI_GETLINECOUNT, 0, 0);

      Nines := '9';
      while LineCount >= 10 do begin
        LineCount := LineCount div 10;
        Nines := Nines + '9';
      end;
    end;

    PixelWidth := 4 + GetTextWidth(STYLE_LINENUMBER, AnsiString(Nines));
  end else
    PixelWidth := 0;
  
  if Call(SCI_GETMARGINWIDTHN, 0, 0) <> PixelWidth then begin
    Call(SCI_SETMARGINWIDTHN, 0, PixelWidth);
    if Assigned(FOnLineNumbersWidthChange) then
      FOnLineNumbersWidthChange(Self);
  end;
end;

procedure TScintEdit.UpdateScrollBars;
{ Scintilla skips scrollbar updates while its window is hidden, so call this
  procedure after showing it }
begin
  if GetWindowLong(Handle, GWL_STYLE) and WS_VISIBLE = 0 then
    Error('UpdateScrollBars: Window is hidden'); { Windows makes a hidden window visible on WM_SETREDRAW }
  SendMessage(Handle, WM_SETREDRAW, 1, 0); { Makes Scintilla update the range and position of both scrollbars }
end;

procedure TScintEdit.UpdateStyleAttributes;
var
  DefaultAttr: TScintStyleAttributes; 

  procedure SetStyleAttr(const StyleNumber: Integer;
    const Attr: TScintStyleAttributes; const Force: Boolean);
  begin
    if Force or (Attr.FontName <> DefaultAttr.FontName) then
      Call(SCI_STYLESETFONT, StyleNumber, UTF8String(Attr.FontName));
    if Force or (Attr.FontSize <> DefaultAttr.FontSize) then begin
      { Note: Scintilla doesn't support negative point sizes like the VCL }
      Call(SCI_STYLESETSIZE, StyleNumber, Abs(Attr.FontSize));
    end;
    if Force or (Attr.FontCharset <> DefaultAttr.FontCharset) then
      Call(SCI_STYLESETCHARACTERSET, StyleNumber, Attr.FontCharset);
    if Force or (Attr.FontStyle <> DefaultAttr.FontStyle) then begin
      Call(SCI_STYLESETBOLD, StyleNumber, Ord(fsBold in Attr.FontStyle));
      Call(SCI_STYLESETITALIC, StyleNumber, Ord(fsItalic in Attr.FontStyle));
      Call(SCI_STYLESETUNDERLINE, StyleNumber, Ord(fsUnderline in Attr.FontStyle));
    end;
    if Force or (Attr.ForeColor <> DefaultAttr.ForeColor) then
      Call(SCI_STYLESETFORE, StyleNumber, ColorToRGB(Attr.ForeColor));
    if Force or (Attr.BackColor <> DefaultAttr.BackColor) then
      Call(SCI_STYLESETBACK, StyleNumber, ColorToRGB(Attr.BackColor));
  end;

  procedure SetStyleAttrFromStyler(const StyleNumber: Integer);
  var
    Attr: TScintStyleAttributes;
  begin
    Attr := DefaultAttr;
    FStyler.GetStyleAttributes(StyleNumber, Attr);
    SetStyleAttr(StyleNumber, Attr, False);
  end;

var
  I: Integer;
begin
  if not HandleAllocated then
    Exit;

  Call(SCI_SETCARETFORE, ColorToRGB(Font.Color), 0);

  DefaultAttr.FontName := Font.Name;
  DefaultAttr.FontSize := Font.Size;
  DefaultAttr.FontStyle := Font.Style;
  DefaultAttr.FontCharset := Font.Charset;
  DefaultAttr.ForeColor := Font.Color;
  DefaultAttr.BackColor := Color;

  Call(SCI_STYLERESETDEFAULT, 0, 0);
  SetStyleAttr(STYLE_DEFAULT, DefaultAttr, True);
  Call(SCI_STYLECLEARALL, 0, 0);

  if Assigned(FStyler) then begin
    if FUseStyleAttributes then begin
      for I := 0 to StyleNumbers-1 do
        SetStyleAttrFromStyler(I);
      SetStyleAttrFromStyler(STYLE_BRACEBAD);
      SetStyleAttrFromStyler(STYLE_BRACELIGHT);
      SetStyleAttrFromStyler(STYLE_INDENTGUIDE);
    end;
    SetStyleAttrFromStyler(STYLE_LINENUMBER);
  end;

  if (AutoCompleteFontName <> '') or (AutoCompleteFontSize > 0) then begin
    if AutoCompleteFontName <> '' then
      DefaultAttr.FontName := AutoCompleteFontName;
    if AutoCompleteFontSize > 0 then
      DefaultAttr.FontSize := AutoCompleteFontSize;
    DefaultAttr.FontStyle := [];
    { Note: Scintilla doesn't actually use the colors set here }
    DefaultAttr.ForeColor := clWindowText;
    DefaultAttr.BackColor := clWindow;
    if FAutoCompleteStyle = 0 then
      FAutoCompleteStyle := Call(SCI_ALLOCATEEXTENDEDSTYLES, 1, 0);
    SetStyleAttr(FAutoCompleteStyle, DefaultAttr, True);
    Call(SCI_AUTOCSETSTYLE, FAutoCompleteStyle, 0);
  end else
    Call(SCI_AUTOCSETSTYLE, STYLE_DEFAULT, 0);
end;

function TScintEdit.WordAtCaret: String;
begin
  var Range := WordAtCaretRange;
  Result := GetTextRange(Range.StartPos, Range.EndPos);
end;

function TScintEdit.WordAtCaretRange: TScintRange;
begin
  var Pos := GetCaretPosition;
  Result.StartPos := GetWordStartPosition(Pos, True);
  Result.EndPos := GetWordEndPosition(Pos, True);
end;

procedure TScintEdit.ZoomIn;
begin
  Call(SCI_ZOOMIN, 0, 0);
end;

procedure TScintEdit.ZoomOut;
begin
  Call(SCI_ZOOMOUT, 0, 0);
end;

procedure TScintEdit.CMColorChanged(var Message: TMessage);
begin
  inherited;
  UpdateStyleAttributes;
end;

procedure TScintEdit.CMFontChanged(var Message: TMessage);
begin
  inherited;
  UpdateStyleAttributes;
  UpdateLineNumbersWidth;
end;

procedure TScintEdit.CMHintShow(var Message: TCMHintShow);
begin
  inherited;
  if Assigned(FOnHintShow) then
    FOnHintShow(Self, Message.HintInfo^);
end;

procedure TScintEdit.CMSysColorChange(var Message: TMessage);
begin
  inherited;
  UpdateStyleAttributes;
end;

procedure TScintEdit.CNNotify(var Message: TWMNotify);
begin
  Notify(PSCNotification(Message.NMHdr)^);
end;

procedure TScintEdit.WMDestroy(var Message: TWMDestroy);
begin
  FDirectPtr := nil;
  FDirectStatusFunction := nil;
  FAutoCompleteStyle := 0;
  inherited;
end;

procedure TScintEdit.DpiChanged(const Message: TMessage);
begin
  ForwardMessage(Message);
  UpdateLineNumbersWidth;
end;

procedure TScintEdit.WMDropFiles(var Message: TWMDropFiles);
var
  FileList: TStringList;
  P: TPoint;
begin
  FileList := nil;
  try
    if FAcceptDroppedFiles and Assigned(FOnDropFiles) then begin
      FileList := TStringList.Create;
      const NumFiles = DragQueryFile(Message.Drop, UINT(-1), nil, 0);
      if NumFiles > 0 then
        for var I := 0 to NumFiles-1 do begin
          const Len = DragQueryFile(Message.Drop, I, nil, 0);
          if Len > 0 then begin
            var Filename: String;
            SetLength(Filename, Len);
            const Copied = DragQueryFile(Message.Drop, I, PChar(Filename), Len + 1);
            if Copied > 0 then begin
              SetLength(Filename, Copied);
              FileList.Add(Filename);
            end;
          end;
        end;

      if FileList.Count > 0 then begin
        if not DragQueryPoint(Message.Drop, P) then begin
          P.X := -1;
          P.Y := -1;
        end;
        FOnDropFiles(Self, P.X, P.Y, FileList);
      end;
    end;
  finally
    FileList.Free;
    DragFinish(Message.Drop);
    Message.Drop := 0;
  end;
end;

procedure TScintEdit.WMEraseBkgnd(var Message: TMessage);
begin
  { Bypass the VCL's WM_ERASEBKGND handler; it causes flicker when selecting +
    scrolling downward using the mouse }
  Message.Result := CallWindowProc(DefWndProc, Handle, Message.Msg,
    Message.WParam, Message.LParam);
end;

procedure TScintEdit.WMGetDlgCode(var Message: TWMGetDlgCode);
begin
  inherited;
  Message.Result := Message.Result or (DLGC_WANTARROWS or DLGC_WANTTAB);
end;

procedure TScintEdit.WMMouseWheel(var Message: TMessage);
begin
  { Bypass TControl's broken WM_MOUSEWHEEL handler: it translates WParamLo
    from a combination of MK_* values to a TShiftState -- which is only
    meaningful to the VCL -- but it doesn't restore the original value before
    passing an unhandled WM_MOUSEWHEEL message up to DefWndProc. This causes
    Scintilla to see Ctrl+wheel as Shift+wheel, breaking zoom. (Observed on
    Delphi 2009 and still needed in Delphi 11.3.) }
  Message.Result := CallWindowProc(DefWndProc, Handle, Message.Msg,
    Message.WParam, Message.LParam);
end;

procedure TScintEdit.SettingChange(const Message: TMessage);
begin
  ForwardMessage(Message);
end;

{ TScintEditStrings }

procedure TScintEditStrings.CheckIndexRange(const Index: Integer);
begin
  if (Index < 0) or (Index >= GetCount) then
    Error(SListIndexError, Index);
end;

procedure TScintEditStrings.CheckIndexRangePlusOne(const Index: Integer);
begin
  if (Index < 0) or (Index > GetCount) then
    Error(SListIndexError, Index);
end;

procedure TScintEditStrings.Clear;
begin
  FEdit.SetRawText('');
end;

procedure TScintEditStrings.Delete(Index: Integer);
var
  StartPos, EndPos: Integer;
begin
  CheckIndexRange(Index);
  if (Index > 0) and (Index = GetCount - 1) then
    StartPos := FEdit.GetLineEndPosition(Index - 1)
  else
    StartPos := FEdit.GetPositionFromLine(Index);
  EndPos := FEdit.GetPositionFromLine(Index + 1);
  FEdit.ReplaceRawTextRange(StartPos, EndPos, '');
end;

function TScintEditStrings.Get(Index: Integer): String;
begin
  Result := FEdit.ConvertRawStringToString(GetRawLine(Index));
end;

function TScintEditStrings.GetCount: Integer;
begin
  Result := FEdit.Call(SCI_GETLINECOUNT, 0, 0);
end;

function TScintEditStrings.GetLineEndingLength(const Index: Integer): Integer;
var
  StartPos, EndPos: Integer;
begin
  CheckIndexRange(Index);
  StartPos := FEdit.GetLineEndPosition(Index);
  EndPos := FEdit.GetPositionFromLine(Index + 1);
  Result := EndPos - StartPos;
end;

function TScintEditStrings.GetRawLine(Index: Integer): TScintRawString;
var
  StartPos, EndPos: Integer;
begin
  CheckIndexRange(Index);
  StartPos := FEdit.GetPositionFromLine(Index);
  EndPos := FEdit.GetLineEndPosition(Index);
  Result := FEdit.GetRawTextRange(StartPos, EndPos);
end;

function TScintEditStrings.GetRawLineLength(Index: Integer): Integer;
var
  StartPos, EndPos: Integer;
begin
  CheckIndexRange(Index);
  StartPos := FEdit.GetPositionFromLine(Index);
  EndPos := FEdit.GetLineEndPosition(Index);
  Result := EndPos - StartPos;
end;

function TScintEditStrings.GetRawLineLengthWithEnding(Index: Integer): Integer;
var
  StartPos, EndPos: Integer;
begin
  CheckIndexRange(Index);
  StartPos := FEdit.GetPositionFromLine(Index);
  EndPos := FEdit.GetPositionFromLine(Index + 1);
  Result := EndPos - StartPos;
end;

function TScintEditStrings.GetRawLineWithEnding(Index: Integer): TScintRawString;
var
  StartPos, EndPos: Integer;
begin
  CheckIndexRange(Index);
  StartPos := FEdit.GetPositionFromLine(Index);
  EndPos := FEdit.GetPositionFromLine(Index + 1);
  Result := FEdit.GetRawTextRange(StartPos, EndPos);
end;

function TScintEditStrings.GetState(Index: Integer): TScintLineState;
begin
  CheckIndexRange(Index);
  Result := FEdit.Call(SCI_GETLINESTATE, Index, 0);
end;

function TScintEditStrings.GetTextStr: String;
begin
  Result := FEdit.ConvertRawStringToString(FEdit.GetRawText);
end;

procedure TScintEditStrings.Insert(Index: Integer; const S: String);
begin
  InsertRawLine(Index, FEdit.ConvertStringToRawString(S));
end;

procedure TScintEditStrings.InsertRawLine(Index: Integer; const S: TScintRawString);
var
  Pos: Integer;
  EndingStr, InsertStr: TScintRawString;
begin
  CheckIndexRangePlusOne(Index);
  EndingStr := FEdit.GetLineEndingString;
  Pos := FEdit.GetPositionFromLine(Index);
  if (Index = GetCount) and (Pos <> FEdit.GetPositionFromLine(Index - 1)) then
    InsertStr := EndingStr + S + EndingStr
  else
    InsertStr := S + EndingStr;
  { Using ReplaceRawTextRange instead of SCI_INSERTTEXT for embedded null support }
  FEdit.ReplaceRawTextRange(Pos, Pos, InsertStr);
end;

procedure TScintEditStrings.Put(Index: Integer; const S: String);
begin
  PutRawLine(Index, FEdit.ConvertStringToRawString(S));
end;

procedure TScintEditStrings.PutRawLine(Index: Integer; const S: TScintRawString);
var
  StartPos, EndPos: Integer;
begin
  CheckIndexRange(Index);
  StartPos := FEdit.GetPositionFromLine(Index);
  EndPos := FEdit.GetLineEndPosition(Index);
  FEdit.ReplaceRawTextRange(StartPos, EndPos, S, srmMinimal);
end;

procedure TScintEditStrings.SetText(Text: PChar);
begin
  FEdit.SetRawText(FEdit.ConvertPCharToRawString(Text, Integer(StrLen(Text))));
end;

procedure TScintEditStrings.SetTextStr(const Value: String);
begin
  FEdit.SetRawText(FEdit.ConvertStringToRawString(Value));
end;

{ TScintCustomStyler }

procedure TScintCustomStyler.ApplyStyleByteIndicators(const Indicators: TScintStyleByteIndicatorNumbers;
  StartIndex, EndIndex: Integer);
begin
  var IndByte := Byte(Indicators) shl StyleNumberBits;
  if IndByte <> 0 then begin
    if StartIndex < 1 then
      StartIndex := 1;
    if EndIndex > FTextLen then
      EndIndex := FTextLen;
    for var I := StartIndex to EndIndex do
      FStyleStr[I] := AnsiChar(Ord(FStyleStr[I]) or IndByte);
  end;
end;

procedure TScintCustomStyler.ApplyStyle(const Style: TScintStyleNumber;
  StartIndex, EndIndex: Integer);
begin
  if StartIndex < 1 then
    StartIndex := 1;
  if EndIndex > FTextLen then
    EndIndex := FTextLen;
  for var I := StartIndex to EndIndex do
    if Ord(FStyleStr[I]) and StyleNumberMask = 0 then
      FStyleStr[I] := AnsiChar(Style or (Ord(FStyleStr[I]) and not StyleNumberMask));
end;

procedure TScintCustomStyler.CommitStyle(const Style: TScintStyleNumber);
begin
  ApplyStyle(Style, FStyleStartIndex, FCurIndex - 1);
  FStyleStartIndex := FCurIndex;
end;

function TScintCustomStyler.ConsumeAllRemaining: Boolean;
begin
  Result := FCurIndex <= FTextLen;
  if Result then
    FCurIndex := FTextLen + 1;
end;

function TScintCustomStyler.ConsumeChar(const C: AnsiChar): Boolean;
begin
  Result := (FCurIndex <= FTextLen) and (FText[FCurIndex] = C);
  if Result then
    Inc(FCurIndex);
end;

function TScintCustomStyler.ConsumeCharIn(const Chars: TScintRawCharSet): Boolean;
begin
  Result := (FCurIndex <= FTextLen) and (FText[FCurIndex] in Chars);
  if Result then
    Inc(FCurIndex);
end;

function TScintCustomStyler.ConsumeChars(const Chars: TScintRawCharSet): Boolean;
begin
  Result := False;
  while FCurIndex <= FTextLen do begin
    if not(FText[FCurIndex] in Chars) then
      Break;
    Result := True;
    Inc(FCurIndex);
  end;
end;

function TScintCustomStyler.ConsumeCharsNot(const Chars: TScintRawCharSet): Boolean;
begin
  Result := False;
  while FCurIndex <= FTextLen do begin
    if FText[FCurIndex] in Chars then
      Break;
    Result := True;
    Inc(FCurIndex);
  end;
end;

function TScintCustomStyler.ConsumeString(const Chars: TScintRawCharSet): TScintRawString;
var
  StartIndex: Integer;
begin
  StartIndex := FCurIndex;
  ConsumeChars(Chars);
  Result := Copy(FText, StartIndex, FCurIndex - StartIndex);
end;

function TScintCustomStyler.CurCharIn(const Chars: TScintRawCharSet): Boolean;
begin
  Result := (FCurIndex <= FTextLen) and (FText[FCurIndex] in Chars);
end;

function TScintCustomStyler.CurCharIs(const C: AnsiChar): Boolean;
begin
  Result := (FCurIndex <= FTextLen) and (FText[FCurIndex] = C);
end;

function TScintCustomStyler.GetCurChar: AnsiChar;
begin
  Result := #0;
  if FCurIndex <= FTextLen then
    Result := FText[FCurIndex];
end;

function TScintCustomStyler.GetEndOfLine: Boolean;
begin
  Result := FCurIndex > FTextLen;
end;

function TScintCustomStyler.LineTextSpans(const S: TScintRawString): Boolean;
begin
  Result := False;
end;

function TScintCustomStyler.NextCharIs(const C: AnsiChar): Boolean;
begin
  Result := (FCurIndex < FTextLen) and (FText[FCurIndex+1] = C);
end;

function TScintCustomStyler.PreviousCharIn(const Chars: TScintRawCharSet): Boolean;
begin
  Result := (FCurIndex > 1) and (FCurIndex-1 <= FTextLen) and
    (FText[FCurIndex-1] in Chars);
end;

procedure TScintCustomStyler.ReplaceText(StartIndex, EndIndex: Integer;
  const C: AnsiChar);
var
  P: PAnsiChar;
  I: Integer;
begin
  if StartIndex < 1 then
    StartIndex := 1;
  if EndIndex > FTextLen then
    EndIndex := FTextLen;
  P := @FText[1];
  for I := StartIndex to EndIndex do
    P[I-1] := C;
end;

procedure TScintCustomStyler.ResetCurIndexTo(Index: Integer);
begin
  FCurIndex := Index;
  FStyleStartIndex := Index;
end;

{ TScintPixmap }

const
  XPMTransparentChar = ' ';
  XPMTerminatorChar = '"';

class constructor TScintPixmap.Create;
begin
  { Chars 128-255 are supported below but don't work in Scintilla }
  for var C := #1 to #127 do
    if (C <> XPMTransparentChar) and (C <> XPMTerminatorChar) then
      ColorCodes := ColorCodes + C;
end;

function TScintPixmap.GetPixmap: Pointer;
begin
  Result := FPixmap;
end;

type
  TRGBTripleArray = array[0..MaxInt div SizeOf(TRGBTriple) - 1] of TRGBTriple;
  PRGBTripleArray = ^TRGBTripleArray;

procedure TScintPixmap.InitializeFromBitmap(const ABitmap: TBitmap;
  const TransparentColor: TColorRef);

  procedure SetNextPixmapLine(const Pixmap: TPixmap; var Index: Integer; const Line: String);
  begin
    if Index > High(Pixmap) then
      TScintEdit.Error('SetNextPixmapLine: Index out of range');

    { Convert Line to an AnsiString, but copy the exact ordinal values;
      i.e. don't do any translation of 128-255 }
    var AnsiLine: AnsiString;
    SetLength(AnsiLine, Length(Line));
    for var I := 1 to Length(AnsiLine) do
      AnsiLine[I] := AnsiChar(Ord(Line[I]));
    Pixmap[Index] := AnsiLine;
    Inc(Index);
  end;

begin
  if ABitmap.PixelFormat <> pf24bit then
    TScintEdit.Error('Invalid PixelFormat');

  var Colors := TDictionary<TColorRef, TPair<Char, String>>.Create; { RGB -> Code & WebColor }
  try
    { Build colors list }
    for var Y := 0 to ABitmap.Height-1 do begin
      var Pixels: PRGBTripleArray := ABitmap.ScanLine[Y];
      for var X := 0 to ABitmap.Width-1 do begin
        var Color := RGB(Pixels[X].rgbtRed, Pixels[X].rgbtGreen, Pixels[X].rgbtBlue);
        if (Color <> TransparentColor) and not Colors.ContainsKey(Color) then begin
          var ColorCodeIndex := Colors.Count+1;
          if ColorCodeIndex > Length(ColorCodes) then
            TScintEdit.Error('Too many colors');
          Colors.Add(Color, TPair<Char, String>.Create(ColorCodes[ColorCodeIndex], RGBToWebColorStr(Integer(Color))))
        end;
      end;
    end;

    { Build pixmap }
    var Line: String;
    SetLength(FPixmap, 0); { Not really needed but makes things clearer while debugging }
    SetLength(FPixmap, 1 + Colors.Count + ABitmap.Height + 1);
    Line := Format('%d %d %d 1', [ABitmap.Width, ABitmap.Height, Colors.Count]);
    var Index := 0;
    SetNextPixmapLine(FPixmap, Index, Line);
    for var Color in Colors do begin
      Line := Format('%s c %s', [Color.Value.Key, Color.Value.Value]);
      SetNextPixmapLine(FPixmap, Index, Line);
    end;
    for var Y := 0 to ABitmap.Height-1 do begin
      Line := '';
      var Pixels: PRGBTripleArray := ABitmap.ScanLine[Y];
      for var X := 0 to ABitmap.Width-1 do begin
        var Color := RGB(Pixels[X].rgbtRed, Pixels[X].rgbtGreen, Pixels[X].rgbtBlue);
        if Color = TransparentColor then
          Line := Line + XPMTransparentChar
        else
          Line := Line + Colors[Color].Key;
      end;
      SetNextPixmapLine(FPixmap, Index, Line);
    end;

    { Add terminating nil pointer - Scintilla doesn't really need it but setting it anyway }
    SetNextPixmapLine(FPixmap, Index, '');
  finally
    Colors.Free;
  end;
end;

{ TScintRange }

constructor TScintRange.Create(const AStartPos, AEndPos: Integer);
begin
  StartPos := AStartPos;
  EndPos := AEndPos;
end;

function TScintRange.Overlaps(const ARange: TScintRange): Boolean;
begin
  Result := not ARange.Empty and (StartPos <= ARange.EndPos) and (EndPos >= ARange.StartPos);
end;

function TScintRange.Empty: Boolean;
begin
  Result := StartPos = EndPos;
end;

function TScintRange.Within(const ARange: TScintRange): Boolean;
begin
  Result := (StartPos >= ARange.StartPos) and (EndPos <= ARange.EndPos);
end;

{ TScintRangeList }

function TScintRangeList.Count: Integer;
begin
  Result := Integer(inherited Count);
end;

function TScintRangeList.Overlaps(const ARange: TScintRange;
  var AOverlappingRange: TScintRange): Boolean;
begin
  for var Item in Self do begin
    if Item.Overlaps(ARange) then begin
      AOverlappingRange := Item;
      Exit(True);
    end;
  end;
  Result := False;
end;

{ TScintCaretAndAnchor }

constructor TScintCaretAndAnchor.Create(const ACaretPos, AAnchorPos: Integer);
begin
  CaretPos := ACaretPos;
  AnchorPos := AAnchorPos;
end;

function TScintCaretAndAnchor.Range: TScintRange;
begin
  if CaretPos <= AnchorPos then begin
    Result.StartPos := CaretPos;
    Result.EndPos := AnchorPos;
  end else begin
    Result.StartPos := AnchorPos;
    Result.EndPos := CaretPos;
  end;
end;

{ TScintCaretAndAnchorList }

function TScintCaretAndAnchorList.Count: Integer;
begin
  Result := Integer(inherited Count);
end;

{ TScintRawStringHelper }

function TScintRawStringHelper.IsBlank: Boolean;
begin
  for var I := 1 to Length(Self) do
    if not(Self[I] in [#9, ' ']) then
      Exit(False);
  Result := True;
end;

function TScintRawStringHelper.SameText(const S2: TScintRawString): Boolean;
var
  Len, I: Integer;
  C1, C2: AnsiChar;
begin
  Len := Length(Self);
  if Length(S2) <> Len then begin
    Result := False;
    Exit;
  end;
  for I := 1 to Len do begin
    C1 := Self[I];
    C2 := S2[I];
    if C1 in ['A'..'Z'] then
      Inc(C1, 32);
    if C2 in ['A'..'Z'] then
      Inc(C2, 32);
    if C1 <> C2 then begin
      Result := False;
      Exit;
    end;
  end;
  Result := True;
end;

function TScintRawStringHelper.Trim: TScintRawString;
begin
  var I := Length(Self);
  while (I > 0) and (Self[I] <= ' ') do
    Dec(I);
  Result := Copy(Self, 1, I).TrimLeft;
end;

function TScintRawStringHelper.TrimLeft: TScintRawString;
begin
  var I := 1;
  while (I <= Length(Self)) and (Self[I] <= ' ') do
    Inc(I);
  Result := Copy(Self, I, MaxInt);
end;

end.
