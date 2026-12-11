unit IDE.Navigator;

{
  Inno Setup
  Copyright (C) 1997-2026 Jordan Russell
  Portions by Martijn Laan
  For conditions of distribution and use, see LICENSE.TXT.

  Compiler IDE Navigator
}

interface

uses
  Windows, Messages,
  Classes, Controls, StdCtrls,
  IDE.LiveScriptObjectFactory;

type
  TNavigatorComboBoxItemsChangedEvent = procedure(Sender: TObject;
    const AComboBox: TComboBox) of object;

  TNavigator = class
  private
    FComboBox: TComboBox;  { Sections }
    FComboBox2: TComboBox; { Routines }
    FSavedComboBoxWindowProc: TWndMethod;
    FSavedComboBox2WindowProc: TWndMethod;
    FFactory: TLiveScriptObjectFactory;
    FItemIndexBeforeDropDown: Integer;
    FDropDownAccepted: Boolean;
    FJustClosedUp: Boolean;
    FPendingPickComboBox: TComboBox;
    FChangeCountAtSectionsSet: Int64; { -1 to force rebuild }
    FChangeCountAtRoutinesSet: Int64;
    FLiveCodeSection: TLiveScriptCodeSection;
    FLiveCodeSectionIndex: Integer; { Factory section index it was created for }
    FMessagesWnd: HWND;
    FRebuildPending: Boolean;
    FCaretInCodeSection: Boolean;
    FSortRoutines: Boolean;
    FOnCaretInCodeSectionChange: TNotifyEvent;
    FOnComboBoxItemsChanged: TNavigatorComboBoxItemsChangedEvent;
    procedure HandleCloseUpDone;
    procedure ComboBoxDropDown(Sender: TObject);
    procedure ComboBoxCloseUp(Sender: TObject);
    procedure ComboBoxSelect(Sender: TObject);
    procedure ComboBoxWindowProc(var Message: TMessage);
    procedure ComboBox2WindowProc(var Message: TMessage);
    procedure GoToComboBoxItem(const AComboBox: TComboBox;
      const AFocusMemo: Boolean);
    procedure TrackDropDownAcceptance(const Message: TMessage);
    function HandleComboBoxKeyDown(const AComboBox: TComboBox;
      const Message: TMessage): Boolean;
    procedure RebuildTimerUpdate(const ACancel: Boolean);
    procedure MessagesWndProc(var Message: TMessage);
    procedure SetSortRoutines(const Value: Boolean);
    procedure UpdateFromCaret(const AIgnoreDroppedDown,
      AForceRebuildNow: Boolean); overload;
  public
    constructor Create(const AComboBox, AComboBox2: TComboBox;
      const AFactory: TLiveScriptObjectFactory;
      const AOnCaretInCodeSectionChange: TNotifyEvent;
      const AOnComboBoxItemsChanged: TNavigatorComboBoxItemsChangedEvent);
    destructor Destroy; override;
    procedure SetActiveFactory(const AFactory: TLiveScriptObjectFactory);
    procedure UpdateFromCaret; overload;
    property CaretInCodeSection: Boolean read FCaretInCodeSection;
    property SortRoutines: Boolean read FSortRoutines write SetSortRoutines;
  end;

implementation

uses
  SysUtils,
  IDE.HelperFunc, IDE.ScriptModel, IDE.ScriptModel.Metadata.Extra;

const
  RebuildTimerID = 1;

function CompareRoutineItems(List: TStringList; Index1, Index2: Integer): Integer;
begin
  Result := CompareText(List[Index1], List[Index2]);
  if Result = 0 then
    Result := Integer(List.Objects[Index1]) - Integer(List.Objects[Index2]); { Sort by declaration order }
end;

{ TNavigator }

constructor TNavigator.Create(const AComboBox, AComboBox2: TComboBox;
  const AFactory: TLiveScriptObjectFactory;
  const AOnCaretInCodeSectionChange: TNotifyEvent;
  const AOnComboBoxItemsChanged: TNavigatorComboBoxItemsChangedEvent);
{ Doesn't take ownership of the comboboxes }

  procedure InitComboBox(const AComboBox: TComboBox;
    const AWindowProc: TWndMethod; out ASavedWindowProc: TWndMethod);
  begin
    AComboBox.OnDropDown := ComboBoxDropDown;
    AComboBox.OnCloseUp := ComboBoxCloseUp;
    AComboBox.OnSelect := ComboBoxSelect;
    ASavedWindowProc := AComboBox.WindowProc;
    AComboBox.WindowProc := AWindowProc;
  end;

begin
  inherited Create;

  FComboBox := AComboBox;
  FComboBox2 := AComboBox2;
  FFactory := AFactory;
  FOnCaretInCodeSectionChange := AOnCaretInCodeSectionChange;
  FOnComboBoxItemsChanged := AOnComboBoxItemsChanged;
  FChangeCountAtSectionsSet := -1;
  FMessagesWnd := AllocateHWnd(MessagesWndProc);
  InitComboBox(FComboBox, ComboBoxWindowProc, FSavedComboBoxWindowProc);
  InitComboBox(FComboBox2, ComboBox2WindowProc, FSavedComboBox2WindowProc);
end;

destructor TNavigator.Destroy;

  procedure DeInitComboBox(const AComboBox: TComboBox;
    const ASavedWindowProc: TWndMethod);
  begin
    AComboBox.OnDropDown := nil;
    AComboBox.OnCloseUp := nil;
    AComboBox.OnSelect := nil;
    AComboBox.WindowProc := ASavedWindowProc;
  end;

begin
  TThread.RemoveQueuedEvents(HandleCloseUpDone);
  DeInitComboBox(FComboBox, FSavedComboBoxWindowProc);
  DeInitComboBox(FComboBox2, FSavedComboBox2WindowProc);
  if FMessagesWnd <> 0 then
    DeallocateHWnd(FMessagesWnd);
  TLiveScriptObjectFactory.ReleaseAndNil(FLiveCodeSection);
  inherited Destroy;
end;

procedure TNavigator.RebuildTimerUpdate(const ACancel: Boolean);
const
  RebuildTimerInterval = 100;
begin
  if ACancel then
    KillTimer(FMessagesWnd, RebuildTimerID)
  else
    SetTimer(FMessagesWnd, RebuildTimerID, RebuildTimerInterval, nil);
  FRebuildPending := not ACancel;
end;

procedure TNavigator.MessagesWndProc(var Message: TMessage);
begin
  if (Message.Msg = WM_TIMER) and (Message.WParam = RebuildTimerID) then begin
    if AnyInputDown or FComboBox.DroppedDown or FComboBox2.DroppedDown then
      Exit; { Keeps timer alive }
    RebuildTimerUpdate(True); { Kills timer }
    UpdateFromCaret(False, True);
  end else
    Message.Result := DefWindowProc(FMessagesWnd, Message.Msg, Message.WParam, Message.LParam);
end;

{ Drop down handling: Ending a drop down accepts it (Enter, a click, or
  F4) or cancels it (for example Escape). An accept is a pick and must
  jump, even when the current item did not change. A cancel must not
  jump. CBN_SELENDOK and CBN_SELENDCANCEL are the notifications that
  tell an accept from a cancel, but the VCL has no events for them, so
  TrackDropDownAcceptance watches them and updates FDropDownAccepted.
  Both notifications are sent before CBN_CLOSEUP: see the CComboBox docs
  (https://learn.microsoft.com/en-us/cpp/mfc/reference/ccombobox-class).

  A close up does not tell whether the pick's selection change has been
  reported yet. The CBN_CLOSEUP docs say: "a CBN_SELCHANGE notification
  code may occur either before or after a CBN_CLOSEUP notification code"
  (https://learn.microsoft.com/en-us/windows/win32/controls/cbn-closeup).
  The same was seen for the selection change of a cancel's restore.

  So at an accept's close up there are two cases: 1) If the selection
  differs from before the drop down, then its selection change has
  already become visible: ComboBoxCloseUp jumps at once. 2) If no
  selection change is visible yet, that can mean two things: the
  selection notification still comes, or the current item was picked
  and none comes at all. ComboBoxCloseUp then only remembers the pick
  (FPendingPickComboBox), and the jump is done by whichever comes
  first: the selection notification in ComboBoxSelect, or
  HandleCloseUpDone, queued to run after all the close up's
  notifications. HandleCloseUpDone also updates from the caret: after
  a cancel the restored selection is stale when ISIDE's debugger moved
  the caret while the list was dropped down, for example to a
  breakpoint.

  With all this done, one issue is left: to ComboBoxSelect, a selection
  notification that arrives after the close up (the pick's, or the
  cancel's restore) looks the same as picking in the closed list,
  but needs different handling. FJustClosedUp solves this. Set at
  a close up and cleared by the first selection notification after it,
  or by UpdateFromCaret, which HandleCloseUpDone calls after every
  close up, it lets ComboBoxSelect know the difference:
  FJustClosedUp = False if the user is picking in the closed list.

  An accepted drop-down pick's jump also moves the focus to the memo.
  A pick in the closed list (arrow keys, mouse wheel, type-ahead)
  jumps but keeps the focus in the combobox, so the user can keep
  picking.

  While tracking, the code makes use of the fact that only one drop
  down can be open at a time.

  For reference, ComboBoxSelect is called on:
  -Arrow down/up etc, with the list open (=browsing)
  -Same but with the list closed (=picking)
  -Mouse click (=picking)
  -The selection restore after a cancel, arriving after the close up }

procedure TNavigator.TrackDropDownAcceptance(const Message: TMessage);
begin
  if Message.Msg = CN_COMMAND then
    case TWMCommand(Message).NotifyCode of
      CBN_SELENDOK: FDropDownAccepted := True;
      CBN_SELENDCANCEL: FDropDownAccepted := False;
    end;
end;

function TNavigator.HandleComboBoxKeyDown(const AComboBox: TComboBox;
  const Message: TMessage): Boolean;
begin
  if (Message.Msg <> WM_KEYDOWN) or
     (GetKeyState(VK_SHIFT) < 0) or (GetKeyState(VK_CONTROL) < 0) then
    Exit(False);

  var OtherComboBox: TComboBox := nil;
  case TWMKeyDown(Message).CharCode of
    VK_RIGHT: if AComboBox = FComboBox then OtherComboBox := FComboBox2;
    VK_LEFT: if AComboBox = FComboBox2 then OtherComboBox := FComboBox;
  end;

  Result := (OtherComboBox <> nil) and OtherComboBox.CanFocus;

  if Result then begin
    const WasDroppedDown = AComboBox.DroppedDown;
    OtherComboBox.SetFocus;
    if WasDroppedDown then
      OtherComboBox.DroppedDown := True;
  end;
end;

procedure TNavigator.ComboBoxWindowProc(var Message: TMessage);
begin
  if HandleComboBoxKeyDown(FComboBox, Message) then
    Exit;
  TrackDropDownAcceptance(Message);
  FSavedComboBoxWindowProc(Message);
end;

procedure TNavigator.ComboBox2WindowProc(var Message: TMessage);
begin
  if HandleComboBoxKeyDown(FComboBox2, Message) then
    Exit;
  TrackDropDownAcceptance(Message);
  FSavedComboBox2WindowProc(Message);
end;

procedure TNavigator.ComboBoxDropDown(Sender: TObject);
begin
  if FRebuildPending then begin
    { Also see TInspector.FlushPendingRebuild }
    RebuildTimerUpdate(True); { Kills timer }
    UpdateFromCaret(True, True); { Make sure it ignores DroppedDown and force a rebuild }
    { ^ This updates the items just in time and might also have changed the width
      of the combobox (in TMainForm's NavigatorComboBoxItemsChanged). Both these
      things worked fine when tested, also for the width of the list which is
      about to drop down. }
  end;

  FItemIndexBeforeDropDown := (Sender as TComboBox).ItemIndex;
  FDropDownAccepted := False;
end;

procedure TNavigator.ComboBoxCloseUp(Sender: TObject);
begin
  const ComboBox = Sender as TComboBox;
  if FDropDownAccepted then begin
    if ComboBox.ItemIndex <> FItemIndexBeforeDropDown then
      GoToComboBoxItem(ComboBox, True)
    else
      FPendingPickComboBox := ComboBox;
  end;
  FJustClosedUp := True;
  TThread.ForceQueue(nil, HandleCloseUpDone);
end;

procedure TNavigator.ComboBoxSelect(Sender: TObject);
begin
  const ComboBox = Sender as TComboBox;
  if ComboBox.DroppedDown then
    Exit;
  if FJustClosedUp then begin
    FJustClosedUp := False;
    if FDropDownAccepted then begin
      FPendingPickComboBox := nil;
      GoToComboBoxItem(ComboBox, True);
    end;
  end else
    GoToComboBoxItem(ComboBox, False);
end;

procedure TNavigator.HandleCloseUpDone;
begin
  if FPendingPickComboBox <> nil then begin
    const ComboBox = FPendingPickComboBox;
    FPendingPickComboBox := nil;
    GoToComboBoxItem(ComboBox, True);
  end;
  UpdateFromCaret;
end;

procedure TNavigator.GoToComboBoxItem(const AComboBox: TComboBox;
  const AFocusMemo: Boolean);

  function TryFocusMemo: Boolean;
  begin
    const Memo = FFactory.Memo;
    Memo.SetFocus;
    Result := Memo.Focused; { False if validation rejected the focus change }
  end;

  procedure GoToLine(const ALine: Integer);
  begin
    const Memo = FFactory.Memo;
    { Also see TInspector.GoToSelectedRow }
    Memo.EnsurePositionInViewVertically(Memo.GetPositionFromLine(ALine));
    Memo.CaretLine := ALine;
  end;

  procedure GoToSection(const AIndex: Integer);
  begin
    if AIndex < 0 then
      Exit;

    if AFocusMemo and not TryFocusMemo then
      Exit;

    if AIndex >= FFactory.SectionCount then
      Exit;

    GoToLine(FFactory.GetSectionFirstSignificantLine(AIndex));
  end;

  procedure GoToRoutine(const AIndex: Integer);
  begin
    if AIndex < 0 then
      Exit;

    if FRebuildPending or (FLiveCodeSection = nil) or not FLiveCodeSection.Valid then
      Exit;

    const RoutineIndex = Integer(AComboBox.Items.Objects[AIndex]);

    if AFocusMemo and not TryFocusMemo then
      Exit;

    if RoutineIndex >= FLiveCodeSection.Section.RoutineCount then
      Exit;

    GoToLine(FLiveCodeSection.FirstLine + FLiveCodeSection.Section.Routines[RoutineIndex].FirstLine);
  end;

begin
  if AComboBox = FComboBox then
    GoToSection(AComboBox.ItemIndex)
  else
    GoToRoutine(AComboBox.ItemIndex);
end;

procedure TNavigator.SetActiveFactory(const AFactory: TLiveScriptObjectFactory);
begin
  if AFactory = FFactory then begin
    UpdateFromCaret;
    Exit;
  end;
  { Attach to a different factory = different memo = different tab }
  FFactory := AFactory;
  FChangeCountAtSectionsSet := -1; { Force rebuild }
  FChangeCountAtRoutinesSet := -1; { Signal the value can't be compared to the factory's anymore }
  { A close up must not jump: the comboboxes still hold the previous tab's items }
  FDropDownAccepted := False;
  FPendingPickComboBox := nil;
  { Ensure UpdateFromCaret doesn't skip the update }
  if FComboBox.DroppedDown then
    FComboBox.DroppedDown := False;
  if FComboBox2.DroppedDown then
    FComboBox2.DroppedDown := False;
  { Update }
  RebuildTimerUpdate(True); { Cancel any queued }
  UpdateFromCaret(False, True); { Force rebuild }
end;

procedure TNavigator.SetSortRoutines(const Value: Boolean);
begin
  if Value <> FSortRoutines then begin
    FSortRoutines := Value;
    UpdateFromCaret(False, True); { Force rebuild }
  end;
end;

procedure TNavigator.UpdateFromCaret(const AIgnoreDroppedDown,
  AForceRebuildNow: Boolean);

  function ItemsDiffer(const AComboBox: TComboBox;
    const AItems: TStrings): Boolean;
  begin
    const Items = AComboBox.Items;
    if Items.Count <> AItems.Count then
      Exit(True);
    for var I := 0 to Items.Count-1 do
      if (Items[I] <> AItems[I]) or (Items.Objects[I] <> AItems.Objects[I]) then
        Exit(True);
    Result := False;
  end;

  procedure SetComboBoxItems(const AComboBox: TComboBox;
    const AItems: TStrings; const AItemIndex: Integer);
  begin
    if ItemsDiffer(AComboBox, AItems) then begin
      AComboBox.Items.BeginUpdate;
      try
        AComboBox.Items.Clear;
        AComboBox.Items.AddStrings(AItems);
        { EndUpdate's repaint must not show the empty selection Clear left }
        AComboBox.ItemIndex := AItemIndex;
      finally
        AComboBox.Items.EndUpdate;
      end;
      if Assigned(FOnComboBoxItemsChanged) then
        FOnComboBoxItemsChanged(Self, AComboBox);
    end;
  end;

begin
  FJustClosedUp := False;

  const CaretLine = FFactory.Memo.CaretLine;
  var NewSectionIndex: Integer;
  if not FFactory.TryGetSectionAtLine(CaretLine, NewSectionIndex) then
    NewSectionIndex := -1;

  const ChangeCount = FFactory.ChangeCount;
  const AnyDroppedDown = not AIgnoreDroppedDown and (FComboBox.DroppedDown or FComboBox2.DroppedDown);

  { Neither combobox is updated while either one is dropped down, so the
    debugger moving the caret while the user browses, for example to a
    breakpoint, cannot move the selection or change the list under them. Note
    that breakpoints can be set on parameter section entries as well. }
  if not AnyDroppedDown then begin
    if FChangeCountAtSectionsSet <> ChangeCount then begin
      { Update to new sections }
      const Sections = TStringList.Create;
      try
        for var I := 0 to FFactory.SectionCount-1 do
          Sections.Add('[' + FFactory.SectionHeaders[I].Name + ']');
        SetComboBoxItems(FComboBox, Sections, NewSectionIndex);
      finally
        Sections.Free;
      end;
      FChangeCountAtSectionsSet := ChangeCount;
    end;

    if FComboBox.ItemIndex <> NewSectionIndex then
      FComboBox.ItemIndex := NewSectionIndex;
  end;

  if not AnyDroppedDown then begin
    const CaretInCodeSection = (NewSectionIndex >= 0) and
      (FFactory.SectionHeaders[NewSectionIndex].Section = scCode);
    if CaretInCodeSection then begin

      { Rebuild if needed }
      const TextChanged = FChangeCountAtRoutinesSet <> ChangeCount;
      const Rebuild = (FLiveCodeSection = nil) or
        (FLiveCodeSectionIndex <> NewSectionIndex) or TextChanged;
      const RebuildNow = AForceRebuildNow or
        (Rebuild and ((FLiveCodeSection = nil) or (FLiveCodeSectionIndex <> NewSectionIndex)));

      if RebuildNow then begin
        RebuildTimerUpdate(True); { Cancel any queued }
        TLiveScriptObjectFactory.ReleaseAndNil(FLiveCodeSection);
        if FFactory.TryAcquireCodeSection(NewSectionIndex, FLiveCodeSection) then
          FLiveCodeSectionIndex := NewSectionIndex;
      end else if Rebuild then
        RebuildTimerUpdate(False);

      { Determine caret routine index }
      var NewRoutineIndex := -1;
      if FLiveCodeSection <> nil then
        FLiveCodeSection.TryGetRoutineIndex(CaretLine, NewRoutineIndex);

      if RebuildNow then begin
        { Update to new routines }
        const Routines = TStringList.Create;
        try
          if FLiveCodeSection <> nil then begin
            const Section = FLiveCodeSection.Section;
            for var I := 0 to Section.RoutineCount-1 do
              Routines.AddObject(Section.Routines[I].Name, TObject(I));
            if FSortRoutines then
              Routines.CustomSort(CompareRoutineItems);
            { After sorting, so that the sort compares the plain names }
            for var I := 0 to Routines.Count-1 do
              if Section.Routines[Integer(Routines.Objects[I])].BodilessType = btForward then
                Routines[I] := Routines[I] + ' (forward)'; { Do not localize }
          end;
          SetComboBoxItems(FComboBox2, Routines, Routines.IndexOfObject(TObject(NewRoutineIndex)));
        finally
          Routines.Free;
        end;
      end;

      { Select caret routine }
      const NewRoutineItemIndex = FComboBox2.Items.IndexOfObject(TObject(NewRoutineIndex));
      if FComboBox2.ItemIndex <> NewRoutineItemIndex then
        FComboBox2.ItemIndex := NewRoutineItemIndex;
    end else begin
      RebuildTimerUpdate(True); { Cancel any queued }
      TLiveScriptObjectFactory.ReleaseAndNil(FLiveCodeSection);
      const NoRoutines = TStringList.Create;
      try
        SetComboBoxItems(FComboBox2, NoRoutines, -1);
      finally
        NoRoutines.Free;
      end;
    end;

    FChangeCountAtRoutinesSet := ChangeCount;

    if FCaretInCodeSection <> CaretInCodeSection then begin
      FCaretInCodeSection := CaretInCodeSection;
      if Assigned(FOnCaretInCodeSectionChange) then
        FOnCaretInCodeSectionChange(Self);
    end;
  end;
end;

procedure TNavigator.UpdateFromCaret;
begin
  UpdateFromCaret(False, False);
end;

end.
