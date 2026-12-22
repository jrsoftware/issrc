unit Setup.Uninstall;

{
  Inno Setup
  Copyright (C) 1997-2026 Jordan Russell
  Portions by Martijn Laan
  For conditions of distribution and use, see LICENSE.TXT.

  Uninstaller
}

interface

procedure RunUninstaller;
procedure HandleUninstallerEndSession;

implementation

uses
  Windows, SysUtils, Messages, Forms, Themes, Graphics,
  PathFunc, UnsignedFunc, FormBackgroundStyleHook,
  Shared.CommonFunc, Shared.CommonFunc.Vcl, Setup.UninstallLog, SetupLdrAndSetup.Messages,
  Shared.SetupMessageIDs, SetupLdrAndSetup.InstFunc, Setup.InstFunc, Shared.Struct,
  Shared.SetupEntFunc, Setup.UninstallProgressForm, Setup.UninstallSharedFileForm,
  Shared.FileClass, Setup.ScriptRunner, Setup.DebugClient, Shared.SetupSteps,
  Setup.LoggingFunc, Setup.MainFunc, Setup.SpawnServer, Setup.SetupForm;

type
  TExtUninstallLog = class(TUninstallLog)
  private
    FLastUpdateTime: DWORD;
    FNoSharedFileDlgs: Boolean;
    FRemoveSharedFiles: Boolean;
  protected
    procedure HandleException; override;
    function ShouldRemoveSharedFile(const Filename: String): Boolean; override;
    procedure StatusUpdate(StartingCount, CurCount: Integer); override;
  end;

const
  WM_KillFirstPhase = WM_USER + 333;

var
  UninstallExitCode: Integer = 1;
  UninstExeFilename, UninstDataFilename, UninstMsgFilename: String;
  UninstDataFile: TFile;
  UninstLog: TExtUninstallLog = nil;
  DidRespawn, SecondPhase: Boolean;
  EnableLogging, DidExpandLogFilename, Silent, VerySilent, NoRestart, KeepExeDatMsgFiles: Boolean;
  LogFilename: String;
  InitialProcessWnd, FirstPhaseWnd, DebugServerWnd: HWND;
  OldWindowProc: Pointer;

procedure TExtUninstallLog.HandleException;
begin
  ShowExceptionMsg;
end;

function TExtUninstallLog.ShouldRemoveSharedFile(const Filename: String): Boolean;
const
  SToAll: array[Boolean] of String = ('', ' to All');
begin
  if Silent or VerySilent then
    Result := True
  else begin
    if not FNoSharedFileDlgs then begin
      { FNoSharedFileDlgs will be set to True if a "...to All" button is clicked }
      FRemoveSharedFiles := ExecuteRemoveSharedFileDlg(PathConvertSuperToNormal(Filename),
        FNoSharedFileDlgs);
      LogFmt('Remove shared file %s? User chose %s%s', [Filename, SYesNo[FRemoveSharedFiles], SToAll[FNoSharedFileDlgs]]);
    end;
    Result := FRemoveSharedFiles;
  end;
end;

procedure InitializeUninstallProgressForm;
begin
  UninstallProgressForm := AppCreateForm(TUninstallProgressForm) as TUninstallProgressForm;
  UninstallProgressForm.Initialize(Application.Title, UninstLog.AppName);
  if CodeRunner <> nil then begin
    try
      CodeRunner.RunProcedures('InitializeUninstallProgressForm', [''], False);
    except
      Log('InitializeUninstallProgressForm raised an exception (fatal).');
      raise;
    end;
  end;
  if not VerySilent then begin
    UninstallProgressForm.Show;
    { Ensure the form is fully painted now in case
      CurUninstallStepChanged(usUninstall) take a long time to return }
    UninstallProgressForm.Update;
  end;
end;

procedure TExtUninstallLog.StatusUpdate(StartingCount, CurCount: Integer);
var
  NowTime: DWORD;
begin
  { Only update the progress bar if it's at the beginning or end, or if
    30 ms has passed since the last update (so that updating the progress
    bar doesn't slow down the actual uninstallation process). }
  NowTime := GetTickCount;
  if (Cardinal(NowTime - FLastUpdateTime) >= Cardinal(30)) or
     (StartingCount = CurCount) or (CurCount = 0) then begin
    FLastUpdateTime := NowTime;
    UninstallProgressForm.UpdateProgress(StartingCount - CurCount, StartingCount);
  end;
  Application.ProcessMessages;
end;

function LoggedMsgBoxFSM(const ID: TSetupMessageID; const Arg1: String;
  const Caption: String; const Typ: TMsgBoxType; const Buttons: Cardinal;
  const Suppressible: Boolean; const Default: Integer): Integer;
begin
  Result := LoggedMsgBox(FmtSetupMessage1(ID, Arg1), Caption, Typ, Buttons,
    Suppressible, Default);
end;

procedure RaiseLastError(const S: String);
var
  ErrorCode: DWORD;
begin
  ErrorCode := GetLastError;
  raise Exception.Create(FmtSetupMessage(msgLastErrorMessage,
    [S, IntToStr(ErrorCode), Win32ErrorString(ErrorCode)]));
end;

function Exec(const Filename: String; const Parms: String): THandle;
var
  CmdLine: String;
  StartupInfo: TStartupInfo;
  ProcessInfo: TProcessInformation;
begin
  CmdLine := '"' + Filename + '" ' + Parms;

  FillChar(StartupInfo, SizeOf(StartupInfo), 0);
  StartupInfo.cb := SizeOf(StartupInfo);
  if not CreateProcess(nil, PChar(CmdLine), nil, nil, False, 0, nil, nil,
     StartupInfo, ProcessInfo) then
    RaiseLastError(SetupMessages[msgLdrCannotExecTemp]);
  CloseHandle(ProcessInfo.hThread);
  Result := ProcessInfo.hProcess;
end;

function ProcessMsgs: Boolean;
var
  Msg: TMsg;
begin
  Result := False;
  while PeekMessage(Msg, 0, 0, 0, PM_REMOVE) do begin
    if Msg.Message = WM_QUIT then begin
      Result := True;
      Break;
    end;
    TranslateMessage(Msg);
    DispatchMessage(Msg);
  end;
end;

function FirstPhaseWindowProc(Wnd: HWND; Msg: UINT; wParam: WPARAM;
  lParam: LPARAM): LRESULT; stdcall;
begin
  Result := 0;
  case Msg of
    WM_QUERYENDSESSION: ;  { Return zero to deny any shutdown requests }
    WM_KillFirstPhase: begin
        PostQuitMessage(0);
        { If we got WM_KillFirstPhase, the second phase must have been
          successful (up until now, at least). Set an exit code of 0. }
        UninstallExitCode := 0;
      end;
  else
    Result := CallWindowProc(OldWindowProc, Wnd, Msg, wParam, lParam);
  end;
end;

procedure DeleteUninstallDataFiles;

  procedure CreateUninstallDoneFile;
  { Creates the _unins-done.tmp file, which is an empty file that signals to
    DeleteResidualTempUninstallDirs that the temporary directory needs to be
    deleted, because we're terminating the first phase. }
  begin
    const SelfExeFilename = NewParamStr(0);
    if not SameText(PathExtractName(SelfExeFilename), '_unins.tmp') then begin
      { This may be the case when debugging }
      Log('Current Uninstall EXE is not named "_unins.tmp"; not creating "_unins-done.tmp".');
      Exit;
    end;

    const DoneFilename = PathExtractPath(SelfExeFilename) + '_unins-done.tmp';

    Log('Creating "_unins-done.tmp" file.');
    const H = CreateFile(PChar(DoneFilename), GENERIC_WRITE, FILE_SHARE_READ,
      nil, CREATE_NEW, FILE_ATTRIBUTE_NORMAL, 0);
    if H = INVALID_HANDLE_VALUE then
      LogWithLastError('Failed to create "_unins-done.tmp".');
    { The file is intentionally never closed (until it gets closed
      automatically when this process terminates) so that it can't be opened
      for DELETE access by DeleteResidualTempUninstallDirs while we're still
      running; see comments there. }
  end;

var
  ProcessWnd: HWND;
  ProcessID: DWORD;
  Process: THandle;
begin
  Log('Deleting Uninstall data files.');

  if not KeepExeDatMsgFiles then begin
    { Truncate the .dat file to zero bytes just before relinquishing exclusive
      access to it }
    try
      UninstDataFile.Seek(0);
      UninstDataFile.Truncate;
    except
      { ignore any exceptions, just in case }
    end;
  end;

  FreeAndNil(UninstDataFile);

  { Delete the .dat and .msg files }
  if not KeepExeDatMsgFiles then begin
    DeleteFile(UninstDataFilename);
    DeleteFile(UninstMsgFilename);
  end;

  { Tell the first phase to terminate, then delete its .exe }
  CreateUninstallDoneFile;
  if FirstPhaseWnd <> 0 then begin
    if InitialProcessWnd <> 0 then
      { If the first phase respawned, wait on the initial process }
      ProcessWnd := InitialProcessWnd
    else
      ProcessWnd := FirstPhaseWnd;
    ProcessID := 0;
    if GetWindowThreadProcessId(ProcessWnd, @ProcessID) <> 0 then
      Process := OpenProcess(SYNCHRONIZE, False, ProcessID)
    else
      Process := 0;  { shouldn't get here }
    SendNotifyMessage(FirstPhaseWnd, WM_KillFirstPhase, 0, 0);
    if Process <> 0 then begin
      WaitForSingleObject(Process, INFINITE);
      CloseHandle(Process);
    end;
    { Sleep for a bit to allow pre-Windows 2000 Add/Remove Programs to finish
      bringing itself to the foreground before we take it back below. Also
      helps the DelayDeleteFile call succeed on the first try. }
    if not Debugging then
      Sleep(500);
  end;
  UninstallExitCode := 0;
  if not KeepExeDatMsgFiles then
    DelayDeleteFile(UninstExeFilename, 13, 50, 250);
  if Debugging then
    DebugNotifyUninstExe('');
  { Pre-Windows 2000 Add/Remove Programs will try to bring itself to the
    foreground after the first phase terminates. Take it back. }
  Application.BringToFront;
end;

procedure ProcessCommandLine;
var
  WantToSuppressMsgBoxes, ParamIsAutomaticInternal: Boolean;
  I: Integer;
  ParamName, ParamValue: String;
begin
  WantToSuppressMsgBoxes := False;

  { NewParamsForCode will hold all params except automatic internal ones like /SECONDPHASE= and /DEBUGWND=
    Actually currently only needed in the second phase, but setting always anyway
    Also see Setup.MainFunc's InitializeSetup }
  NewParamsForCode.Add(NewParamStr(0));

  var InitProcLogFilename := '';
  for I := 1 to NewParamCount do begin
    SplitNewParamStr(I, ParamName, ParamValue);
    ParamIsAutomaticInternal := False;
    if SameText(ParamName, '/Log') then begin
      EnableLogging := True;
      LogFilename := '';
    end else if SameText(ParamName, '/Log=') then begin
      EnableLogging := True;
      LogFilename := ParamValue;
    end else if SameText(ParamName, '/INITPROCLOG=') then begin
      ParamIsAutomaticInternal := True;
      InitProcLogFilename := ParamValue;
    end else if SameText(ParamName, '/INITPROCWND=') then begin
      ParamIsAutomaticInternal := True;
      DidRespawn := True;
      InitialProcessWnd := StrToWnd(ParamValue);
    end else if SameText(ParamName, '/SECONDPHASE=') then begin
      ParamIsAutomaticInternal := True;
      SecondPhase := True;
      UninstExeFilename := ParamValue;
    end else if SameText(ParamName, '/FIRSTPHASEWND=') then begin
      ParamIsAutomaticInternal := True;
      FirstPhaseWnd := StrToWnd(ParamValue)
    end else if SameText(ParamName, '/SILENT') then
      Silent := True
    else if SameText(ParamName, '/VERYSILENT') then
      VerySilent := True
    else if SameText(ParamName, '/NoRestart') then
      NoRestart := True
    else if SameText(ParamName, '/NoStyle') then
      InitNoStyle := True
    else if SameText(ParamName, '/RedirectionGuard') then
      InitRedirectionGuard := True
    else if SameText(ParamName, '/NoRedirectionGuard') then
      InitNoRedirectionGuard := True
    else if SameText(ParamName, '/SuppressMsgBoxes') then
      WantToSuppressMsgBoxes := True
    else if SameText(ParamName, '/DEBUGWND=') then begin
      ParamIsAutomaticInternal := True;
      DebugServerWnd := StrToWnd(ParamValue);
    end else if SameText(ParamName, '/KEEPEXEDATMSG') then { for debugging }
      KeepExeDatMsgFiles := True;
    if not ParamIsAutomaticInternal then
      NewParamsForCode.Add(NewParamStr(I));
  end;

  if InitProcLogFilename <> '' then
    LogFilename := InitProcLogFilename
  else begin
    var ExpandedLogFilename: String;
    if PathExpand(LogFilename, ExpandedLogFilename) then begin
      DidExpandLogFilename := not PathSame(ExpandedLogFilename, LogFilename);
      LogFilename := ExpandedLogFilename;
    end;
  end;

  if WantToSuppressMsgBoxes and (Silent or VerySilent) then
    InitSuppressMsgBoxes := True;
end;

procedure CurUninstallStepChanged(CurUninstallStep: TUninstallStep; HandleException: Boolean);
begin
  if CodeRunner <> nil then begin
    try
      CodeRunner.RunProcedures('CurUninstallStepChanged', [Ord(CurUninstallStep)], False);
    except
      if HandleException then begin
        Log('CurUninstallStepChanged raised an exception.');
        ShowExceptionMsg;
      end
      else begin
        Log('CurUninstallStepChanged raised an exception (fatal).');
        raise;
      end;
    end;
  end;
end;

function OpenUninstDataFile(const AAccess: TFileAccess): TFile;
begin
  Result := nil;  { avoid warning }
  try
    Result := TFile.Create(UninstDataFilename, fdOpenExisting, AAccess, fsNone);
  except
    on E: EFileError do begin
      SetLastError(E.ErrorCode);
      RaiseLastError(FmtSetupMessage1(msgUninstallOpenError,
        UninstDataFilename));
    end;
  end;
end;

function GetCmdTailWithExpandedLogFilename: String;
begin
  Result := GetCmdTail;
  if DidExpandLogFilename then
    Result := Format('/INITPROCLOG="%s" ', [LogFilename]) + Result;
end;

function RespawnFirstPhaseIfNeeded: Boolean;
var
  F: TFile;
  Flags: TUninstallLogFlags;
  RequireAdmin: Boolean;
begin
  Result := False;
  if DidRespawn then
    Exit;

  F := OpenUninstDataFile(faRead);
  try
    Flags := ReadUninstallLogFlags(F, UninstDataFilename);
  finally
    F.Free;
  end;
  RequireAdmin := (ufAdminInstalled in Flags) or (ufPowerUserInstalled in Flags);

  if NeedToRespawnSelfElevated(RequireAdmin, False) then begin
    if DidExpandLogFilename then begin
      { Use GetFinalFileName to resolve SUBST'ed and network drives, which the
        elevated process may not have }
      const LogName = PathExtractName(LogFilename);
      if LogName <> '' then
        LogFilename := AddBackslash(GetFinalFileName(PathExtractDir(LogFilename))) + LogName;
    end;
    { The UInt32 cast prevents sign extension }
    RespawnProcess(True, UninstExeFilename,
      Format('/INITPROCWND=$%x ', [UInt32(Application.Handle)]) + GetCmdTailWithExpandedLogFilename,
      nil, UninstallExitCode);
    Result := True;
  end;
end;

procedure RunFirstPhase;
begin
  { Copy self to _unins.tmp in a new subdirectory of the TEMP directory with
    a name like is-*-uninstall.tmp. The actual uninstallation process must
    be done from somewhere outside the application directory since EXE's
    can't delete themselves while they are running. }
  var Wnd: HWND := 0;
  var ProcessHandle: THandle := 0;
  var ShouldDeleteTempDir := True;
  const TempDir = CreateTempDir('-uninstall.tmp', IsAdmin);
  const TempFile = AddBackslash(TempDir) + '_unins.tmp';
  try
    if not CopyFile(PChar(UninstExeFilename), PChar(TempFile), False) then
      RaiseLastError(SetupMessages[msgLdrCannotCreateTemp]);
    { Don't want any attribute like read-only transferred }
    SetFileAttributes(PChar(TempFile), FILE_ATTRIBUTE_NORMAL);

    { Create first phase window. This window waits for a WM_KillFirstPhase
      message from the second phase process, and terminates itself in
      response. The reason the first phase doesn't just terminate
      immediately is because the Control Panel Add/Remove applet refreshes
      its list as soon as the program terminates. So it waits until the
      uninstallation is complete before terminating. }
    Wnd := CreateWindowEx(0, 'STATIC', '', 0, 0, 0, 0, 0, HWND_DESKTOP, 0,
      HInstance, nil);
    LONG_PTR(OldWindowProc) := SetWindowLongPtr(Wnd, GWLP_WNDPROC,
      LONG_PTR(@FirstPhaseWindowProc));

    { Execute the copy of itself ("second phase"). The UInt32 cast prevents
      sign extension }
    ProcessHandle := Exec(TempFile, Format('/SECONDPHASE="%s" /FIRSTPHASEWND=$%x ',
      [NewParamStr(0), UInt32(Wnd)]) + GetCmdTailWithExpandedLogFilename);
    ShouldDeleteTempDir := False;

    { Wait till the second phase process unexpectedly dies or is ready
      for the first phase to terminate. }
    while not ProcessMsgs do begin
      const WaitResult = MsgWaitForMultipleObjects(1, ProcessHandle, False,
        INFINITE, QS_ALLINPUT);
      if WaitResult <> WAIT_OBJECT_0 + 1 then begin
        { When the second phase process terminates without us receiving a
          WM_KillFirstPhase message -- which most commonly happens when the
          user clicks No on the confirmation dialog -- it is our
          responsibility to delete TempDir.
          We also break here if WaitResult is something unexpected like
          WAIT_FAILED, but don't attempt to delete TempDir in that case
          because we don't know the status of the second phase process. }
        if WaitResult = WAIT_OBJECT_0 then
          ShouldDeleteTempDir := True;
        Break;
      end;
    end;
  finally
    if ProcessHandle <> 0 then
      CloseHandle(ProcessHandle);
    if Wnd <> 0 then
      DestroyWindow(Wnd);
    if ShouldDeleteTempDir then begin
      DelayDeleteFile(TempFile, 13, 50, 250);
      RemoveDirectory(PChar(TempDir));
    end;
  end;
end;

procedure AssignCustomMessages(AData: Pointer; ADataSize: Cardinal);

  procedure Corrupted;
  begin
    InternalError('Custom message data corrupted');
  end;

  procedure Read(var Buf; const Count: Cardinal);
  begin
    if Count > ADataSize then
      Corrupted;
    UMove(AData^, Buf, Count);
    Dec(ADataSize, Count);
    Inc(PByte(AData), Count);
  end;

  procedure ReadString(var S: String);
  var
    N: Integer;
  begin
    Read(N, SizeOf(N));
    if (N < 0) or (N > $FFFFF) then  { sanity check }
      Corrupted;
    SetString(S, nil, N);
    if N <> 0 then
      Read(Pointer(S)^, Cardinal(N * SizeOf(S[1])));
  end;

var
  Count, I: Integer;
  CustomMessageEntry: PSetupCustomMessageEntry;
begin
  Read(Count, SizeOf(Count));
  Entries[seCustomMessage].Capacity := Count;
  for I := 0 to Count-1 do begin
    CustomMessageEntry := AllocMem(SizeOf(TSetupCustomMessageEntry));
    try
      ReadString(CustomMessageEntry.Name);
      ReadString(CustomMessageEntry.Value);
      CustomMessageEntry.LangIndex := -1;
    except
      SEFreeRec(CustomMessageEntry, SetupCustomMessageEntryStrings, SetupCustomMessageEntryAnsiStrings);
      raise;
    end;
    Entries[seCustomMessage].Add(CustomMessageEntry);
  end;
end;

function ExtractCompiledCodeText(S: String): AnsiString;
begin
  SetString(Result, PAnsiChar(Pointer(S)), Length(S)*SizeOf(S[1]));
end;

procedure RunSecondPhase;
const
  RemovedMsgs: array[Boolean] of TSetupMessageID =
    (msgUninstalledMost, msgUninstalledAll);
var
  RestartSystem: Boolean;
  CompiledCodeData: array[0..6] of String;
  CompiledCodeText: AnsiString;
  Res, RemovedAll, UninstallNeedsRestart: Boolean;
  StartTime: DWORD;
begin
  RestartSystem := False;
  AllowUninstallerShutdown := True;

  try
    if DebugServerWnd <> 0 then
      SetDebugServerWnd(DebugServerWnd, True);

    if EnableLogging then begin
      try
        if LogFilename = '' then
          StartLogging('Uninstall')
        else
          StartLoggingWithFixedFilename(LogFilename);
      except
        on E: Exception do begin
          E.Message := 'Error creating log file:' + SNewLine2 + E.Message;
          raise;
        end;
      end;
    end;
    LogSetupVersion;
    Log('Original Uninstall EXE: ' + UninstExeFilename);
    Log('Uninstall DAT: ' + UninstDataFilename);
    LogFmt('Current Uninstall EXE: %s', [NewParamStr(0)]);
    Log('Uninstall command line: ' + GetCmdTail);
    LogWindowsVersion;

    { Open the .dat file for read access }
    UninstDataFile := OpenUninstDataFile(faRead);

    { Load contents of the .dat file }
    UninstLog := TExtUninstallLog.Create;
    UninstLog.Load(UninstDataFile, UninstDataFilename);

    { Apply style - also see Setup.MainFunc's InitializeSetup }
    IsWinDark := DarkModeActive;
    if not HighContrastActive and not InitNoStyle then begin
      const IsDynamicDark = (lfWizardDarkStyleDynamic in MessagesLangOptions.Flags) and IsWinDark;
      const IsForcedDark = lfWizardDarkStyleDark in MessagesLangOptions.Flags;
      if IsDynamicDark then begin
        SetupHeader.WizardBackColor := SetupHeader.WizardBackColorDynamicDark;
        MainIconPostfix := '_DARK';
        if FindResource(HInstance, PChar('MAINICON' + MainIconPostfix), RT_GROUP_ICON) = 0 then
          MainIconPostfix := '';
      end;
      if IsDynamicDark or IsForcedDark then begin
        IsDarkInstallMode := True;
        WizardIconsPostfix := '_DARK';
      end;
      TStyleManager.AutoDiscoverStyleResources := False;
      var StyleName := 'MYSTYLE1';
      if IsDynamicDark then
        StyleName := StyleName + '_DARK';
      var Handle: TStyleManager.TStyleServicesHandle;
      if TStyleManager.TryLoadFromResource(HInstance, StyleName, 'VCLSTYLE', Handle)
      {$IFDEF DEBUG}
         or TStyleManager.TryLoadFromResource(HInstance, 'ZIRCON', 'VCLSTYLE', Handle)
         { Comment the line above to activate WINDOWSPOLARDARK instead of ZIRCON }
         or TStyleManager.TryLoadFromResource(HInstance, 'WINDOWSPOLARDARK', 'VCLSTYLE', Handle)
      {$ENDIF }
      then begin
        TStyleManager.SetStyle(Handle);
        if not (shWizardBorderStyled in SetupHeader.Options) then
          TStyleManager.FormBorderStyle := fbsSystemStyle;
        CustomWizardBackground := (SetupHeader.WizardBackColor <> clNone) and
          (SetupHeader.WizardBackColor <> clWindow); { Unlike Setup, Uninstall doesn't support background images which is why this extra check is here }
        if CustomWizardBackground then begin
          TCustomStyleEngine.RegisterStyleHook(TSetupForm, TFormBackgroundStyleHook);
          TFormBackgroundStyleHook.BackColor := SetupHeader.WizardBackColor;
        end;
      end;
    end;

    Application.Title := FmtSetupMessage1(msgUninstallAppFullTitle, UninstLog.AppName);

    {$IFDEF WIN64}
    { See Setup.MainFunc }
    if not (paX86 in MachineTypesSupportedBySystem) then begin
      LoggedMsgBox(SetupMessages[msgWindowsVersionNotSupported], '',
        mbCriticalError, MB_OK, True, IDOK);
      Abort;
    end;
    {$ENDIF}

    { If install was done in Win64, verify that we're still running Win64.
      This test shouldn't fail unless the user somehow downgraded their
      Windows version, or they're running an uninstaller from another machine
      (which they definitely shouldn't be doing). }
    if (ufWin64 in UninstLog.Flags) and not IsWin64 then begin
      LoggedMsgBox(SetupMessages[msgUninstallOnlyOnWin64], '',
        mbCriticalError, MB_OK, True, IDOK);
      Abort;
    end;

    { Check if admin privileges are needed to uninstall }
    if (ufAdminInstalled in UninstLog.Flags) and not IsAdmin then begin
      LoggedMsgBox(SetupMessages[msgOnlyAdminCanUninstall], '',
        mbCriticalError, MB_OK, True, IDOK);
      Abort;
    end;

    { Reopen the .dat file for exclusive, read/write access and keep it
      open for the duration of the uninstall process to prevent a second
      instance of the same uninstaller from running. }
    FreeAndNil(UninstDataFile);
    UninstDataFile := OpenUninstDataFile(faReadWrite);

    if not UninstLog.ExtractLatestRecData(utCompiledCode,
         SetupBinVersion {$IFDEF WIN64} or $80000000 {$ENDIF}, CompiledCodeData) then
      InternalError('Cannot find utCompiledCode record for this version of the uninstaller');
    if DebugServerWnd <> 0 then
      CompiledCodeText := DebugClientCompiledCodeText
    else
      CompiledCodeText := ExtractCompiledCodeText(CompiledCodeData[0]);

    InitializeAdminInstallMode(ufAdminInstallMode in UninstLog.Flags);

    { Initialize install mode }
    if UninstLog.InstallMode64Bit then begin
      { Sanity check: InstallMode64Bit should never be set without ufWin64 }
      if not IsWin64 then
        InternalError('Install was done in 64-bit mode but not running 64-bit Windows now');
      Initialize64BitInstallMode(True);
    end
    else
      Initialize64BitInstallMode(False);

    const EnableRedirectionGuard = InitRedirectionGuard or
      ((ufRedirectionGuard in UninstLog.Flags) and not InitNoRedirectionGuard);
    RedirectionGuardConfigure(EnableRedirectionGuard);

    DeleteResidualTempUninstallDirs;

    { Init main constants, not depending on GetShellFolderPath. This also
      initializes the Setup.PathRedir unit. If CompiledCodeText is empty then
      currently it actually only needs the Setup.PathRedir unit initialization,
      but init everything always anyway. }
    InitMainNonGetShellFolderPathConstsAndPathRedir;

    { Create temporary directory }
    CreateTempInstallDir;

    if CompiledCodeText <> '' then begin
      { Setup some global variables which are accessible to [Code] }
      UninstallExeFilename := UninstExeFilename;
      UninstallExpandedAppId := UninstLog.AppId;
      UninstallSilent := Silent or VerySilent;

      UninstallExpandedApp := CompiledCodeData[2];
      UninstallExpandedGroup := CompiledCodeData[3];
      UninstallExpandedGroupName := CompiledCodeData[4];
      UninstallExpandedLanguage := CompiledCodeData[5];
      AssignCustomMessages(Pointer(CompiledCodeData[6]), ULength(CompiledCodeData[6])*SizeOf(CompiledCodeData[6][1]));

      CodeRunner := TScriptRunner.Create();
      CodeRunner.NamingAttribute := CodeRunnerNamingAttribute;
      CodeRunner.OnLog := CodeRunnerOnLog;
      CodeRunner.OnLogFmt := CodeRunnerOnLogFmt;
      CodeRunner.OnDllImport := CodeRunnerOnDllImport;
      CodeRunner.OnDebug := CodeRunnerOnDebug;
      CodeRunner.OnDebugIntermediate := CodeRunnerOnDebugIntermediate;
      CodeRunner.OnException := CodeRunnerOnException;
      CodeRunner.LoadScript(CompiledCodeText, DebugClientCompiledCodeDebugInfo);
    end;
    try
      try
        if CodeRunner <> nil then begin
          try
            Res := CodeRunner.RunBooleanFunctions('InitializeUninstall', [''], bcFalse, False, True);
          except
            Log('InitializeUninstall raised an exception (fatal).');
            raise;
          end;
          if not Res then begin
            Log('InitializeUninstall returned False; aborting.');
            Abort;
          end;
        end;

        { Confirm uninstall }
        if not Silent and not VerySilent then begin
          if LoggedMsgBoxFSM(msgConfirmUninstall, UninstLog.AppName, '',
             mbConfirmation, MB_YESNO or MB_DEFBUTTON2, True, IDYES) <> IDYES then
            Abort;
        end;

        CurUninstallStepChanged(usAppMutexCheck, False);

        { Is the app running? }
        while UninstLog.CheckMutexes do
          { Yes, tell user to close it }
          if LoggedMsgBoxFSM(msgUninstallAppRunningError, UninstLog.AppName, '',
             mbError, MB_OKCANCEL, True, IDCANCEL) <> IDOK then
            Abort;
   
        { Check for active WM_QUERYENDSESSION/WM_ENDSESSION }
        while AcceptedQueryEndSessionInProgress do begin
          Sleep(10);
          Application.ProcessMessages;
        end;

        { Disable Uninstall shutdown }
        AllowUninstallerShutdown := False;
        ShutdownBlockReasonCreate(Application.Handle,
          FmtSetupMessage1(msgShutdownBlockReasonUninstallingApp, UninstLog.AppName));

        { Create and show the progress form }
        InitializeUninstallProgressForm;

        CurUninstallStepChanged(usUninstall, False);

        { Start the actual uninstall process }
        StartTime := GetTickCount;
        UninstLog.FLastUpdateTime := StartTime;
        RemovedAll := UninstLog.PerformUninstall(True, DeleteUninstallDataFiles);

        LogFmt('Removed all? %s', [SYesNo[RemovedAll]]);

        UninstallNeedsRestart := UninstLog.NeedRestart or (ufAlwaysRestart in UninstLog.Flags);
        if (CodeRunner <> nil) and CodeRunner.FunctionExists('UninstallNeedRestart', True) then begin
          if not UninstallNeedsRestart then begin
            try
              if CodeRunner.RunBooleanFunctions('UninstallNeedRestart', [''], bcTrue, False, False) then begin
                UninstallNeedsRestart := True;
                Log('Will restart because UninstallNeedRestart returned True.');
              end;
            except
              Log('UninstallNeedRestart raised an exception.');
              ShowExceptionMsg;
            end;
          end
          else
            Log('Not calling UninstallNeedRestart because a restart has already been deemed necessary.');
        end;

        LogFmt('Need to restart Windows? %s', [SYesNo[UninstallNeedsRestart]]);

        { Ensure at least 1 second has passed since the uninstall process
          began, then destroy the form }
        if not VerySilent then begin
          while True do begin
            Application.ProcessMessages;
            if Cardinal(GetTickCount - StartTime) >= Cardinal(1000) then
              Break;
            { Delay for 10 ms, or until a message arrives }
            MsgWaitForMultipleObjects(0, THandle(nil^), False, 10, QS_ALLINPUT);
          end;
        end;
        FreeAndNil(UninstallProgressForm);

        CurUninstallStepChanged(usPostUninstall, True);

        if not UninstallNeedsRestart then begin
          if not Silent and not VerySilent then
            LoggedMsgBoxFSM(RemovedMsgs[RemovedAll], UninstLog.AppName,
              '', mbInformation, MB_OK or MB_SETFOREGROUND, True, IDOK);
        end
        else begin
          if not NoRestart then begin
            if VerySilent or
               (LoggedMsgBoxFSM(msgUninstalledAndNeedsRestart, UninstLog.AppName,
                  '', mbConfirmation, MB_YESNO or MB_SETFOREGROUND, True, IDYES) = IDYES) then
              RestartSystem := True;
          end;
          if not RestartSystem then
            Log('Will not restart Windows automatically.');
        end;

        CurUninstallStepChanged(usDone, True);
      except
        { Show any pending exception here *before* DeinitializeUninstall
          is called, which could display an exception message of its own }
        ShowExceptionMsg;
        Abort;
      end;
    finally
      { Free the form here, too, in case an exception occurred above }
      try
        FreeAndNil(UninstallProgressForm);
      except
        ShowExceptionMsg;
      end;
      if CodeRunner <> nil then begin
        try
          CodeRunner.RunProcedures('DeinitializeUninstall', [''], False);
        except
          Log('DeinitializeUninstall raised an exception.');
          ShowExceptionMsg;
        end;
      end;
      ShutdownBlockReasonDestroy(Application.Handle);
    end;
  finally
    FreeAndNil(CodeRunner);
    RemoveTempInstallDir;
    UninstLog.Free;
    FreeAndNil(UninstDataFile);
  end;

  if RestartSystem then begin
    if not Debugging then begin
      Log('Restarting Windows.');
      RestartComputerFromThisProcess;
    end
    else
      Log('Not restarting Windows because Uninstall is being run from the debugger.');
  end;
end;

procedure RunUninstaller;
var
  F: TFile;
  UninstallerMsgTail: TUninstallerMsgTail;
begin
  { Set default title; it's set again below after the messages are read }
  Application.Title := 'Uninstall';
  Application.MainFormOnTaskBar := True;

  try
    InitializeCommonVars;

    UninstExeFilename := NewParamStr(0);
    ProcessCommandLine;  { note: may change UninstExeFilename }

    { Done after ProcessCommandLine because it expands the log filename }
    SetCurrentDir(GetSystemDir);

    UninstDataFilename := PathChangeExt(UninstExeFilename, '.dat');
    UninstMsgFilename := PathChangeExt(UninstExeFilename, '.msg');

    { Initialize messages }
    F := TFile.Create(UninstExeFilename, fdOpenExisting, faRead, fsRead);
    try
      F.Seek(F.Size - SizeOf(UninstallerMsgTail));
      F.ReadBuffer(UninstallerMsgTail, SizeOf(UninstallerMsgTail));
      if UninstallerMsgTail.ID <> UninstallerMsgTailID then begin
        { No valid UninstallerMsgTail record found at the end of the EXE;
          load messages from an external .msg file. }
        LoadSetupMessages(UninstMsgFilename, 0);
      end
      else
        LoadSetupMessages(UninstExeFilename, UninstallerMsgTail.Offset);
    finally
      F.Free;
    end;
    LangOptions.DialogFontName := MessagesLangOptions.DialogFontName;
    LangOptions.DialogFontSize := MessagesLangOptions.DialogFontSize;
    LangOptions.DialogFontBaseScaleWidth := MessagesLangOptions.DialogFontBaseScaleWidth;
    LangOptions.DialogFontBaseScaleHeight := MessagesLangOptions.DialogFontBaseScaleHeight;
    LangOptions.RightToLeft := lfRightToLeft in MessagesLangOptions.Flags;
    if lfWizardBorderStyled in MessagesLangOptions.Flags then
      Include(SetupHeader.Options, shWizardBorderStyled);
    if lfWizardKeepAspectRatio in MessagesLangOptions.Flags then
      Include(SetupHeader.Options, shWizardKeepAspectRatio);
    SetupHeader.WizardSizePercentX := MessagesLangOptions.WizardSizePercentX;
    SetupHeader.WizardSizePercentY := MessagesLangOptions.WizardSizePercentY;
    SetupHeader.WizardBackColor := MessagesLangOptions.WizardBackColor;
    SetupHeader.WizardBackColorDynamicDark := MessagesLangOptions.WizardBackColorDynamicDark;
    SetupHeader.WizardLightControlStyling := MessagesLangOptions.WizardLightControlStyling;
    SetMessageBoxRightToLeft(LangOptions.RightToLeft);
    Application.Title := SetupMessages[msgUninstallAppTitle];

    { Verify that uninstall data file exists }
    if not NewFileExists(UninstDataFilename) then begin
      LoggedMsgBoxFSM(msgUninstallNotFound, UninstDataFilename,
        '', mbCriticalError, MB_OK, True, IDOK);
      Abort;
    end;

    if not SecondPhase then begin
      if not RespawnFirstPhaseIfNeeded then begin
        UnsetRespawnBlockEnvironmentVariable;
        RunFirstPhase;
      end;
    end
    else
      RunSecondPhase;
  except
    ShowExceptionMsg;
  end;

  { Call EndDebug after all exception messages have been shown and logged in
    the IDE's Debug Output }
  EndDebug;

  System.ExitCode := UninstallExitCode;
  Halt;
end;

procedure HandleUninstallerEndSession;
begin
  { If second phase, remove the temp dir. The self copy made by the first phase will be
    deleted on restart. }
  if SecondPhase then begin
    Log('Detected restart. Removing temporary directory.');

    try
      RemoveTempInstallDir;
    except
      ShowExceptionMsg;
    end;

    EndDebug;

    { Don't use Halt. See Setup.Start.pas WM_ENDSESSION }
    TerminateProcess(GetCurrentProcess, UINT(UninstallExitCode));
  end;
end;

end.
