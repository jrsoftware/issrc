program ISIDE;

{
  Inno Setup
  Copyright (C) 1997-2026 Jordan Russell
  Portions by Martijn Laan
  For conditions of distribution and use, see LICENSE.TXT.

  Compiler
}

uses
  SafeDLLPath in '..\Components\SafeDLLPath.pas',
  Windows,
  SysUtils,
  Forms,
  PathFunc in '..\Components\PathFunc.pas',
  TrustFunc in '..\Components\TrustFunc.pas',
  IDE.MainForm in 'Src\IDE.MainForm.pas' {MainForm},
  Shared.CommonFunc.Vcl in 'Src\Shared.CommonFunc.Vcl.pas',
  Shared.CommonFunc in 'Src\Shared.CommonFunc.pas',
  IDE.HelperFunc in 'Src\IDE.HelperFunc.pas',
  IDE.HelperFunc.Test in 'Src\IDE.HelperFunc.Test.pas',
  IDE.Messages in 'Src\IDE.Messages.pas',
  IDE.LocalizeFunc in 'Src\IDE.LocalizeFunc.pas',
  IDE.LocalizeFunc.ChineseSimplified in 'Src\IDE.LocalizeFunc.ChineseSimplified.pas',
  IDE.LocalizeFunc.ChineseTraditional in 'Src\IDE.LocalizeFunc.ChineseTraditional.pas',
  IDE.LocalizeFunc.Czech in 'Src\IDE.LocalizeFunc.Czech.pas',
  IDE.LocalizeFunc.Dutch in 'Src\IDE.LocalizeFunc.Dutch.pas',
  IDE.LocalizeFunc.French in 'Src\IDE.LocalizeFunc.French.pas',
  IDE.LocalizeFunc.German in 'Src\IDE.LocalizeFunc.German.pas',
  IDE.LocalizeFunc.Italian in 'Src\IDE.LocalizeFunc.Italian.pas',
  IDE.LocalizeFunc.Japanese in 'Src\IDE.LocalizeFunc.Japanese.pas',
  IDE.LocalizeFunc.Korean in 'Src\IDE.LocalizeFunc.Korean.pas',
  IDE.LocalizeFunc.Spanish in 'Src\IDE.LocalizeFunc.Spanish.pas',
  Shared.CompilerInt in 'Src\Shared.CompilerInt.pas',
  Shared.CompilerInt.Struct in 'Src\Shared.CompilerInt.Struct.pas',
  IDE.OptionsForm in 'Src\IDE.OptionsForm.pas' {OptionsForm},
  IDE.StartupForm in 'Src\IDE.StartupForm.pas' {StartupForm},
  IDE.Wizard.WizardForm in 'Src\IDE.Wizard.WizardForm.pas' {WizardForm},
  IDE.Wizard.WizardFileForm in 'Src\IDE.Wizard.WizardFileForm.pas' {WizardFileForm},
  IDE.FileAssocFunc in 'Src\IDE.FileAssocFunc.pas',
  NewUxTheme.TmSchema in '..\Components\NewUxTheme.TmSchema.pas',
  NewUxTheme in '..\Components\NewUxTheme.pas',
  Shared.DebugStruct in 'Src\Shared.DebugStruct.pas',
  BrowseFunc in '..\Components\BrowseFunc.pas',
  IDE.SignToolsForm in 'Src\IDE.SignToolsForm.pas' {SignToolsForm},
  IDE.GotoFileForm in 'Src\IDE.GotoFileForm.pas' {GotoFileForm},
  IDE.LicenseKeyForm in 'Src\IDE.LicenseKeyForm.pas' {LicenseKeyForm},
  IDE.InputQueryForm in 'Src\IDE.InputQueryForm.pas' {InputQueryForm},
  IDE.InputQueryMemoForm in 'Src\IDE.InputQueryMemoForm.pas' {InputQueryMemoForm},
  RichEditOleCallback in '..\Components\RichEditOleCallback.pas',
  IDE.RichEditForm in 'Src\IDE.RichEditForm.pas' {RichEditForm},
  ScintInt in '..\Components\ScintInt.pas',
  ScintEdit in '..\Components\ScintEdit.pas',
  IDE.ScintStylerInnoSetup in 'Src\IDE.ScintStylerInnoSetup.pas',
  ModernColors in '..\Components\ModernColors.pas',
  ModernColors.Test in '..\Components\ModernColors.Test.pas',
  IDE.MsgBoxDesignerForm in 'Src\IDE.MsgBoxDesignerForm.pas' {MsgBoxDesignerForm},
  IDE.IDEScintEdit in 'Src\IDE.IDEScintEdit.pas',
  IDE.FilesDesignerForm in 'Src\IDE.FilesDesignerForm.pas' {FilesDesignerForm},
  IDE.Wizard.WizardFormFilesHelper in 'Src\IDE.Wizard.WizardFormFilesHelper.pas',
  NewGroupBox in '..\Components\NewGroupBox.pas',
  NewTabSet in '..\Components\NewTabSet.pas',
  NewStaticText in '..\Components\NewStaticText.pas',
  BidiUtils in '..\Components\BidiUtils.pas',
  DropListBox in '..\Components\DropListBox.pas',
  BitmapButton in '..\Components\BitmapButton.pas',
  BitmapImage in '..\Components\BitmapImage.pas',
  OleAccFunc in '..\Components\OleAccFunc.pas',
  NewCheckListBox in '..\Components\NewCheckListBox.pas',
  NewCheckListBox.MSAA in '..\Components\NewCheckListBox.MSAA.pas',
  NewNotebook in '..\Components\NewNotebook.pas',
  TaskbarProgressFunc in '..\Components\TaskbarProgressFunc.pas',
  IDE.HtmlHelpFunc in 'Src\IDE.HtmlHelpFunc.pas',
  UIStateForm in '..\Components\UIStateForm.pas',
  IDE.IDEForm in 'Src\IDE.IDEForm.pas',
  Shared.LangOptionsSectionDirectives in 'Src\Shared.LangOptionsSectionDirectives.pas',
  Shared.SetupMessageIDs in 'Src\Shared.SetupMessageIDs.pas',
  Shared.SetupSectionDirectives in 'Src\Shared.SetupSectionDirectives.pas',
  Shared.ConfigIniFile in 'Src\Shared.ConfigIniFile.pas',
  Shared.SignToolsFunc in 'Src\Shared.SignToolsFunc.pas',
  Shared.LicenseFunc in 'Src\Shared.LicenseFunc.pas',
  Shared.FileClass in 'Src\Shared.FileClass.pas',
  Shared.TaskDialogFunc in 'Src\Shared.TaskDialogFunc.pas',
  IDE.RegistryDesignerForm in 'Src\IDE.RegistryDesignerForm.pas' {RegistryDesignerForm},
  IDE.Wizard.WizardFormRegistryHelper in 'Src\IDE.Wizard.WizardFormRegistryHelper.pas',
  ScintInt.InnoSetup in '..\Components\ScintInt.InnoSetup.pas',
  Shared.ScriptFunc in 'Src\Shared.ScriptFunc.pas',
  Shared.SetupSteps in 'Src\Shared.SetupSteps.pas',
  Shared.Struct in 'Src\Shared.Struct.pas',
  SHA256 in '..\Components\SHA256.pas',
  Shared.DotNetVersion in 'Src\Shared.DotNetVersion.pas',
  isxclasses_wordlists_generated in '..\ISHelp\isxclasses_wordlists_generated.pas',
  IDE.ImagesModule in 'Src\IDE.ImagesModule.pas' {ImagesModule: TDataModule},
  ECDSA in '..\Components\ECDSA.pas',
  ISSigFunc in '..\Components\ISSigFunc.pas',
  StringScanner in '..\Components\StringScanner.pas',
  Resample in '..\Components\Resample.pas',
  UnsignedFunc in '..\Components\UnsignedFunc.pas',
  Toolbar.Accessibility in '..\Components\Toolbar.Accessibility.pas',
  JvInspector in '..\Components\JvInspector.pas',
  JvInspector.MSAA in '..\Components\JvInspector.MSAA.pas',
  uPSUtils in '..\Components\UniPs\Source\uPSUtils.pas',
  IDE.ScriptModel in 'Src\IDE.ScriptModel.pas',
  IDE.ScriptModel.Metadata in 'Src\IDE.ScriptModel.Metadata.pas',
  IDE.ScriptModel.Metadata.Extra in 'Src\IDE.ScriptModel.Metadata.Extra.pas',
  IDE.ScriptModel.Metadata.Extra.FunctionDefinitions in 'Src\IDE.ScriptModel.Metadata.Extra.FunctionDefinitions.pas',
  IDE.ScriptModel.Metadata.Extra.WordLists in 'Src\IDE.ScriptModel.Metadata.Extra.WordLists.pas',
  IDE.ScriptModel.Test in 'Src\IDE.ScriptModel.Test.pas',
  IDE.LiveScriptObjectFactory in 'Src\IDE.LiveScriptObjectFactory.pas',
  IDE.LiveScriptObjectFactory.Test in 'Src\IDE.LiveScriptObjectFactory.Test.pas',
  IDE.Inspector in 'Src\IDE.Inspector.pas',
  IDE.Navigator in 'Src\IDE.Navigator.pas',
  IDE.Minimap in 'Src\IDE.Minimap.pas',
  VCL.Styles,
  VCL.Themes,
  IDE.MainForm.MRUHelper in 'Src\IDE.MainForm.MRUHelper.pas',
  IDE.MainForm.UAHHelper in 'Src\IDE.MainForm.UAHHelper.pas',
  IDE.MainForm.NavigationHelper in 'Src\IDE.MainForm.NavigationHelper.pas',
  IDE.MainForm.FindReplaceHelper in 'Src\IDE.MainForm.FindReplaceHelper.pas',
  IDE.MainForm.UpdateMenuHelper in 'Src\IDE.MainForm.UpdateMenuHelper.pas',
  IDE.MainForm.ToolsHelper in 'Src\IDE.MainForm.ToolsHelper.pas',
  IDE.MainForm.AutoCompleteAndCallTipsHelper in 'Src\IDE.MainForm.AutoCompleteAndCallTipsHelper.pas',
  IDE.MainForm.ScintHelper in 'Src\IDE.MainForm.ScintHelper.pas',
  IDE.MainForm.FinalHelper in 'Src\IDE.MainForm.FinalHelper.pas';

{$SETPEOSVERSION 6.1}
{$SETPESUBSYSVERSION 6.1}
{$WEAKLINKRTTI ON}

{$R *.res}

{$R Res\ISIDE.docicon.res}
{$IFNDEF WIN64}
{$R Res\ISIDE-x86.manifest.res}
{$ELSE}
{$R Res\ISIDE-x64.manifest.res}
{$ENDIF}
{$R Res\ISIDE.versionandicon.res}

procedure SetAppUserModelID;
var
  Func: function(AppID: PWideChar): HRESULT; stdcall;
begin
  { For the IDE to be pinnable and show a Jump List, it is necessary to
    explicitly assign an AppUserModelID because by default the taskbar excludes
    applications that have "Setup" in their name. }
  Func := GetProcAddress(GetModuleHandle('shell32.dll'),
    'SetCurrentProcessExplicitAppUserModelID');
  if Assigned(Func) then
    Func('JR.InnoSetup.IDE.7' {$IFDEF WIN64} + '-x64' {$ENDIF});
end;

procedure RegisterApplicationRestart;
const
  RESTART_MAX_CMD_LINE = 1024;
  RESTART_NO_CRASH = $1;
  RESTART_NO_HANG = $2;
  RESTART_NO_REBOOT = $8;
var
  Func: function(pwzCommandLine: PWideChar; dwFlags: DWORD): HRESULT; stdcall;
  CommandLine: WideString;
begin
  { Allow Restart Manager to restart us after updates. }

  Func := GetProcAddress(GetModuleHandle('kernel32.dll'),
    'RegisterApplicationRestart');
  if Assigned(Func) then begin
    { Rebuild the command line, can't just use an exact copy since it might contain
      relative path names but Restart Manager doesn't restore the working
      directory. }
    if CommandLineWizard then
      CommandLine := '-wizard "' + CommandLineWizardName + '" "' + CommandLineFilename + '"'
    else begin
      CommandLine := CommandLineFilename;
      if CommandLine <> '' then
        CommandLine := '"' + CommandLine + '"';
      if CommandLineCompile then
        CommandLine := '-cc ' + CommandLine;
    end;

    if CommandLineLanguageSet then
      CommandLine := TrimRight('-lang ' + IDELanguageTags[CommandLineLanguage] + ' ' + CommandLine);

    if CommandLineNoRecentlyOpened then
      CommandLine := TrimRight('-norecent ' + CommandLine);

    if Length(CommandLine) >= RESTART_MAX_CMD_LINE then
      CommandLine := '';

    Func(PWideChar(CommandLine), RESTART_NO_CRASH or RESTART_NO_HANG or RESTART_NO_REBOOT);
  end;
end;

procedure CreateMutexes;
{ Creates the two mutexes used by Inno Setup's own installer/uninstaller to
  see if the compiler is still running.
  One of the mutexes is created in the global name space (which makes it
  possible to access the mutex across user sessions in Windows XP); the other
  is created in the session name space (because versions of Windows NT prior
  to 4.0 TSE don't have a global name space and don't support the 'Global\'
  prefix). }
const
  MutexName = 'InnoSetupCompilerAppMutex7' {$IFDEF WIN64} + '-x64' {$ENDIF};
begin
  CreateMutex(MutexName);
  CreateMutex('Global\' + MutexName); { don't localize }
end;

procedure CheckParams;

  function LanguageTags: String;
  begin
    Result := '';
    for var Language := Low(TIDELanguage) to High(TIDELanguage) do begin
      if Result <> '' then
        Result := Result + '|';
      Result := Result + IDELanguageTags[Language];
    end;
  end;

  procedure Error;
  begin
    const CommandLineHelp = '%s' + SNewLine2 +
      'iside -cc <%s>' + SNewLine +
      'iside --compile <%1:s>' + SNewLine +
      'iside -wizard <%s> <%1:s>' + SNewLine +
      'iside --new-script-wizard <%2:s> <%1:s>' + SNewLine +
      'iside -lang <' + LanguageTags + '>' + SNewLine +
      'iside --language <' + LanguageTags + '>' + SNewLine +
      'iside -norecent <%1:s>' + SNewLine +
      'iside --no-recently-opened <%1:s>' + SNewLine2 +
      '%3:s' + SNewLine +
      'iside -cc "C:\Inno Setup\Sample32\%s.iss"' + SNewLine +
      'iside -wizard "%s" c:\temp.iss';
    MessageBox(0, PChar(Format(CommandLineHelp,
      [LFmtMessage(SCompilerCommandLineHelpUsage), LFmtMessage(SCompilerCommandLineHelpScriptFile),
       LFmtMessage(SCompilerCommandLineHelpWizardName), LFmtMessage(SCompilerCommandLineHelpExamples),
       LFmtMessage(SCompilerCommandLineHelpMyScript),
       LFmtMessage(SCompilerCommandLineHelpMyScriptWizard)])),
      PChar(LFmtMessage(SCompilerFormCaption)),
      MB_OK or MB_ICONEXCLAMATION);
    Halt(1);
  end;

  function IsParam(const S, ShortParam, LongParam: String): Boolean;
  begin
    Result := SameText(S, '/' + ShortParam) or SameText(S, '-' + ShortParam) or
              ((LongParam <> '') and (SameStr(S, '--' + LongParam)));
  end;

var
  P, I: Integer;
  S: String;
  Dummy: Boolean;
begin
  P := NewParamCount;
  I := 1;
  while I <= P do begin
    S := NewParamStr(I);
    if IsParam(S, 'cc', 'compile') then
      CommandLineCompile := True
    else if IsParam(S, 'wizard', 'new-script-wizard') then begin
      if I = P then
        Error;
      CommandLineWizard := True;
      CommandLineWizardName := NewParamStr(I+1);
      Inc(I);
    end
    else if IsParam(S, 'lang', 'language') then begin
      if I = P then
        Error;
      if not TryStrToLanguage(NewParamStr(I+1), CommandLineLanguage) then
        Error;
      CommandLineLanguageSet := True;
      Inc(I);
    end
    else if IsParam(S, 'norecent', 'no-recently-opened') then
      CommandLineNoRecentlyOpened := True
    else if IsParam(S, 'assoc', 'associate') then begin
      try
        RegisterISSFileAssociation(False, Dummy);
      except
        MessageBox(0, PChar(GetExceptMessage), nil, MB_OK or MB_ICONSTOP);
        Halt(2);
      end;
      Halt;
    end
    else if IsParam(S, 'unassoc', 'unassociate') then begin
      try
        UnregisterISSFileAssociation(True);
      except
        MessageBox(0, PChar(GetExceptMessage), nil, MB_OK or MB_ICONSTOP);
        Halt(2);
      end;
      Halt;
    end
    else if (S = '') or (S[1] = '/') or (S[1] = '-') or (CommandLineFilename <> '') then
      Error
    else if not PathExpand(S, CommandLineFilename) then
      CommandLineFilename := S;
    Inc(I);
  end;
  if (CommandLineCompile and CommandLineWizard) or
     ((CommandLineCompile or CommandLineWizard) and (CommandLineFilename = '')) then
    Error;
end;

begin
  {$IFNDEF STATICCOMPILER}
  try
    InitISCmplrLibrary;
  except
    begin
      MessageBox(0, PChar(LFmtMessage(SCompilerLibraryLoadError, [ISCmplrDLL, GetExceptMessage])
        {$IFDEF DEBUG} + #13#10#13#10'Did you build the ISCmplr project?' {$ENDIF}), nil, MB_OK or MB_ICONSTOP);
      Halt(3);
    end;
  end;
  {$ENDIF}

  try
    InitIsscintLibrary;
  except
    begin
      MessageBox(0, PChar(LFmtMessage(SCompilerLibraryLoadError, [IsscintDLL, GetExceptMessage])
        {$IFDEF DEBUG} + #13#10#13#10'Did you run Projects\Bin\synch-isfiles.bat as instructed in README.md?' {$ENDIF}), nil, MB_OK or MB_ICONSTOP);
      Halt(4);
    end;
  end;

  {$IFDEF DEBUG}
  ReportMemoryLeaksOnShutdown := True;
  {$ENDIF}

  SetAppUserModelID;
  CreateMutexes;
  Application.Initialize;
  CheckParams;

  { Done after CheckParams because it expands the script filename }
  if not SetCurrentDir(PathExtractDir(NewParamStr(0))) then
    SetCurrentDir(GetSystemDir);

  RegisterApplicationRestart;

  if not CommandLineWizard then
    Application.MainFormOnTaskBar := True;

  { The 'with' is so that the Delphi IDE doesn't mess with these }
  with Application do begin
    if CommandLineWizard then
      Title := CommandLineWizardName
    else
      Title := LFmtMessage(SCompilerFormCaption);
  end;

  { Don't allow VCL Styles to style menus using owner drawing. Instead we get native dark menus
    using SetPreferredAppMode and FlushMenuThemes in IDE.MainForm. If you get light menus anyway on
    modern Windows then you should update the version check at the bottom of NewUxTheme. Using
    VCL Styles anyway, for example on older versions of Windows, is not the correct approach:
    TSysPopupStyleHook does not support our use of bitmaps set using MIIM_BITMAP on a TMenuItem, nor
    does it support our fake shortcuts set with SetFakeShortCut. }
  TStyleManager.SystemHooks := TStyleManager.SystemHooks - [shMenus]; { This keeps shDialogs and shTooltips }

  { VCL can auto-append shortcut in hints for actions, but we don't want or
    need that. Instead we append them ourselves, using our own NewShortCutToText  }
  Application.HintShortCuts := False;

  Application.CreateForm(TImagesModule, ImagesModule);
  Application.CreateForm(TMainForm, MainForm);
  Application.Run;
end.
