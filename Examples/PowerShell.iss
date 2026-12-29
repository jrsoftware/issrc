; -- PowerShell.iss --
; Demonstrates calling PowerShell at compile time and at run time.
; At compile time it first generates a random password and then it shows it and copies it to the clipboard.
; At run time it shows the serial number of the system.
; Also demonstrates the OnLog parameter for [Run] section entries.
;
; SECURITY: Setup normally runs elevated, and so does the PowerShell code it starts. If you use this technique:
; -Use an absolute path to powershell.exe, and use -NoProfile to skip profile scripts, which the user can edit.
; -Keep values the user can influence, such as {app}, out of the command text. PowerShell can run part of
;  such a value as code. To pass a directory, use WorkingDir and [Environment]::CurrentDirectory, as shown
;  in the [Run] section below.
; -If the command doesn't need administrative privileges, use the runasoriginaluser flag or, in [Code],
;  ExecAsOriginalUser. Neither supports logging the output.

; SEE THE DOCUMENTATION FOR DETAILS ON CREATING .ISS SCRIPT FILES!

#define PowerShellExe "WindowsPowerShell\v1.0\powershell.exe"
#define PowerShellCommandParam "-NoProfile -ExecutionPolicy Bypass -Command"

#define ExecPowerShell(str Command) \
  Local[0] = PowerShellCommandParam + " " + AddQuotes(Command), \
  Message("Executing PowerShell command: " + Local[0]), \
  ExecAndGetFirstLine(AddBackslash(SysPath) + PowerShellExe, Local[0])

#define Password ExecPowerShell( \
  "Add-Type -AssemblyName 'System.Web';" + \
  "[System.Web.Security.Membership]::GeneratePassword(12, 4);")

#call ExecPowerShell( \
  "$Password = '" + Password + "';" + \
  "Set-Clipboard -Value $Password;" + \
  "Add-Type -AssemblyName System.Windows.Forms;" + \
  "[System.Windows.Forms.MessageBox]::Show(" + \
    "'The generated password (copied to clipboard) is: ' + $Password + '" + NewLine + NewLine + \
    "Click OK to continue.', 'ISPP')")

[Setup]
AppName=My Program
AppVersion=1.5
WizardStyle=modern dynamic
DefaultDirName={autopf}\My Program
DefaultGroupName=My Program
UninstallDisplayIcon={app}\MyProg.exe
Compression=lzma2
SolidCompression=yes
OutputDir=userdocs:Inno Setup Examples Output
Password={#Password}

[Files]
Source: "MyProg.exe"; DestDir: "{app}"
Source: "MyProg.chm"; DestDir: "{app}"
Source: "Readme.txt"; DestDir: "{app}"; Flags: isreadme

[Icons]
Name: "{group}\My Program"; Filename: "{app}\MyProg.exe"

[Run]
Filename: "{sys}\{#PowerShellExe}"; Parameters: "{#PowerShellCommandParam} ""Get-ChildItem -LiteralPath ([Environment]::CurrentDirectory) -Filter 'd*' | ForEach-Object {{ $_.Name }"""; \
  WorkingDir: "{sys}"; StatusMsg: "Listing System32\d* files..."; OnLog: RunOnLog; Flags: runhidden logoutput

[Code]
procedure RunOnLog(const S: String; const Error, FirstLine: Boolean);
begin
  if not Error then begin
    if FirstLine then
      Log('Output:');
    WizardForm.StatusLabel.Caption := 'Found: ' + S;
    Log(S);
  end;
end;

var
  Line: String;

procedure ExecAndGetFirstLineLog(const S: String; const Error, FirstLine: Boolean);
begin
  if not Error and (Line = '') and (Trim(S) <> '') then
    Line := S; { First non-empty line found, store it }
  Log('Exec output: ' + S);
end;

function ExecAndGetFirstLine(const Filename, Params, WorkingDir: String; var ResultCode: Integer): String;
begin
  Line := '';
  try
    ExecAndLogOutput(Filename, Params, WorkingDir, SW_SHOWNORMAL, ewWaitUntilTerminated, ResultCode, @ExecAndGetFirstLineLog);
  except
    Log(GetExceptionMessage);
  end;
  Result := Line;
end;

function ExecPowerShell(const Command: String): String;
var
  FullCommand: String;
  ResultCode: Integer;
begin
  FullCommand := '{#PowerShellCommandParam} ' + AddQuotes(Command);
  Log('Executing PowerShell command: ' + FullCommand);
  Result := ExecAndGetFirstLine(ExpandConstant('{sys}\{#PowerShellExe}'), FullCommand, '', ResultCode);
end;

function InitializeSetup: Boolean;
var
  SerialNumber: String;
begin
  SerialNumber := ExecPowerShell('Get-WmiObject -Class Win32_BIOS | Select-Object -ExpandProperty SerialNumber');
  MsgBox(Format('Serial number: %s'#10#10'Click OK to continue.', [SerialNumber]), mbInformation, MB_OK);
  Result := True;
end;