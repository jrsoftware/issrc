#ifndef arch
  #define arch "x64"
#endif
//
[Setup]
AppName=Script.Test
AppVersion=1.0
DefaultDirName={autopf}\Script.Test
OutputDir=.
OutputBaseFilename=Script.Test-Setup
SetupArchitecture={#arch}
Uninstallable=yes
PrivilegesRequired=lowest

#include "Script.ROPS.Test.iss"
#include "Script.ISPP.Test.iss"

[Code]
function SetEnvironmentVariable(lpName, lpValue: String): BOOL;
  external 'SetEnvironmentVariableW@kernel32.dll stdcall';

procedure TestExecAsOriginalUser;
var
  Filename, Params: String;
  ResultCode: Integer;
begin
  { Only this process has the variable. The first Setup process starts the
    "as original user" commands, so those exit with 200. }
  CheckTrue(SetEnvironmentVariable('SCRIPT_TEST_CURRENT_PROCESS', '1'));
  Filename := ExpandConstant('{cmd}');
  Params := '/c if defined SCRIPT_TEST_CURRENT_PROCESS (exit 100) else (exit 200)';

  CheckTrue(Exec(Filename, Params, '', SW_HIDE, ewWaitUntilTerminated, ResultCode));
  CheckEqualsInt64(100, ResultCode);
  CheckTrue(ExecAsOriginalUser(Filename, Params, '', SW_HIDE, ewWaitUntilTerminated, ResultCode));
  CheckEqualsInt64(200, ResultCode);
  CheckTrue(ShellExecAsOriginalUser('open', Filename, Params, '', SW_HIDE, ewWaitUntilTerminated, ResultCode));
  CheckEqualsInt64(200, ResultCode);

  CheckFalse(ExecAsOriginalUser(Filename + '.missing', '', '', SW_HIDE, ewWaitUntilTerminated, ResultCode));
  CheckEqualsInt64(2, ResultCode); { ERROR_FILE_NOT_FOUND }
end;

function InitializeSetup: Boolean;
var
  ResultText: String;
begin
  try
    ROPS_RunAllTests;
    TestExecAsOriginalUser;
    ResultText := 'OK';
  except
    ResultText := GetExceptionMessage;
  end;
  Log(ResultText);
  SaveStringToFile(ExpandConstant('{src}\Script.Test-Result.txt'), ResultText, False);
  Result := False;
end;
