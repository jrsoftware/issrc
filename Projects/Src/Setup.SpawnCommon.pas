unit Setup.SpawnCommon;

{
  Inno Setup
  Copyright (C) 1997-2026 Jordan Russell
  Portions by Martijn Laan
  For conditions of distribution and use, see LICENSE.TXT.

  Constants and types shared by the SpawnServer and SpawnClient units
}

interface

uses
  Windows, Messages, SHA256, Shared.Struct;

const
  { Spawn client -> spawn server messages }
  WM_SpawnServer_ClientConnected = WM_USER + $155A;
  WM_SpawnServer_ProcessRequest  = WM_USER + $155B;
  WM_SpawnServer_ExitNow         = WM_USER + $155C;

  { Possible codes returned by WM_SpawnServer_ProcessRequest handler }
  SPAWN_MSGRESULT_BASE      = $6C8A5700;
  SPAWN_MSGRESULT_OK        = SPAWN_MSGRESULT_BASE + 1;
  SPAWN_MSGRESULT_NOT_READY = SPAWN_MSGRESULT_BASE + 2;

type
  PSpawnServerSharedMemory = ^TSpawnServerSharedMemory;
  TSpawnServerSharedMemory = record
  public const
    ExpectedVersionNumber = {$IFNDEF WIN64} - {$ENDIF} SetupBinVersion;
    ObjectNamePrefix = 'Local\InnoSetupSpawnSharedMemory-';
    ExtraReservedSize = $10000;
  public type
    TLockState = (smsFree, smsClientPreparing, smsHandOffToServer,
      smsServerProcessing, smsHandBackToClient, smsClientHandlingResult);
    TRequestResult = (smrUnknown, smrInvalidData, smrExecReturned,
      smrOutOfMemory, smrException);
  public
    StructSize: UInt32;
    VersionNumber: Int32;
    [volatile] ServerWnd, FirstProcessWnd, ClientWakeWnd: UInt32;  { HWND }
    [volatile] ClientConnected: ByteBool;
    [volatile] ExitNowRequested: ByteBool;
    [volatile] ExitNowExitCode: DWORD;
    [volatile] LockState: TLockState;
    LockedFields: record
      [volatile] RequestResult: TRequestResult;
      [volatile] ExecResult: ByteBool;
      [volatile] ExecResultCode: DWORD;
      [volatile] DataSize: UInt32;
      [volatile] DataHash: TSHA256Digest;
      [volatile] Data: array[0..$3FFFF] of Byte;
    end;
    function TryChangeLockState(const AFromState, AToState: TLockState): TLockState;
  end;

  { LockState combines a lock and state tracker:
    - TryChangeLockState is used to conditionally assign a new state. Never
      assign to LockState directly.
    - The state only moves forward, except when wrapping around from
      smsClientHandlingResult to smsFree. States are never skipped.
    - In "unlocked" states (see table below), writing/reading LockedFields is
      prohibited. In states where the lock is owned by the "client" or
      "server", the client or server has exclusive access to LockedFields.
    - State advancements are fenced / sequentially consistent. When moving to
      an unlocked state, any changes to LockedFields by the current side are
      made visible first. When moving to a locked state, the current side is
      guaranteed to see the other side's prior changes to LockedFields.

    LockState states:

       State                   | State set by | Lock owned by
      -------------------------+--------------+---------------
       smsFree                 | client       | unlocked
       smsClientPreparing      | client       | client
       smsHandOffToServer      | client       | unlocked
       smsServerProcessing     | server       | server
       smsHandBackToClient     | server       | unlocked
       smsClientHandlingResult | client       | client
  }

implementation

{ TSpawnServerSharedMemory }

function TSpawnServerSharedMemory.TryChangeLockState(const AFromState,
  AToState: TLockState): TLockState;
begin
  Byte(Result) := AtomicCmpExchange(Byte(LockState), Byte(AToState),
    Byte(AFromState));
end;

end.
