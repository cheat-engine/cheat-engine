unit AIAppSettings;

{$mode objfpc}{$H+}

// Task 5G1: application-owned AI settings state.
//
// A single process-wide TAISettings (or nil), guarded so callers never touch the
// owned object directly: Clone hands out deep copies, Publish takes ownership of a
// caller-built replacement, and every transition is atomic — the old object is only
// freed AFTER a fully-built successor is in place, so a failed load/initialize
// leaves the prior state byte-for-byte intact.
//
// Module-level state on purpose (no class/interface/factory): there is exactly one
// application config, and a singleton object would only add ceremony. Not
// thread-safe; call from the UI thread. Persistence lives in AIConfigStore.

interface

uses
  AIConfig;

// Build a candidate first; only on success atomically replace and free the old
// state. A missing FileName is NOT an error — the candidate is a new empty settings
// object. A present-but-unreadable/corrupt file fails: returns False with a nonblank
// Error and the prior state is preserved exactly.
function AIAppSettingsInitialize(const FileName: string; out Error: string): boolean;

// Deep clone of the owned state (a fresh empty object if state is nil). Caller owns
// the result. Never returns a reference to the owned object.
function AIAppSettingsClone: TAISettings;

// Atomically adopt NewSettings as the owned state and nil the caller's variable.
// Requires NewSettings <> nil (nil is a no-op). No cloning, no persistence: the
// caller hands over an object it already owns. The prior state is freed after swap.
procedure AIAppSettingsPublish(var NewSettings: TAISettings);

// Free and nil the owned state. Idempotent.
procedure AIAppSettingsFinalize;

implementation

uses
  SysUtils, AIConfigStore;

var
  GState: TAISettings = nil;   // the single owned settings object, or nil

function AIAppSettingsInitialize(const FileName: string; out Error: string): boolean;
var candidate, old: TAISettings;
begin
  Result := False;
  Error := '';
  candidate := nil;
  try
    if not FileExists(FileName) then
      candidate := TAISettings.Create          // missing file => empty state, success
    else if not AIConfigStore_Load(candidate, FileName, Error) then
    begin
      candidate := nil;                         // Load nils Settings on failure; be explicit
      if Error = '' then Error := 'Failed to load AI settings';
      Exit;                                     // prior GState untouched
    end;
  except
    on E: Exception do
    begin
      FreeAndNil(candidate);
      Error := 'Failed to load AI settings';    // never surface a raw message/secret
      Exit;
    end;
  end;

  // Candidate fully built: swap it in, then free the predecessor.
  old := GState;
  GState := candidate;
  old.Free;
  Result := True;
end;

function AIAppSettingsClone: TAISettings;
begin
  if GState = nil then
    Result := TAISettings.Create
  else
    Result := GState.Clone;
end;

procedure AIAppSettingsPublish(var NewSettings: TAISettings);
var old: TAISettings;
begin
  if NewSettings = nil then Exit;   // no-op
  // Stale alias to the already-owned object: consume the caller variable without
  // freeing/replacing GState (freeing here would leave GState dangling).
  if NewSettings = GState then
  begin NewSettings := nil; Exit; end;
  old := GState;
  GState := NewSettings;            // adopt exactly the caller's object (no clone)
  NewSettings := nil;              // caller no longer owns it
  old.Free;                        // free predecessor after the swap
end;

procedure AIAppSettingsFinalize;
begin
  FreeAndNil(GState);   // idempotent: nil-safe, and nils so repeat calls are no-ops
end;

finalization
  AIAppSettingsFinalize;   // last-resort cleanup if a caller forgot
end.
