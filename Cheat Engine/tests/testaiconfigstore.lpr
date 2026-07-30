program testaiconfigstore;

{$mode objfpc}{$H+}

// Test-first console runner for AIConfigStore.pas.
// On Windows: exercises DPAPI round-trip, ciphertext secrecy, corruption, atomicity,
//   GUID persistence, active-by-ID, bounds/invalid-settings rejection, and public
//   I/O exception containment.
// On non-Windows: asserts an explicit unsupported error and NO plaintext file.

uses
  SysUtils, Classes, AIConfig, AIConfigStore;

const
  // Two fixed valid GUIDs for crafting deterministic untrusted documents.
  GID_A = '{aaaaaaaa-1111-2222-3333-444444444444}';
  GID_B = '{bbbbbbbb-1111-2222-3333-444444444444}';

var
  Failures: integer = 0;

procedure Check(cond: boolean; const msg: string);
begin
  if cond then
    writeln('  PASS: ', msg)
  else
  begin
    writeln('  FAIL: ', msg);
    Inc(Failures);
  end;
end;

procedure Skip(const msg: string);
begin
  writeln('  SKIP: ', msg);
end;

function MakeSettings: TAISettings;
var p: TAIProvider;
begin
  Result := TAISettings.Create;
  p := TAIProvider.Create;
  p.Name := 'OpenAI';
  p.Protocol := apOpenAI;
  p.BaseURL := 'https://api.openai.com/v1';
  p.APIKey := 'sk-SUPERSECRET-abc123';
  p.Models.Add('gpt-4o');
  p.Models.Add('gpt-4o-mini');
  p.DefaultModel := 'gpt-4o';
  p.TimeoutMS := 30000;
  Result.AddProvider(p);
  Result.ActiveProviderID := p.ID;
end;

function TempFile: string;
begin
  Result := IncludeTrailingPathDelimiter(GetTempDir) + 'ce-ai-test-' +
            IntToStr(GetProcessID) + '.config';
end;

function ReadAllBytesAsString(const fn: string): rawbytestring;
var fs: TFileStream;
begin
  Result := '';
  fs := TFileStream.Create(fn, fmOpenRead or fmShareDenyNone);
  try
    SetLength(Result, fs.Size);
    if fs.Size > 0 then
      fs.ReadBuffer(Result[1], fs.Size);
  finally fs.Free; end;
end;

procedure Cleanup(const fn: string);
begin
  if FileExists(fn) then DeleteFile(fn);
  if FileExists(fn + '.tmp') then DeleteFile(fn + '.tmp');
  if FileExists(fn + '.bak') then DeleteFile(fn + '.bak');
end;

procedure WriteFileBytes(const fn: string; const data: rawbytestring);
var fs: TFileStream;
begin
  fs := TFileStream.Create(fn, fmCreate);
  try
    if Length(data) > 0 then fs.WriteBuffer(data[1], Length(data));
  finally fs.Free; end;
end;

{$ifdef windows}
procedure TestRoundTrip(const fn: string);
var s, loaded: TAISettings; err: string; ok: boolean; savedID: string;
begin
  writeln('TestRoundTrip');
  s := MakeSettings;
  savedID := s.Providers[0].ID;
  try
    Check(AIConfigStore_Save(s, fn, err), 'save succeeds ('+err+')');
    Check(FileExists(fn), 'config file created');
  finally s.Free; end;

  loaded := nil;
  ok := AIConfigStore_Load(loaded, fn, err);
  try
    Check(ok and (loaded <> nil), 'load succeeds ('+err+')');
    if loaded <> nil then
    begin
      Check(loaded.Count = 1, 'one provider loaded');
      Check(loaded.Providers[0].Name = 'OpenAI', 'provider name round-trips');
      Check(loaded.Providers[0].ID = savedID, 'provider GUID ID round-trips');
      Check(loaded.ActiveProviderID = savedID, 'ActiveProviderID round-trips');
      Check(loaded.IndexOfID(savedID) = 0, 'active ID resolves after load');
      Check(loaded.Providers[0].APIKey = 'sk-SUPERSECRET-abc123', 'api key round-trips');
      Check(loaded.Providers[0].BaseURL = 'https://api.openai.com/v1', 'base url round-trips');
      Check(loaded.Providers[0].Models.Count = 2, 'models round-trip');
      Check(loaded.Providers[0].DefaultModel = 'gpt-4o', 'default model round-trips');
      Check(loaded.Providers[0].TimeoutMS = 30000, 'timeout round-trips');
    end;
  finally loaded.Free; end;
end;

procedure TestActiveByIdSurvivesRename(const fn: string);
var s, loaded: TAISettings; err: string; id: string;
begin
  writeln('TestActiveByIdSurvivesRename');
  s := MakeSettings;
  id := s.Providers[0].ID;
  try
    s.Providers[0].Name := 'My Renamed Provider';   // rename the display name
    Check(AIConfigStore_Save(s, fn, err), 'save after rename ('+err+')');
  finally s.Free; end;

  loaded := nil;
  if AIConfigStore_Load(loaded, fn, err) then
  try
    Check(loaded.ActiveProviderID = id, 'active still bound to ID after rename+reload');
    Check(loaded.Providers[0].Name = 'My Renamed Provider', 'renamed name persisted');
    Check(loaded.IndexOfID(loaded.ActiveProviderID) = 0, 'active ID resolves post-rename');
  finally loaded.Free; end
  else
    Check(False, 'reload after rename ('+err+')');
end;

procedure TestCiphertextSecrecy(const fn: string);
var s: TAISettings; err: string; raw: rawbytestring;
begin
  writeln('TestCiphertextSecrecy');
  s := MakeSettings;
  try
    Check(AIConfigStore_Save(s, fn, err), 'save for secrecy check ('+err+')');
  finally s.Free; end;
  raw := ReadAllBytesAsString(fn);
  Check(Copy(raw, 1, 8) = 'CEAICFG1', 'file starts with magic CEAICFG1');
  Check(Pos('sk-SUPERSECRET', raw) = 0, 'api key not present as plaintext');
  Check(Pos('gpt-4o', raw) = 0, 'model name not present as plaintext');
  Check(Pos('api.openai.com', raw) = 0, 'base url not present as plaintext');
  Check(Pos('OpenAI', raw) = 0, 'provider name not present as plaintext');
end;

// Encrypt an arbitrary plaintext INT document into a valid-magic file, so we can
// test that the LOAD path validates the decrypted settings and bounds. Uses the
// public Save of a real settings object as the "known good", then rebuilds a
// tampered plaintext by round-tripping through a helper settings we craft.
// Simpler: build files with Save, then overwrite is not possible (encrypted).
// So we exercise invalid-content via bounds using specially built settings that
// pass the model/timeouts but whose serialized form we can't easily mutate.
// Instead we validate the load-time guards through DeserializeFromText indirectly:
// we save a good file and confirm a mutated *ciphertext* is rejected (corruption),
// and separately confirm that a settings object failing Validate is refused at Save.

procedure TestCorruptData(const fn: string);
var loaded: TAISettings; err: string; fs: TFileStream; junk: rawbytestring;
begin
  writeln('TestCorruptData');

  fs := TFileStream.Create(fn + '.corrupt', fmCreate);
  try fs.WriteBuffer('CEAICFG1'[1], 8); finally fs.Free; end;
  loaded := TAISettings(Pointer(1));
  Check(not AIConfigStore_Load(loaded, fn + '.corrupt', err), 'truncated file rejected');
  Check(loaded = nil, 'truncated load returns nil settings (no partial)');
  Check(err <> '', 'truncated failure has explicit message');
  DeleteFile(fn + '.corrupt');

  junk := 'NOTMAGIC' + StringOfChar('x', 64);
  fs := TFileStream.Create(fn + '.corrupt', fmCreate);
  try fs.WriteBuffer(junk[1], Length(junk)); finally fs.Free; end;
  loaded := TAISettings(Pointer(1));
  Check(not AIConfigStore_Load(loaded, fn + '.corrupt', err), 'bad magic rejected');
  Check(loaded = nil, 'bad-magic load returns nil settings');
  DeleteFile(fn + '.corrupt');

  junk := 'CEAICFG1' + StringOfChar(#7, 96);
  fs := TFileStream.Create(fn + '.corrupt', fmCreate);
  try fs.WriteBuffer(junk[1], Length(junk)); finally fs.Free; end;
  loaded := TAISettings(Pointer(1));
  Check(not AIConfigStore_Load(loaded, fn + '.corrupt', err), 'garbage ciphertext rejected');
  Check(loaded = nil, 'garbage load returns nil settings (no partial)');
  DeleteFile(fn + '.corrupt');
end;

// Round-trip through the store using a plaintext we control, to prove the LOAD
// path validates the deserialized settings (bounds, blanks) rather than trusting
// the file. We reach the internal (de)serialization via the public helpers exposed
// for testing.
// Helper: build one provider section body (no [provider0] header), so tests vary
// only what they mean to. Caller supplies the id/model lines.
function Prov(const idLine, extra: string): string;
begin
  Result := 'name=X'#10'protocol=openai'#10'baseurl=https://a.b'#10 +
            'apikey=k'#10'defaultmodel=m'#10'timeout=30000'#10 + idLine + extra;
end;

procedure LoadCrafted(const fn, doc, why: string; expectOk: boolean);
var err: string; loaded: TAISettings; enc: rawbytestring;
begin
  enc := AIConfigStore_TestEncrypt(doc, err);
  Check(enc <> '', 'test-encrypt helper available for: '+why);
  WriteFileBytes(fn + '.u', enc);
  loaded := TAISettings(Pointer(1));   // poison to prove failure nils it
  if expectOk then
  begin
    Check(AIConfigStore_Load(loaded, fn + '.u', err), why + ' ('+err+')');
    if (loaded <> nil) and (loaded <> TAISettings(Pointer(1))) then loaded.Free;
  end
  else
  begin
    Check(not AIConfigStore_Load(loaded, fn + '.u', err), why);
    Check(loaded = nil, why + ' -> nil settings');
  end;
  DeleteFile(fn + '.u');
end;

procedure TestUntrustedContent(const fn: string);
begin
  writeln('TestUntrustedContent');

  // absurd provider count -> rejected by load-time bounds
  LoadCrafted(fn, '[settings]'#10'active='#10'count=999999'#10,
    'oversized provider count rejected', False);

  // negative model count
  LoadCrafted(fn, '[settings]'#10'active='#10'count=1'#10 +
    '[provider0]'#10 + Prov('id='+GID_A+#10, 'modelcount=-1'#10),
    'negative model count rejected', False);

  // missing model key (modelcount says 1 but model0 absent)
  LoadCrafted(fn, '[settings]'#10'active='#10'count=1'#10 +
    '[provider0]'#10 + Prov('id='+GID_A+#10, 'modelcount=1'#10),
    'missing/blank model value rejected', False);

  // deserializes but fails Validate (timeout below 5s)
  LoadCrafted(fn, '[settings]'#10'active='#10'count=1'#10 +
    '[provider0]'#10'name=X'#10'protocol=openai'#10'baseurl=https://a.b'#10 +
    'apikey=k'#10'defaultmodel=m'#10'timeout=1000'#10'id='+GID_A+#10 +
    'modelcount=1'#10'model0=m'#10,
    'invalid decrypted settings rejected (timeout<5s)', False);

  // --- Finding B: ID is untrusted -------------------------------------------
  // missing id key must FAIL (not silently mint a replacement)
  LoadCrafted(fn, '[settings]'#10'active='#10'count=1'#10 +
    '[provider0]'#10 + Prov('', 'modelcount=1'#10'model0=m'#10),
    'missing provider id rejected (no silent mint)', False);

  // invalid (non-GUID) id must FAIL
  LoadCrafted(fn, '[settings]'#10'active='#10'count=1'#10 +
    '[provider0]'#10 + Prov('id=not-a-guid'#10, 'modelcount=1'#10'model0=m'#10),
    'invalid provider id rejected', False);

  // duplicate provider IDs must FAIL
  LoadCrafted(fn, '[settings]'#10'active='#10'count=2'#10 +
    '[provider0]'#10 + Prov('id='+GID_A+#10, 'modelcount=1'#10'model0=m'#10) +
    '[provider1]'#10'name=Y'#10'protocol=openai'#10'baseurl=https://c.d'#10 +
    'apikey=k'#10'defaultmodel=m'#10'timeout=30000'#10'id='+GID_A+#10 +
    'modelcount=1'#10'model0=m'#10,
    'duplicate provider ids rejected', False);

  // fully valid crafted document loads
  LoadCrafted(fn, '[settings]'#10'active='+GID_A+#10'count=1'#10 +
    '[provider0]'#10 + Prov('id='+GID_A+#10, 'modelcount=1'#10'model0=m'#10),
    'valid crafted document loads', True);
end;

procedure TestOversizedFile(const fn: string);
var err: string; loaded: TAISettings; fs: TFileStream;
begin
  writeln('TestOversizedFile');
  // Create a sparse file just over the cap: SetSize does not allocate real bytes,
  // and Load must reject on size BEFORE any full read/SetLength.
  fs := TFileStream.Create(fn + '.big', fmCreate);
  try
    fs.WriteBuffer('CEAICFG1'[1], 8);          // valid magic up front
    fs.Size := Int64(8) * 1024 * 1024 + 100;   // > 8 MiB cap, sparse
  finally fs.Free; end;
  loaded := TAISettings(Pointer(1));
  Check(not AIConfigStore_Load(loaded, fn + '.big', err), 'oversized file rejected');
  Check(loaded = nil, 'oversized file -> nil settings');
  Check(Pos('size', LowerCase(err)) > 0, 'oversized error mentions size: '+err);
  DeleteFile(fn + '.big');
end;

// Finding D: even the validate/clone/serialize/encrypt stages must honor
// False+Error. We cannot easily force those to raise without a seam, but we CAN
// prove the whole public body is exception-safe by feeding a settings whose
// Normalize/Serialize path is exercised and confirming a bad path still returns
// cleanly (covered by TestPublicIOExceptionContainment). Here we additionally
// confirm nil settings never leaks on any Save failure.
procedure TestSaveNeverPartialOnFailure(const fn: string);
var s: TAISettings; err: string;
begin
  writeln('TestSaveNeverPartialOnFailure');
  s := MakeSettings;
  try
    // bad path: encryption succeeds, file write fails -> False, original absent
    Check(not AIConfigStore_Save(s, 'Z:\nope\deep\x.config', err), 'save to bad path fails');
    Check(err <> '', 'bad-path save explicit ('+err+')');
    Check(not FileExists('Z:\nope\deep\x.config'), 'no file created at bad path');
    Check(not FileExists('Z:\nope\deep\x.config.tmp'), 'no tmp leaked at bad path');
  finally s.Free; end;
end;

// Finding E: when promotion fails AND rollback fails, the original config must
// remain recoverable (in .bak) and the error must say so — never a bare generic
// "could not replace". We force this via the test-only rename seam: fail every
// rename whose destination is the final FileName (breaks promote + rollback).
var
  gFailDest: string;

function FailingRename(const src, dst: string): boolean;
begin
  if (gFailDest <> '') and SameText(dst, gFailDest) then
    Result := False           // simulate MoveFile failure on the final target
  else
    Result := RenameFile(src, dst);
end;

procedure TestRollbackFailureReported(const fn: string);
var s: TAISettings; err: string; target: string;
begin
  writeln('TestRollbackFailureReported');
  target := fn + '.rb';
  // seed an existing valid config so a .bak will be created during save
  s := MakeSettings;
  try
    Check(AIConfigStore_Save(s, target, err), 'seed save ('+err+')');
  finally s.Free; end;

  gFailDest := target;
  AIConfigStore_TestSetRenameHook(@FailingRename);
  try
    s := MakeSettings;
    try
      s.Providers[0].APIKey := 'sk-NEW';
      Check(not AIConfigStore_Save(s, target, err), 'save fails when promote+rollback fail');
      Check(Pos('.bak', err) > 0, 'error names recoverable .bak: '+err);
      Check(FileExists(target + '.bak'), 'original preserved in .bak');
    finally s.Free; end;
  finally
    AIConfigStore_TestSetRenameHook(nil);   // restore real RenameFile
    gFailDest := '';
  end;

  // Recover the original by hand and confirm it still loads (proves .bak intact).
  if FileExists(target) then DeleteFile(target);
  RenameFile(target + '.bak', target);
  s := nil;
  Check(AIConfigStore_Load(s, target, err), 'recovered .bak loads ('+err+')');
  if s <> nil then s.Free;
  Cleanup(target);
end;

procedure TestSaveRejectsInvalid(const fn: string);
var s: TAISettings; err: string;
begin
  writeln('TestSaveRejectsInvalid');
  s := MakeSettings;
  try
    s.Providers[0].TimeoutMS := 1000;   // below 5s -> invalid
    Check(not AIConfigStore_Save(s, fn + '.inv', err), 'Save refuses invalid settings');
    Check(err <> '', 'invalid-save has explicit message: '+err);
    Check(not FileExists(fn + '.inv'), 'no file written for invalid settings');
  finally s.Free; end;
end;

procedure TestSaveDoesNotMutateCaller(const fn: string);
var s: TAISettings; err: string;
begin
  writeln('TestSaveDoesNotMutateCaller');
  s := MakeSettings;
  try
    s.Providers[0].BaseURL := 'https://api.openai.com/v1///';  // needs normalization
    Check(AIConfigStore_Save(s, fn, err), 'save normalizes internally ('+err+')');
    Check(s.Providers[0].BaseURL = 'https://api.openai.com/v1///',
      'caller BaseURL not mutated by Save');
  finally s.Free; end;
end;

procedure TestPublicIOExceptionContainment(const fn: string);
var s, loaded: TAISettings; err: string; dir: string;
begin
  writeln('TestPublicIOExceptionContainment');

  // Save into a non-existent directory: must return False+Error, not raise.
  s := MakeSettings;
  try
    err := '';
    Check(not AIConfigStore_Save(s, 'Z:\no-such-dir\nested\ce-ai.config', err),
      'Save to bad path returns False (no exception escaped)');
    Check(err <> '', 'bad-path save has explicit message: '+err);
  finally s.Free; end;

  // Load a path that is a directory: must return False+Error+nil, not raise.
  dir := IncludeTrailingPathDelimiter(GetTempDir) + 'ce-ai-dir-' + IntToStr(GetProcessID);
  ForceDirectories(dir);
  loaded := TAISettings(Pointer(1));
  Check(not AIConfigStore_Load(loaded, dir, err), 'Load of a directory returns False');
  Check(loaded = nil, 'Load of a directory returns nil settings');
  Check(err <> '', 'directory-load has explicit message: '+err);
  RemoveDir(dir);

  // Load a missing file
  loaded := TAISettings(Pointer(1));
  Check(not AIConfigStore_Load(loaded, fn + '.absent', err), 'Load of missing file returns False');
  Check(loaded = nil, 'missing-file load returns nil settings');
end;

procedure TestAtomicOverwrite(const fn: string);
var s: TAISettings; err: string; loaded: TAISettings;
begin
  writeln('TestAtomicOverwrite');
  s := MakeSettings;
  try
    Check(AIConfigStore_Save(s, fn, err), 'first save ('+err+')');
    s.Providers[0].APIKey := 'sk-SECOND-key';
    Check(AIConfigStore_Save(s, fn, err), 'second save overwrites ('+err+')');
  finally s.Free; end;
  Check(not FileExists(fn + '.tmp'), 'no leftover .tmp after save');

  loaded := nil;
  if AIConfigStore_Load(loaded, fn, err) then
  try
    Check(loaded.Providers[0].APIKey = 'sk-SECOND-key', 'overwrite persisted new value');
  finally loaded.Free; end
  else
    Check(False, 'reload after overwrite ('+err+')');
end;
{$endif}

{$ifndef windows}
procedure TestUnsupported(const fn: string);
var s, loaded: TAISettings; err: string;
begin
  writeln('TestUnsupported (non-Windows)');
  s := MakeSettings;
  try
    err := '';
    Check(not AIConfigStore_Save(s, fn, err), 'save reports unsupported on non-Windows');
    Check(err <> '', 'unsupported save has explicit message: '+err);
    Check(not FileExists(fn), 'no file written on unsupported platform (no plaintext fallback)');
  finally s.Free; end;

  loaded := TAISettings(Pointer(1));
  Check(not AIConfigStore_Load(loaded, fn, err), 'load reports unsupported on non-Windows');
  Check(loaded = nil, 'unsupported load returns nil settings');
end;
{$endif}

var
  fn: string;
begin
  writeln('=== AIConfigStore tests ===');
  fn := TempFile;
  Cleanup(fn);
  try
    {$ifdef windows}
    TestRoundTrip(fn);
    TestActiveByIdSurvivesRename(fn);
    TestCiphertextSecrecy(fn);
    TestCorruptData(fn);
    TestUntrustedContent(fn);
    TestOversizedFile(fn);
    TestSaveNeverPartialOnFailure(fn);
    TestRollbackFailureReported(fn);
    TestSaveRejectsInvalid(fn);
    TestSaveDoesNotMutateCaller(fn);
    TestPublicIOExceptionContainment(fn);
    TestAtomicOverwrite(fn);
    {$else}
    Skip('DPAPI is Windows-only; running non-Windows unsupported-path checks.');
    TestUnsupported(fn);
    {$endif}
  finally
    Cleanup(fn);
  end;
  writeln;
  if Failures = 0 then
    writeln('ALL PASSED')
  else
  begin
    writeln(Failures, ' FAILURE(S)');
    ExitCode := 1;
  end;
end.
