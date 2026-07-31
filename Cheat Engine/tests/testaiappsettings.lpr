program testaiappsettings;

{$mode objfpc}{$H+}

// Task 5G1: application-owned AI settings state.
// Windows + DPAPI store (-dAICONFIG_TEST). Exercises the atomic ownership contract:
// missing-file initialize => empty clone; publish takes ownership exactly once and
// clones are deep/non-aliasing; a saved valid config loads and replaces prior state;
// a corrupt file preserves the prior snapshot; publish(nil) is a no-op; finalize is
// idempotent and clone afterward returns a fresh empty object. No plaintext on disk.

uses
  SysUtils, Classes, AIConfig, AIConfigStore, AIAppSettings;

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

function MakeSettings(const AName, AKey: string): TAISettings;
var p: TAIProvider;
begin
  Result := TAISettings.Create;
  p := TAIProvider.Create;
  p.Name := AName;
  p.Protocol := apOpenAI;
  p.BaseURL := 'https://api.openai.com/v1';
  p.APIKey := AKey;
  p.Models.Add('gpt-4o');
  p.DefaultModel := 'gpt-4o';
  p.TimeoutMS := 30000;
  Result.AddProvider(p);
  Result.ActiveProviderID := p.ID;
end;

// Stable order-independent snapshot to compare settings by value.
function Snapshot(s: TAISettings): string;
var i: integer; p: TAIProvider;
begin
  Result := 'active=' + s.ActiveProviderID + '|count=' + IntToStr(s.Count);
  for i := 0 to s.Count - 1 do
  begin
    p := s.Providers[i];
    Result := Result + Format('|[%s;%s;%d;%s;%s;%s;%s]',
      [p.ID, p.Name, Ord(p.Protocol), p.BaseURL, p.APIKey, p.DefaultModel,
       p.Models.CommaText]);
  end;
end;

function TempName(const suffix: string): string;
begin
  Result := IncludeTrailingPathDelimiter(GetTempDir) + 'ce-ai-app-' +
            IntToStr(GetProcessID) + '-' + suffix + '.config';
end;

// --- Test 1: missing file initializes to an empty owned state. ---
procedure TestInitializeMissing;
var fn, err: string; c: TAISettings;
begin
  writeln('TestInitializeMissing');
  fn := TempName('missing');
  if FileExists(fn) then SysUtils.DeleteFile(fn);
  Check(AIAppSettingsInitialize(fn, err), 'initialize on missing file succeeds ('+err+')');
  c := AIAppSettingsClone;
  try
    Check(c <> nil, 'clone is non-nil after missing-file init');
    Check(c.Count = 0, 'missing-file state is empty');
  finally
    c.Free;
  end;
  AIAppSettingsFinalize;
end;

// --- Test 2: publish adopts the object once; clones are deep, non-aliasing. ---
procedure TestPublishOwnershipAndDeepClone;
var err: string; ns, c1, c2: TAISettings; snap: string;
begin
  writeln('TestPublishOwnershipAndDeepClone');
  Check(AIAppSettingsInitialize(TempName('noexist2'), err), 'init empty for publish test');

  ns := MakeSettings('Published', 'sk-published-key');
  snap := Snapshot(ns);
  AIAppSettingsPublish(ns);
  Check(ns = nil, 'publish nils the caller variable (ownership taken)');

  c1 := AIAppSettingsClone;
  c2 := AIAppSettingsClone;
  try
    Check(c1 <> nil, 'clone after publish is non-nil');
    Check(Snapshot(c1) = snap, 'clone reflects the published value');
    Check(c1 <> c2, 'each clone is a distinct object');
    Check(c1.Providers[0] <> c2.Providers[0], 'clones do not share provider objects');
    // Mutating one clone must not affect the owned state or another clone.
    c1.Providers[0].APIKey := 'sk-TAMPERED';
    c2.Free; c2 := AIAppSettingsClone;
    Check(c2.Providers[0].APIKey = 'sk-published-key', 'owned state is not aliased by a clone');
  finally
    c1.Free; c2.Free;
  end;
  AIAppSettingsFinalize;
end;

// --- Test 3: a saved valid config loads and replaces prior state. ---
procedure TestInitializeLoadsAndReplaces;
var fn, err: string; toSave, c: TAISettings; ok: boolean;
begin
  writeln('TestInitializeLoadsAndReplaces');
  fn := TempName('load');
  if FileExists(fn) then SysUtils.DeleteFile(fn);

  // Seed prior state via publish, then load a different config over it.
  Check(AIAppSettingsInitialize(TempName('noexist3'), err), 'init empty pre-load');
  c := MakeSettings('Prior', 'sk-prior');
  AIAppSettingsPublish(c);

  toSave := MakeSettings('Loaded', 'sk-loaded-key');
  try
    ok := AIConfigStore_Save(toSave, fn, err);
    Check(ok, 'saved a valid config ('+err+')');
  finally
    toSave.Free;
  end;

  Check(AIAppSettingsInitialize(fn, err), 'initialize loads the saved config ('+err+')');
  c := AIAppSettingsClone;
  try
    Check(c.Count = 1, 'loaded state has one provider');
    Check(c.Providers[0].Name = 'Loaded', 'loaded state replaced the prior state');
    Check(c.Providers[0].APIKey = 'sk-loaded-key', 'loaded state carries the saved key');
  finally
    c.Free;
  end;
  AIAppSettingsFinalize;
  if FileExists(fn) then SysUtils.DeleteFile(fn);
end;

// --- Test 4: a corrupt file fails initialize and preserves the prior snapshot. ---
procedure TestCorruptPreservesPrior;
var fn, err, priorSnap: string; c: TAISettings; fs: TFileStream; junk: rawbytestring;
begin
  writeln('TestCorruptPreservesPrior');
  fn := TempName('corrupt');

  // Establish a known prior state.
  Check(AIAppSettingsInitialize(TempName('noexist4'), err), 'init empty pre-corrupt');
  c := MakeSettings('KeepMe', 'sk-keepme');
  AIAppSettingsPublish(c);
  c := AIAppSettingsClone;
  priorSnap := Snapshot(c);
  c.Free;

  // Write garbage (valid magic, undecryptable cipher) so Load fails cleanly.
  junk := AICONFIG_MAGIC + 'this-is-not-valid-dpapi-ciphertext';
  fs := TFileStream.Create(fn, fmCreate);
  try
    fs.WriteBuffer(junk[1], Length(junk));
  finally
    fs.Free;
  end;

  Check(not AIAppSettingsInitialize(fn, err), 'initialize on corrupt file fails');
  Check(Trim(err) <> '', 'corrupt-file error is nonblank');

  c := AIAppSettingsClone;
  try
    Check(Snapshot(c) = priorSnap, 'prior state preserved exactly after failed load');
  finally
    c.Free;
  end;
  AIAppSettingsFinalize;
  if FileExists(fn) then SysUtils.DeleteFile(fn);
end;

// --- Test 5: publish(nil) is a no-op. ---
procedure TestPublishNilNoOp;
var err, snap: string; c, nilRef: TAISettings;
begin
  writeln('TestPublishNilNoOp');
  Check(AIAppSettingsInitialize(TempName('noexist5'), err), 'init empty for nil-publish');
  c := MakeSettings('Stable', 'sk-stable');
  AIAppSettingsPublish(c);
  c := AIAppSettingsClone; snap := Snapshot(c); c.Free;

  nilRef := nil;
  AIAppSettingsPublish(nilRef);   // must do nothing
  Check(nilRef = nil, 'publish(nil) leaves the variable nil');

  c := AIAppSettingsClone;
  try
    Check(Snapshot(c) = snap, 'publish(nil) did not change the owned state');
  finally
    c.Free;
  end;
  AIAppSettingsFinalize;
end;

// --- Test 5b: republishing a retained alias of the already-owned object. ---
// A caller keeps a second reference before the first Publish; the second Publish
// must consume the stale alias without freeing/dangling the owned state.
procedure TestRepublishOwnedAlias;
var err, snap: string; primary, alias, c: TAISettings;
begin
  writeln('TestRepublishOwnedAlias');
  Check(AIAppSettingsInitialize(TempName('noexist5b'), err), 'init empty for republish-alias');

  primary := MakeSettings('Aliased', 'sk-aliased-key');
  snap := Snapshot(primary);
  alias := primary;                 // retained alias to the SAME object

  AIAppSettingsPublish(primary);
  Check(primary = nil, 'first publish nils the primary variable');
  Check(alias <> nil, 'alias still references the (now owned) object');

  AIAppSettingsPublish(alias);      // stale alias: must be consumed, not freed
  Check(alias = nil, 'second publish nils the alias variable');

  c := AIAppSettingsClone;
  try
    Check(c <> nil, 'owned state survives the alias republish');
    Check(Snapshot(c) = snap, 'owned state is intact after alias republish');
    Check(c.Providers[0].APIKey = 'sk-aliased-key', 'deep clone carries the value');
  finally
    c.Free;
  end;

  AIAppSettingsFinalize;
  AIAppSettingsFinalize;            // idempotent after the republish path
end;

// --- Test 6: finalize twice, then clone returns a fresh empty object. ---
procedure TestFinalizeIdempotent;
var err: string; c: TAISettings;
begin
  writeln('TestFinalizeIdempotent');
  Check(AIAppSettingsInitialize(TempName('noexist6'), err), 'init for finalize test');
  AIAppSettingsFinalize;
  AIAppSettingsFinalize;   // second call must be safe
  c := AIAppSettingsClone;
  try
    Check(c <> nil, 'clone after double-finalize is non-nil');
    Check(c.Count = 0, 'clone after finalize is a fresh empty object');
  finally
    c.Free;
  end;
end;

begin
  writeln('=== AIAppSettings tests (Task 5G1) ===');
  TestInitializeMissing;
  TestPublishOwnershipAndDeepClone;
  TestInitializeLoadsAndReplaces;
  TestCorruptPreservesPrior;
  TestPublishNilNoOp;
  TestRepublishOwnedAlias;
  TestFinalizeIdempotent;

  writeln;
  if Failures = 0 then
    writeln('ALL PASSED')
  else
  begin
    writeln(Failures, ' FAILURE(S)');
    ExitCode := 1;
  end;
end.
