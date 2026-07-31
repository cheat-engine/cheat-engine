program testaiconfig;

{$mode objfpc}{$H+}

// Test-first console runner for AIConfig.pas.
// Assert-based: any failed Check sets ExitCode=1 and the run halts non-zero.

uses
  SysUtils, Classes, AIConfig;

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

function MakeValidProvider: TAIProvider;
begin
  Result := TAIProvider.Create;
  Result.Name := 'OpenAI';
  Result.Protocol := apOpenAI;
  Result.BaseURL := 'https://api.openai.com/v1';
  Result.APIKey := 'sk-test';
  Result.Models.Add('gpt-4o');
  Result.Models.Add('gpt-4o-mini');
  Result.DefaultModel := 'gpt-4o';
  Result.TimeoutMS := 30000;
end;

procedure TestValidProvider;
var p: TAIProvider; err: string;
begin
  writeln('TestValidProvider');
  p := MakeValidProvider;
  try
    Check(p.Validate(err), 'valid provider passes validation ('+err+')');
  finally p.Free; end;
end;

procedure TestGuidId;
var a, b, c: TAIProvider;
begin
  writeln('TestGuidId');
  a := MakeValidProvider;
  b := MakeValidProvider;
  try
    Check(a.ID <> '', 'provider gets a non-empty ID at creation');
    Check(b.ID <> '', 'second provider gets a non-empty ID');
    Check(a.ID <> b.ID, 'two providers have distinct IDs');
    c := a.Clone;
    try
      Check(c.ID = a.ID, 'clone preserves ID');
    finally c.Free; end;
  finally a.Free; b.Free; end;
end;

procedure TestIdValidation;
var p: TAIProvider; s: TAISettings; err: string;
begin
  writeln('TestIdValidation');
  p := MakeValidProvider;
  try
    p.ID := '';
    Check(not p.Validate(err), 'blank ID rejected');
  finally p.Free; end;

  p := MakeValidProvider;
  try
    p.ID := 'not-a-guid';
    Check(not p.Validate(err), 'non-GUID ID rejected');
  finally p.Free; end;

  p := MakeValidProvider;
  try
    p.ID := '{12345678-1234-1234-1234-123456789abc}';
    Check(p.Validate(err), 'well-formed GUID ID accepted ('+err+')');
  finally p.Free; end;

  // duplicate provider IDs rejected at settings level even if names differ
  s := TAISettings.Create;
  try
    s.AddProvider(MakeValidProvider);
    s.AddProvider(MakeValidProvider).Name := 'Second';
    s.Providers[1].ID := s.Providers[0].ID;   // force collision
    Check(not s.Validate(err), 'duplicate provider IDs rejected');
  finally s.Free; end;
end;

procedure TestAuthorityParsing;
var p: TAIProvider; err: string;
begin
  writeln('TestAuthorityParsing');
  // userinfo trick: authority host is remote.example, the @localhost lives in the PATH.
  p := MakeValidProvider;
  try
    p.BaseURL := 'http://remote.example/path@localhost';
    Check(not p.Validate(err), 'userinfo-in-path trick rejected (host is remote)');
  finally p.Free; end;

  // real remote userinfo must not bypass the localhost rule
  p := MakeValidProvider;
  try
    p.BaseURL := 'http://user@remote.example/v1';
    Check(not p.Validate(err), 'remote userinfo does not bypass HTTP-remote rejection');
  finally p.Free; end;

  // 127.0.0.0/8 loopback: 127.0.0.2 is loopback, HTTP allowed
  p := MakeValidProvider;
  try
    p.BaseURL := 'http://127.0.0.2:1234/v1';
    p.APIKey := 'none';
    Check(p.Validate(err), 'HTTP 127.0.0.2 accepted (127/8 loopback) ('+err+')');
  finally p.Free; end;

  // localhost with userinfo over http still fine
  p := MakeValidProvider;
  try
    p.BaseURL := 'http://user:pass@localhost:11434/v1';
    p.APIKey := 'none';
    Check(p.Validate(err), 'http userinfo@localhost accepted ('+err+')');
  finally p.Free; end;

  // 128.x is NOT loopback
  p := MakeValidProvider;
  try
    p.BaseURL := 'http://128.0.0.1/v1';
    Check(not p.Validate(err), 'HTTP 128.0.0.1 rejected (not loopback)');
  finally p.Free; end;
end;

procedure TestNameValidation;
var p: TAIProvider; err: string;
begin
  writeln('TestNameValidation');
  p := MakeValidProvider;
  try
    p.Name := '   ';
    Check(not p.Validate(err), 'blank name rejected');
  finally p.Free; end;
end;

procedure TestApiKeyValidation;
var p: TAIProvider; err: string;
begin
  writeln('TestApiKeyValidation');
  p := MakeValidProvider;
  try
    p.APIKey := '';
    Check(not p.Validate(err), 'empty api key rejected for remote');
  finally p.Free; end;
end;

procedure TestModelsValidation;
var p: TAIProvider; err: string;
begin
  writeln('TestModelsValidation');
  p := MakeValidProvider;
  try
    p.Models.Clear;
    Check(not p.Validate(err), 'no models rejected');
  finally p.Free; end;

  p := MakeValidProvider;
  try
    p.DefaultModel := 'does-not-exist';
    Check(not p.Validate(err), 'default model not in list rejected');
  finally p.Free; end;

  p := MakeValidProvider;
  try
    p.DefaultModel := 'GPT-4O';   // wrong case: default must match exactly
    Check(not p.Validate(err), 'default model matched case-sensitively (wrong case rejected)');
  finally p.Free; end;

  p := MakeValidProvider;
  try
    p.Models.Add('gpt-4o');       // exact duplicate of existing entry
    Check(not p.Validate(err), 'exact duplicate model rejected');
  finally p.Free; end;

  p := MakeValidProvider;
  try
    p.Models.Add('   ');          // whitespace-only entry
    Check(not p.Validate(err), 'blank (whitespace) model rejected');
  finally p.Free; end;

  p := MakeValidProvider;
  try
    p.Models.Add('GPT-4O');       // differs only by case -> NOT a duplicate
    p.DefaultModel := 'gpt-4o';
    Check(p.Validate(err), 'case-different model is not a duplicate ('+err+')');
  finally p.Free; end;
end;

procedure TestTimeoutValidation;
var p: TAIProvider; err: string;
begin
  writeln('TestTimeoutValidation');
  // Contract: 5..300 seconds inclusive == 5000..300000 ms inclusive.
  p := MakeValidProvider;
  try p.TimeoutMS := 4999;   Check(not p.Validate(err), 'timeout 4999ms (just under 5s) rejected'); finally p.Free; end;
  p := MakeValidProvider;
  try p.TimeoutMS := 5000;   Check(p.Validate(err),     'timeout 5000ms (5s) accepted ('+err+')'); finally p.Free; end;
  p := MakeValidProvider;
  try p.TimeoutMS := 300000; Check(p.Validate(err),     'timeout 300000ms (300s) accepted ('+err+')'); finally p.Free; end;
  p := MakeValidProvider;
  try p.TimeoutMS := 300001; Check(not p.Validate(err), 'timeout 300001ms (just over 300s) rejected'); finally p.Free; end;
  p := MakeValidProvider;
  try p.TimeoutMS := 0;      Check(not p.Validate(err), 'timeout 0 rejected'); finally p.Free; end;
end;

procedure TestSchemeRules;
var p: TAIProvider; err: string;
begin
  writeln('TestSchemeRules');
  p := MakeValidProvider;
  try
    p.BaseURL := 'http://api.openai.com/v1';
    Check(not p.Validate(err), 'remote http rejected');
  finally p.Free; end;

  p := MakeValidProvider;
  try
    p.BaseURL := 'http://localhost:11434/v1';
    p.APIKey := 'none';
    Check(p.Validate(err), 'localhost http allowed ('+err+')');
  finally p.Free; end;

  p := MakeValidProvider;
  try
    p.BaseURL := 'http://127.0.0.1:1234';
    p.APIKey := 'none';
    Check(p.Validate(err), '127.0.0.1 http allowed ('+err+')');
  finally p.Free; end;

  p := MakeValidProvider;
  try
    p.BaseURL := 'http://[::1]:8080/v1';
    p.APIKey := 'none';
    Check(p.Validate(err), '[::1] http allowed ('+err+')');
  finally p.Free; end;

  p := MakeValidProvider;
  try
    p.BaseURL := 'ftp://example.com';
    Check(not p.Validate(err), 'non-http(s) scheme rejected');
  finally p.Free; end;

  p := MakeValidProvider;
  try
    p.BaseURL := 'api.openai.com/v1';
    Check(not p.Validate(err), 'missing scheme rejected');
  finally p.Free; end;
end;

procedure TestTrailingSlashNormalization;
var p: TAIProvider;
begin
  writeln('TestTrailingSlashNormalization');
  p := MakeValidProvider;
  try
    p.BaseURL := 'https://api.openai.com/v1///';
    p.Normalize;
    Check(p.BaseURL = 'https://api.openai.com/v1', 'trailing slashes stripped: '+p.BaseURL);
  finally p.Free; end;
end;

procedure TestCloneIsolation;
var a, b: TAIProvider;
begin
  writeln('TestCloneIsolation');
  a := MakeValidProvider;
  try
    b := a.Clone;
    try
      Check(b.Name = a.Name, 'clone copies name');
      Check(b.Models.Count = a.Models.Count, 'clone copies models');
      b.Name := 'changed';
      b.Models.Add('extra');
      Check(a.Name = 'OpenAI', 'original name unaffected by clone mutation');
      Check(a.Models.Count = 2, 'original models unaffected by clone mutation');
      Check(a.Models <> b.Models, 'clone owns a distinct models list');
    finally b.Free; end;
  finally a.Free; end;
end;

procedure TestProviderCloneExceptionSafety;
var a, b: TAIProvider; baseline: integer; raised: boolean; err: string;
begin
  writeln('TestProviderCloneExceptionSafety');
  a := MakeValidProvider;
  b := nil;
  try
    baseline := AIConfigTestLiveCloneAllocations;
    raised := False;
    AIConfigTestSetCloneFailureCountdown(1);
    try
      b := a.Clone;
    except
      on E: Exception do
        raised := E.Message = 'AICONFIG_TEST clone fault';
    end;
    AIConfigTestSetCloneFailureCountdown(0);
    Check(raised, 'provider clone fault raised after clone allocation');
    Check(AIConfigTestLiveCloneAllocations = baseline, 'provider clone allocation cleaned after fault');
    Check((a.Name = 'OpenAI') and (a.Models.Count = 2) and a.Validate(err), 'source provider unchanged and usable after clone fault');

    b := a.Clone;
    try
      Check((b <> nil) and (b.ID = a.ID) and (b.Models.Count = a.Models.Count), 'provider clone succeeds after fault hook reset');
    finally
      FreeAndNil(b);
    end;
    Check(AIConfigTestLiveCloneAllocations = baseline, 'normal provider clone freed back to baseline');
  finally
    AIConfigTestSetCloneFailureCountdown(0);
    a.Free;
  end;
end;

procedure TestSettingsOwnershipAndClone;
var s, c: TAISettings; err: string; id0: string;
begin
  writeln('TestSettingsOwnershipAndClone');
  s := TAISettings.Create;
  try
    s.AddProvider(MakeValidProvider);
    s.AddProvider(MakeValidProvider).Name := 'Second';
    id0 := s.Providers[0].ID;
    s.ActiveProviderID := id0;
    Check(s.Count = 2, 'two providers added');
    Check(s.Validate(err), 'settings valid ('+err+')');
    Check(s.IndexOfID(id0) = 0, 'IndexOfID finds provider by ID');
    Check(s.IndexOfID('no-such-id') = -1, 'IndexOfID returns -1 for unknown ID');

    c := s.Clone;
    try
      Check(c.Count = 2, 'clone has both providers');
      Check(c.ActiveProviderID = id0, 'clone preserves ActiveProviderID');
      Check(c.Providers[0].ID = id0, 'clone preserves provider ID');
      c.Providers[0].Name := 'renamed';
      Check(s.Providers[0].Name = 'OpenAI', 'original provider unaffected by clone mutation');
      Check(c.Providers[0] <> s.Providers[0], 'clone owns distinct provider objects');
    finally c.Free; end;

    // Active selection is by ID and must survive a display-name rename.
    s.Providers[0].Name := 'Renamed Provider';
    Check(s.Validate(err), 'active-by-ID survives provider rename ('+err+')');
    Check(s.IndexOfID(s.ActiveProviderID) = 0, 'active ID still resolves after rename');

    // duplicate display names invalid
    s.Providers[1].Name := 'Renamed Provider';
    Check(not s.Validate(err), 'duplicate provider names rejected');

    // unknown active ID rejected
    s.Providers[1].Name := 'Second';
    s.ActiveProviderID := 'ghost-id';
    Check(not s.Validate(err), 'unknown active provider ID rejected');
  finally
    s.Free;
  end;
  Check(True, 'settings destroyed without error');
end;

procedure TestSettingsCloneExceptionSafety;
var s, c: TAISettings; baseline: integer; raised: boolean; err, id0, id1: string;
begin
  writeln('TestSettingsCloneExceptionSafety');
  s := TAISettings.Create;
  c := nil;
  try
    s.AddProvider(MakeValidProvider);
    s.AddProvider(MakeValidProvider).Name := 'Second';
    id0 := s.Providers[0].ID;
    id1 := s.Providers[1].ID;
    s.ActiveProviderID := id0;
    baseline := AIConfigTestLiveCloneAllocations;
    raised := False;
    AIConfigTestSetCloneFailureCountdown(3);
    try
      c := s.Clone;
    except
      on E: Exception do
        raised := E.Message = 'AICONFIG_TEST clone fault';
    end;
    AIConfigTestSetCloneFailureCountdown(0);
    Check(raised, 'settings clone fault raised after first provider was added');
    Check(AIConfigTestLiveCloneAllocations = baseline, 'settings clone allocations cleaned after fault');
    Check((s.Count = 2) and (s.Providers[0].ID = id0) and (s.Providers[1].ID = id1) and
      (s.ActiveProviderID = id0) and s.Validate(err), 'source settings unchanged and usable after clone fault');

    c := s.Clone;
    try
      Check((c <> nil) and (c.Count = 2) and (c.ActiveProviderID = id0) and
        (c.Providers[0].ID = id0) and (c.Providers[1].ID = id1), 'settings clone succeeds after fault hook reset');
    finally
      FreeAndNil(c);
    end;
    Check(AIConfigTestLiveCloneAllocations = baseline, 'normal settings clone freed back to baseline');
  finally
    AIConfigTestSetCloneFailureCountdown(0);
    s.Free;
  end;
end;

procedure TestProtocolRoundTrip;
var p: TAIProtocol;
begin
  writeln('TestProtocolRoundTrip');
  Check(StrToProtocol(ProtocolToStr(apOpenAI), p) and (p = apOpenAI), 'openai protocol round-trips');
  Check(StrToProtocol(ProtocolToStr(apAnthropic), p) and (p = apAnthropic), 'anthropic protocol round-trips');
  Check(not StrToProtocol('bogus', p), 'unknown protocol string rejected');
end;

begin
  writeln('=== AIConfig tests ===');
  TestValidProvider;
  TestGuidId;
  TestIdValidation;
  TestAuthorityParsing;
  TestNameValidation;
  TestApiKeyValidation;
  TestModelsValidation;
  TestTimeoutValidation;
  TestSchemeRules;
  TestTrailingSlashNormalization;
  TestCloneIsolation;
  TestProviderCloneExceptionSafety;
  TestSettingsOwnershipAndClone;
  TestSettingsCloneExceptionSafety;
  TestProtocolRoundTrip;
  writeln;
  if Failures = 0 then
    writeln('ALL PASSED')
  else
  begin
    writeln(Failures, ' FAILURE(S)');
    ExitCode := 1;
  end;
end.
