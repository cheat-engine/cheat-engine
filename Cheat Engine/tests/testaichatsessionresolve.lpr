program testaichatsessionresolve;

{$mode objfpc}{$H+}

uses
  SysUtils, AIConfig, AIClient, AIChatSession;

var
  Failures: Integer = 0;

procedure Check(Cond: Boolean; const Msg: string);
begin
  if not Cond then
  begin
    Inc(Failures);
    WriteLn('FAIL: ', Msg);
  end;
end;

// Fresh settings with one active provider carrying case-distinct models foo/Foo/gpt-4o
// (default gpt-4o). APIKey defaults to a sentinel the tests scan exception text for.
function MakeSettings: TAISettings;
var p: TAIProvider;
begin
  Result := TAISettings.Create;
  try
    p := TAIProvider.Create;
    p.Name := 'OpenAI';
    p.Protocol := apOpenAI;
    p.BaseURL := 'https://api.openai.com/v1';
    p.APIKey := 'secret-key-123';
    p.Models.Add('foo');
    p.Models.Add('Foo');
    p.Models.Add('gpt-4o');
    p.DefaultModel := 'gpt-4o';
    Result.AddProvider(p);
    Result.ActiveProviderID := p.ID;
  except
    Result.Free;
    raise;
  end;
end;

// Blank request -> default; exact case match honored; wrong case rejected, no session.
procedure TestDefaultAndCase;
var Settings: TAISettings; s: TAIChatSession; raised: Boolean;
begin
  Settings := MakeSettings;
  try
    s := TAIChatSession.Create(Settings, '');
    try
      Check(s.Model = 'gpt-4o', 'blank request should resolve default gpt-4o');
    finally
      s.Free;
    end;

    s := TAIChatSession.Create(Settings, 'Foo');
    try
      Check(s.Model = 'Foo', 'requested Foo should resolve exact Foo');
    finally
      s.Free;
    end;

    s := nil;
    raised := False;
    try
      s := TAIChatSession.Create(Settings, 'FOO');
    except
      raised := True;
    end;
    Check(raised, 'requested FOO should raise');
    Check(s = nil, 'session object should remain nil after case-mismatch raise');
    s.Free;
  finally
    Settings.Free;
  end;
end;

// Each invalid configuration must raise, with a nonblank, key-free message and no
// session left dangling.
procedure ExpectRaise(Settings: TAISettings; const RequestedModel: UTF8String;
  const Msg: string);
var s: TAIChatSession; raised: Boolean; emsg: string;
begin
  s := nil;
  raised := False;
  emsg := '';
  try
    s := TAIChatSession.Create(Settings, RequestedModel);
  except
    on E: Exception do
    begin
      raised := True;
      emsg := E.Message;
    end;
  end;
  Check(raised, Msg + ': should raise');
  Check(s = nil, Msg + ': no session should escape');
  Check(Trim(emsg) <> '', Msg + ': exception message should be nonblank');
  Check(Pos('secret-key-123', emsg) = 0, Msg + ': exception message must not leak API key');
  s.Free;
end;

procedure TestInvalidInputs;
var Settings: TAISettings;
begin
  ExpectRaise(nil, 'gpt-4o', 'nil settings');

  Settings := MakeSettings;
  try
    Settings.ActiveProviderID := '';
    ExpectRaise(Settings, 'gpt-4o', 'blank ActiveProviderID');
  finally
    Settings.Free;
  end;

  Settings := MakeSettings;
  try
    Settings.ActiveProviderID := '{00000000-0000-0000-0000-000000000000}';
    ExpectRaise(Settings, 'gpt-4o', 'unknown ActiveProviderID');
  finally
    Settings.Free;
  end;

  Settings := MakeSettings;
  try
    Settings.Providers[0].DefaultModel := '';
    ExpectRaise(Settings, '', 'blank DefaultModel with blank request');
  finally
    Settings.Free;
  end;

  Settings := MakeSettings;
  try
    Settings.Providers[0].DefaultModel := 'missing';
    ExpectRaise(Settings, '', 'DefaultModel missing');
  finally
    Settings.Free;
  end;

  Settings := MakeSettings;
  try
    ExpectRaise(Settings, 'missing', 'requested missing');
  finally
    Settings.Free;
  end;
end;

// A clone fault inside the constructor must raise, allocate nothing net, and leave the
// source provider untouched and reusable.
procedure TestCloneFailure;
var Settings: TAISettings; s: TAIChatSession; raised: Boolean;
    baseline: Integer;
begin
  Settings := MakeSettings;
  try
    baseline := AIConfigTestLiveCloneAllocations;

    s := nil;
    raised := False;
    AIConfigTestSetCloneFailureCountdown(1);
    try
      try
        s := TAIChatSession.Create(Settings, 'gpt-4o');
      except
        raised := True;
      end;
    finally
      AIConfigTestSetCloneFailureCountdown(0);
    end;
    Check(raised, 'clone fault should raise');
    Check(s = nil, 'no session should escape a clone fault');
    Check(AIConfigTestLiveCloneAllocations = baseline,
      'clone fault should leave live clone allocations at baseline');

    { Source provider survives intact and usable. }
    Check(Settings.Providers[0].Name = 'OpenAI', 'source provider name should be unchanged');
    Check(Settings.Providers[0].APIKey = 'secret-key-123', 'source provider key should be unchanged');

    s := TAIChatSession.Create(Settings, 'gpt-4o');
    try
      Check(s.Model = 'gpt-4o', 'source should still build a session after a clone fault');
    finally
      s.Free;
    end;
  finally
    Settings.Free;
  end;
end;

// Two sessions off the same source own independent clients and histories.
procedure TestDistinctSessions;
var Settings: TAISettings; a, b: TAIChatSession;
begin
  Settings := MakeSettings;
  try
    a := TAIChatSession.Create(Settings, 'gpt-4o');
    try
      b := TAIChatSession.Create(Settings, 'gpt-4o');
      try
        Check(a.TestClient <> b.TestClient, 'sessions should own distinct clients');
        Check(a.History <> b.History, 'sessions should own distinct histories');
      finally
        b.Free;
      end;
    finally
      a.Free;
    end;
  finally
    Settings.Free;
  end;
end;

var
  Settings: TAISettings;
  p: TAIProvider;
  s: TAIChatSession;
begin
  { Existing happy-path tracer: resolve, then mutate source and confirm the snapshot held. }
  Settings := TAISettings.Create;
  try
    p := TAIProvider.Create;
    p.Name := 'OpenAI';
    p.Protocol := apOpenAI;
    p.BaseURL := 'https://api.openai.com/v1';
    p.APIKey := 'dummy-key';
    p.Models.Add('gpt-4o');
    p.DefaultModel := 'gpt-4o';
    Settings.AddProvider(p);
    Settings.ActiveProviderID := p.ID;

    s := TAIChatSession.Create(Settings, 'gpt-4o');

    { Mutate provider after session construction; session must have resolved. }
    p.Models.Clear;
    p.Models.Add('gpt-3.5');
    p.DefaultModel := 'gpt-3.5';

    Check(s.Model = 'gpt-4o', 'session.Model should be gpt-4o');
    Check(s.TestClient <> nil, 'session.TestClient should not be nil');
    Check(s.History <> nil, 'session.History should not be nil');
    Check(s.History.Count = 0, 'session.History.Count should be 0');

    FreeAndNil(s);
  finally
    Settings.Free;
  end;

  TestDefaultAndCase;
  TestInvalidInputs;
  TestCloneFailure;
  TestDistinctSessions;

  if Failures = 0 then
    WriteLn('ALL PASSED')
  else
    ExitCode := 1;
end.
