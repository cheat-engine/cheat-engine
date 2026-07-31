program testaichatsessionsend;

{$mode objfpc}{$H+}

// TEST-ONLY tracer for TAIChatSession.Send (slice 6A2a). Expected to compile RED
// until Send exists on TAIChatSession. A fake transport (injected under
// -dAICLIENT_TEST via the session's owned client) captures the outbound URL,
// Authorization header, and parsed request model/prompt. It normally answers 200
// with a canned OpenAI reply; when FailTransport is set it fails the round-trip so
// the failure-then-retry path (no history on failure, clean commit on retry) can be
// asserted.

uses
  Classes, SysUtils, fpjson, jsonparser, AIConfig, AIClient, AIChatSession;

var
  Failures: Integer = 0;

  // Capture slots filled by the fake transport on each Send round-trip.
  CapURL: UTF8String = '';
  CapAuth: UTF8String = '';
  CapModel: UTF8String = '';
  CapPrompt: UTF8String = '';

  // Behavior + observability knobs for the fake transport.
  FailTransport: Boolean = False;
  TransportCalls: Integer = 0;

procedure Check(Cond: Boolean; const Msg: string);
begin
  if not Cond then
  begin
    Inc(Failures);
    WriteLn('FAIL: ', Msg);
  end;
end;

// Fake transport: always record what the client sent. When FailTransport, fail the
// round-trip (Status 0, empty response, an ErrorText that embeds the exact key so
// the client's redaction is exercised). Otherwise answer 200 with a valid OpenAI
// reply whose content is the fixed sentinel 'assistant reply'.
function FakeTransport(const AURL: UTF8String; AHeaders: TStrings;
  const ABody: UTF8String; ATimeoutMS: LongWord;
  out AStatus: LongWord; out AResponse, AErrorText: UTF8String): Boolean;
var
  i: integer;
  root: TJSONData;
  msgs: TJSONArray;
begin
  Inc(TransportCalls);

  CapURL := AURL;
  CapAuth := '';
  if AHeaders <> nil then
    for i := 0 to AHeaders.Count - 1 do
      if Pos('Authorization:', AHeaders[i]) = 1 then
        CapAuth := AHeaders[i];

  CapModel := '';
  CapPrompt := '';
  root := GetJSON(ABody);
  try
    CapModel := TJSONObject(root).Get('model', '');
    msgs := TJSONObject(root).Arrays['messages'];
    CapPrompt := TJSONObject(msgs.Items[msgs.Count - 1]).Get('content', '');
  finally
    root.Free;
  end;

  if FailTransport then
  begin
    AStatus := 0;
    AResponse := '';
    AErrorText := 'network failed using secret-key-123';
    Exit(False);
  end;

  AStatus := 200;
  AResponse := '{"choices":[{"message":{"role":"assistant","content":"assistant reply"}}]}';
  AErrorText := '';
  Result := True;
end;

// Fresh valid, active OpenAI settings with a single model 'gpt-4o' (also default).
function MakeSettings: TAISettings;
var p: TAIProvider;
begin
  Result := TAISettings.Create;
  try
    p := TAIProvider.Create;
    p.Name := 'OpenAI';
    p.Protocol := apOpenAI;
    p.BaseURL := 'https://example.test/v1/';
    p.APIKey := 'secret-key-123';
    p.Models.Add('gpt-4o');
    p.DefaultModel := 'gpt-4o';
    Result.AddProvider(p);
    Result.ActiveProviderID := p.ID;
  except
    Result.Free;
    raise;
  end;
end;

// Build a session off fresh settings, then free the source so Send must run purely
// off the session's own snapshot.
function MakeSessionAndDropSource: TAIChatSession;
var Settings: TAISettings;
begin
  Settings := MakeSettings;
  try
    Result := TAIChatSession.Create(Settings, 'gpt-4o');
  finally
    Settings.Free;
  end;
end;

// Happy path: one Send round-trip commits exactly one exchange and the transport
// saw the exact endpoint, Bearer key, model, and prompt.
procedure TestSuccess;
var
  session: TAIChatSession;
  Reply, ErrorText: UTF8String;
  ok: Boolean;
begin
  FailTransport := False;
  TransportCalls := 0;

  session := MakeSessionAndDropSource;
  try
    session.TestClient.Transport := @FakeTransport;

    // Poison outputs so a no-op Send cannot pass by leaving them 'OK'-ish.
    Reply := 'POISON-REPLY';
    ErrorText := 'POISON-ERROR';

    ok := session.Send('explain mov eax, ebx', Reply, ErrorText);

    Check(ok, 'Send should return True');
    Check(Reply = 'assistant reply', 'Reply should be the assistant reply sentinel');
    Check(Trim(ErrorText) = '', 'ErrorText should be blank on success');

    Check(CapURL = 'https://example.test/v1/chat/completions',
      'transport URL should be the exact chat/completions endpoint');
    Check(Pos('Bearer secret-key-123', CapAuth) > 0,
      'Authorization header should contain exact Bearer key');
    Check(CapModel = 'gpt-4o', 'request body model should be gpt-4o');
    Check(CapPrompt = 'explain mov eax, ebx',
      'request body prompt should be the exact user text');
    Check(CapPrompt <> 'assistant reply',
      'request body prompt must not be the fixed reply');

    Check(session.History.Count = 2, 'History.Count should be 2');
    Check(session.History.Role(0) = arUser, 'History[0] role should be user');
    Check(session.History.Content(0) = 'explain mov eax, ebx',
      'History[0] content should be the exact prompt');
    Check(session.History.Role(1) = arAssistant, 'History[1] role should be assistant');
    Check(session.History.Content(1) = 'assistant reply',
      'History[1] content should be the assistant reply');
  finally
    session.Free;
  end;
end;

// A failed transport leaves history untouched; a subsequent success on the SAME
// session then commits cleanly, exactly one exchange, with a second transport call.
procedure TestFailureThenRetry;
var
  session: TAIChatSession;
  Reply, ErrorText: UTF8String;
  ok: Boolean;
begin
  TransportCalls := 0;

  session := MakeSessionAndDropSource;
  try
    session.TestClient.Transport := @FakeTransport;

    // First attempt fails at the transport.
    FailTransport := True;
    Reply := 'POISON-REPLY';
    ErrorText := 'POISON-ERROR';

    ok := session.Send('retry prompt', Reply, ErrorText);

    Check(not ok, 'failed Send should return False');
    Check(Reply = '', 'Reply should be empty on transport failure');
    Check(Trim(ErrorText) <> '', 'ErrorText should be nonblank on failure');
    Check(Pos('secret-key-123', ErrorText) = 0,
      'ErrorText must not leak the exact API key');
    Check(session.History.Count = 0, 'History should stay empty after failure');
    Check(TransportCalls = 1, 'exactly one transport call after first attempt');

    // Retry on the same session now succeeds.
    FailTransport := False;
    Reply := 'POISON-REPLY';
    ErrorText := 'POISON-ERROR';

    ok := session.Send('retry prompt', Reply, ErrorText);

    Check(ok, 'retried Send should return True');
    Check(Reply = 'assistant reply', 'retried Reply should be the assistant reply');
    Check(Trim(ErrorText) = '', 'ErrorText should be blank on retried success');
    Check(session.History.Count = 2, 'History.Count should be 2 after retry');
    Check(session.History.Role(0) = arUser, 'History[0] role should be user');
    Check(session.History.Content(0) = 'retry prompt',
      'History[0] content should be the exact retry prompt');
    Check(session.History.Role(1) = arAssistant, 'History[1] role should be assistant');
    Check(session.History.Content(1) = 'assistant reply',
      'History[1] content should be the assistant reply');
    Check(TransportCalls = 2, 'exactly two transport calls after retry');
  finally
    session.Free;
  end;
end;

begin
  TestSuccess;
  TestFailureThenRetry;

  if Failures = 0 then
    WriteLn('ALL PASSED')
  else
    ExitCode := 1;
end.
