program testaiclientopenai;

{$mode objfpc}{$H+}

// Test-first console runner for AIClient.SendOpenAI (slice 4C1).
// Built with -dAICLIENT_TEST so a fake transport can be injected.
// Assert-based: any failed Check increments Failures; non-empty -> ExitCode=1.

uses
  SysUtils, Classes, jsonparser, fpjson, AIConfig, AIClient;   // jsonparser registers the JSON handler used by the adapter

var
  Failures: integer = 0;

  // Fake-transport configuration + spies (module globals; TAITransportFunc is a
  // plain function pointer, so state rides here).
  FakeCalled: boolean;
  FakeReturn: boolean;
  FakeStatus: LongWord;
  FakeResponse: UTF8String;
  FakeError: UTF8String;
  FakeSawURL: UTF8String;
  FakeSawBody: UTF8String;
  FakeSawAuth: boolean;
  FakeSawAuthValue: UTF8String;   // exact value after "Authorization: Bearer " ('' if header absent)
  FakeSawXApiKey: boolean;        // any x-api-key header present (MUST stay False for OpenAI)
  FakeSawVersion: boolean;        // any anthropic-version header present (MUST stay False for OpenAI)
  FakeSawContentType: boolean;
  FakeRaiseMsg: UTF8String;   // non-empty -> transport raises with this message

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

function FakeTransport(const AURL: UTF8String; AHeaders: TStrings;
  const ABody: UTF8String; ATimeoutMS: LongWord;
  out AStatus: LongWord; out AResponse, AErrorText: UTF8String): Boolean;
const Bearer = 'Authorization: Bearer ';
var i: integer;
begin
  FakeCalled := True;
  FakeSawURL := AURL;
  FakeSawBody := ABody;
  if FakeRaiseMsg <> '' then
    raise Exception.Create(string(FakeRaiseMsg));
  FakeSawAuth := False;
  FakeSawAuthValue := '';
  FakeSawXApiKey := False;
  FakeSawVersion := False;
  FakeSawContentType := False;
  if AHeaders <> nil then
    for i := 0 to AHeaders.Count - 1 do
    begin
      if Pos(Bearer, AHeaders[i]) = 1 then
      begin
        FakeSawAuth := True;
        FakeSawAuthValue := Copy(AHeaders[i], Length(Bearer) + 1, MaxInt);
      end;
      if Pos('x-api-key:', AHeaders[i]) = 1 then FakeSawXApiKey := True;
      if Pos('anthropic-version:', AHeaders[i]) = 1 then FakeSawVersion := True;
      if AHeaders[i] = 'Content-Type: application/json' then FakeSawContentType := True;
    end;
  AStatus := FakeStatus;
  AResponse := FakeResponse;
  AErrorText := FakeError;
  Result := FakeReturn;
end;

// Parse the request body and return its top-level "model" field (or '' on any
// malformed/missing/wrong-type shape). Asserts semantics, not JSON formatting.
function BodyModel(const ABody: UTF8String): UTF8String;
var root: TJSONData; node: TJSONData;
begin
  Result := '';
  try
    root := GetJSON(ABody);
  except
    Exit;
  end;
  try
    if root.JSONType <> jtObject then Exit;
    node := TJSONObject(root).Find('model');
    if (node <> nil) and (node.JSONType = jtString) then
      Result := node.AsString;
  finally
    root.Free;
  end;
end;

// Full-shape assertion of the OpenAI request body: exact model, no max_tokens
// (OpenAI-specific), and exactly two messages -- a {role:"system"} advice-only
// preamble followed by {role:"user", content:prompt}. Returns False on any
// structural deviation; frees the parsed root on every exit path.
function BodyIsOpenAIUserPrompt(const body, model, prompt: UTF8String): boolean;
const SystemContent = 'Provide advice only; do not claim you executed changes.';
  // Assert one {role, content} message object at msgs[idx].
  function IsMessage(msgs: TJSONArray; idx: integer; const role, content: UTF8String): boolean;
  var msgObj: TJSONObject; rNode, cNode: TJSONData;
  begin
    Result := False;
    if msgs.Items[idx].JSONType <> jtObject then Exit;
    msgObj := TJSONObject(msgs.Items[idx]);
    rNode := msgObj.Find('role');
    if (rNode = nil) or (rNode.JSONType <> jtString) or (rNode.AsString <> role) then Exit;
    cNode := msgObj.Find('content');
    if (cNode = nil) or (cNode.JSONType <> jtString) or (cNode.AsString <> content) then Exit;
    Result := True;
  end;
var root: TJSONData; obj: TJSONObject; msgs: TJSONArray; mNode: TJSONData;
begin
  Result := False;
  try
    root := GetJSON(body);
  except
    Exit;
  end;
  try
    if root.JSONType <> jtObject then Exit;
    obj := TJSONObject(root);
    if obj.Find('max_tokens') <> nil then Exit;
    mNode := obj.Find('model');
    if (mNode = nil) or (mNode.JSONType <> jtString) or (mNode.AsString <> model) then Exit;
    mNode := obj.Find('messages');
    if (mNode = nil) or (mNode.JSONType <> jtArray) then Exit;
    msgs := TJSONArray(mNode);
    if msgs.Count <> 2 then Exit;
    if not IsMessage(msgs, 0, 'system', SystemContent) then Exit;
    if not IsMessage(msgs, 1, 'user', prompt) then Exit;
    Result := True;
  finally
    root.Free;
  end;
end;

// A fully-valid OpenAI provider with two models.
function MakeProvider: TAIProvider;
begin
  Result := TAIProvider.Create;
  Result.Name := 'OpenAI';
  Result.Protocol := apOpenAI;
  Result.BaseURL := 'https://api.example.com/v1/';   // trailing slash on purpose
  Result.APIKey := 'sk-secret-key-1234567890';
  Result.Models.Add('gpt-4o');
  Result.Models.Add('gpt-4o-mini');
  Result.DefaultModel := 'gpt-4o';
  Result.TimeoutMS := 30000;
end;

procedure ResetFake;
begin
  FakeCalled := False;
  FakeReturn := True;
  FakeStatus := 200;
  FakeResponse := '{"choices":[{"message":{"role":"assistant","content":"Hi back"}}]}';
  FakeError := '';
  FakeSawURL := '';
  FakeSawBody := '';
  FakeSawAuth := False;
  FakeSawAuthValue := '';
  FakeSawXApiKey := False;
  FakeSawVersion := False;
  FakeSawContentType := False;
  FakeRaiseMsg := '';
end;

procedure TestSuccess;
var c: TAIClient; p: TAIProvider; reply, err: UTF8String; ok: boolean;
begin
  writeln('TestSuccess');
  ResetFake;
  c := TAIClient.Create;
  p := MakeProvider;
  try
    c.Transport := @FakeTransport;
    ok := c.SendOpenAI(p, 'gpt-4o', 'Hello there', reply, err);
    Check(ok, 'success returns True ('+err+')');
    Check(reply = 'Hi back', 'reply is the assistant content');
    Check(err = '', 'no error text on success');
    Check(FakeCalled, 'transport was called');
    Check(FakeSawURL = 'https://api.example.com/v1/chat/completions',
      'endpoint strips trailing slash and appends /chat/completions');
    Check(FakeSawAuth, 'Authorization: Bearer header present');
    Check(FakeSawContentType, 'Content-Type: application/json header present');
    Check(BodyModel(FakeSawBody) = 'gpt-4o', 'body carries the selected model');
    // Transaction committed: user then assistant, exactly once.
    Check(c.History.Count = 2, 'history has exactly two turns');
    Check(c.History.Role(0) = arUser, 'turn 0 is user');
    Check(c.History.Content(0) = 'Hello there', 'turn 0 content is the prompt');
    Check(c.History.Role(1) = arAssistant, 'turn 1 is assistant');
    Check(c.History.Content(1) = 'Hi back', 'turn 1 content is the reply');
  finally
    p.Free; c.Free;
  end;
end;

procedure TestTransportFailureInvariant;
var c: TAIClient; p: TAIProvider; reply, err: UTF8String; ok: boolean;
begin
  writeln('TestTransportFailureInvariant');
  ResetFake;
  FakeReturn := False;
  FakeStatus := 500;
  FakeResponse := '';
  FakeError := 'HTTP 500. server on fire';
  c := TAIClient.Create;
  p := MakeProvider;
  try
    c.Transport := @FakeTransport;
    ok := c.SendOpenAI(p, 'gpt-4o', 'Hello there', reply, err);
    Check(not ok, 'transport failure returns False');
    Check(reply = '', 'reply empty on transport failure');
    Check(err <> '', 'error text set on transport failure');
    Check(FakeCalled, 'transport was actually attempted');
    Check(c.History.Count = 0, 'history unchanged on transport failure');
  finally
    p.Free; c.Free;
  end;
end;

// Slice 4C1 blocker: transport can return True yet report a non-2xx HTTP status
// alongside a body that happens to parse. That must NOT be treated as success:
// the status gate rejects it before parsing/commit, so history stays untouched.
procedure TestNon2xxStatusBlocker;
var c: TAIClient; p: TAIProvider; reply, err: UTF8String; ok: boolean;
begin
  writeln('TestNon2xxStatusBlocker');
  ResetFake;
  FakeReturn := True;              // transport "succeeded"...
  FakeStatus := 500;              // ...but the HTTP status is a server error...
  FakeResponse := '{"choices":[{"message":{"role":"assistant","content":"Hi back"}}]}';  // ...with a parseable body
  c := TAIClient.Create;
  p := MakeProvider;
  try
    c.Transport := @FakeTransport;
    ok := c.SendOpenAI(p, 'gpt-4o', 'Hello there', reply, err);
    Check(not ok, 'non-2xx status returns False');
    Check(reply = '', 'reply empty on non-2xx status');
    Check(err <> '', 'error text set on non-2xx status');
    Check(c.History.Count = 0, 'history unchanged on non-2xx status');
  finally
    p.Free; c.Free;
  end;
end;

procedure TestParseFailureInvariant;
var c: TAIClient; p: TAIProvider; reply, err: UTF8String; ok: boolean;
begin
  writeln('TestParseFailureInvariant');
  ResetFake;
  FakeReturn := True;              // transport "succeeded"...
  FakeStatus := 200;
  FakeResponse := '{"choices":[]}';  // ...but the body is unparseable
  c := TAIClient.Create;
  p := MakeProvider;
  try
    c.Transport := @FakeTransport;
    ok := c.SendOpenAI(p, 'gpt-4o', 'Hello there', reply, err);
    Check(not ok, 'parse failure returns False');
    Check(reply = '', 'reply empty on parse failure');
    Check(err <> '', 'error text set on parse failure');
    Check(c.History.Count = 0, 'history unchanged on parse failure');
  finally
    p.Free; c.Free;
  end;
end;

// Blocker 1: no code path may echo the API key into AErrorText. Two vectors:
// a transport that returns an error string containing the key, and a transport
// that raises an exception whose message contains the key.
procedure TestErrorNeverLeaksKey;
var c: TAIClient; p: TAIProvider; reply, err: UTF8String; theKey: UTF8String;
begin
  writeln('TestErrorNeverLeaksKey');
  theKey := 'sk-secret-key-1234567890';   // must match MakeProvider

  // Vector A: transport returns False with the key embedded in its error text.
  ResetFake;
  FakeReturn := False;
  FakeError := 'HTTP 401 rejected token ' + theKey + ' upstream';
  c := TAIClient.Create;
  p := MakeProvider;
  try
    c.Transport := @FakeTransport;
    c.SendOpenAI(p, 'gpt-4o', 'Hello there', reply, err);
    Check(Pos(theKey, err) = 0, 'transport error text is redacted of the API key');
    Check(err <> '', 'transport error still reports something');
    Check(c.History.Count = 0, 'history unchanged when transport errors with key');
  finally
    p.Free; c.Free;
  end;

  // Vector B: transport raises with the key embedded in the exception message.
  ResetFake;
  FakeRaiseMsg := 'socket blew up while sending ' + theKey;
  c := TAIClient.Create;
  p := MakeProvider;
  try
    c.Transport := @FakeTransport;
    c.SendOpenAI(p, 'gpt-4o', 'Hello there', reply, err);
    Check(Pos(theKey, err) = 0, 'caught-exception error text is redacted of the API key');
    Check(err <> '', 'caught-exception error still reports something');
    Check(c.History.Count = 0, 'history unchanged when transport raises with key');
  finally
    p.Free; c.Free;
  end;
end;

// Blocker 2: a turn is committed as one pair, never as two independent Appends.
// AppendExchange builds both entries and only then makes them visible, so Count
// moves 0 -> 2 with no observable intermediate single-entry (partial) state.
procedure TestAppendExchangePair;
var h: TAIHistory;
begin
  writeln('TestAppendExchangePair');
  h := TAIHistory.Create;
  try
    h.AppendExchange('the prompt', 'the reply');
    Check(h.Count = 2, 'AppendExchange commits exactly two turns');
    Check(h.Role(0) = arUser, 'pair turn 0 is user');
    Check(h.Content(0) = 'the prompt', 'pair turn 0 content is the prompt');
    Check(h.Role(1) = arAssistant, 'pair turn 1 is assistant');
    Check(h.Content(1) = 'the reply', 'pair turn 1 content is the reply');
    h.AppendExchange('second', 'again');
    Check(h.Count = 4, 'second AppendExchange appends another pair');
  finally
    h.Free;
  end;
end;

// Slice 5F1a: client.Send is the protocol dispatcher. For an OpenAI provider it
// must route to the OpenAI path — proving the same endpoint/auth/body success and
// exactly one user+assistant exchange as SendOpenAI, without duplicating logic.
procedure TestSendDispatchesOpenAI;
var c: TAIClient; p: TAIProvider; reply, err: UTF8String; ok: boolean;
begin
  writeln('TestSendDispatchesOpenAI');
  ResetFake;
  c := TAIClient.Create;
  p := MakeProvider;
  try
    c.Transport := @FakeTransport;
    ok := c.Send(p, 'gpt-4o', 'Hello there', reply, err);
    Check(ok, 'Send success returns True ('+err+')');
    Check(reply = 'Hi back', 'Send reply is the assistant content');
    Check(err = '', 'no error text on Send success');
    Check(FakeCalled, 'transport was called via Send');
    Check(FakeSawURL = 'https://api.example.com/v1/chat/completions',
      'Send routes to OpenAI endpoint');
    Check(FakeSawAuth, 'Send sends Authorization: Bearer header');
    Check(FakeSawAuthValue = p.APIKey, 'Send Bearer value is exactly the API key');
    Check(not FakeSawXApiKey, 'Send does NOT send an x-api-key header (OpenAI)');
    Check(not FakeSawVersion, 'Send does NOT send an anthropic-version header (OpenAI)');
    Check(FakeSawContentType, 'Send sends Content-Type: application/json header');
    Check(BodyModel(FakeSawBody) = 'gpt-4o', 'Send body carries the selected model');
    Check(BodyIsOpenAIUserPrompt(FakeSawBody, 'gpt-4o', 'Hello there'),
      'Send body is exact OpenAI shape: model, no max_tokens, system+user messages');
    Check(c.History.Count = 2, 'Send commits exactly two turns');
    Check(c.History.Role(0) = arUser, 'Send turn 0 is user');
    Check(c.History.Content(0) = 'Hello there', 'Send turn 0 content is the prompt');
    Check(c.History.Role(1) = arAssistant, 'Send turn 1 is assistant');
    Check(c.History.Content(1) = 'Hi back', 'Send turn 1 content is the reply');
  finally
    p.Free; c.Free;
  end;
end;

// The dispatcher must guard a nil provider before touching the transport: return
// False with a fresh (non-poison) error, clear the reply, and leave history empty.
procedure TestSendDispatcherNilGuard;
var c: TAIClient; reply, err: UTF8String; ok: boolean;
begin
  writeln('TestSendDispatcherNilGuard');
  ResetFake;
  c := TAIClient.Create;
  try
    c.Transport := @FakeTransport;
    reply := 'poison reply';
    err := 'poison error';
    ok := c.Send(nil, 'model', 'prompt', reply, err);
    Check(not ok, 'nil provider returns False');
    Check(reply = '', 'reply cleared on nil provider');
    Check(err <> '', 'error text set on nil provider');
    Check(err <> 'poison error', 'error is fresh, not the prefilled poison');
    Check(not FakeCalled, 'transport NOT called on nil provider');
    Check(c.History.Count = 0, 'history unchanged on nil provider');
  finally
    c.Free;
  end;
end;

procedure TestValidationNoCall;
  // Each case must fail BEFORE the transport is touched.
  procedure ExpectNoCall(c: TAIClient; p: TAIProvider; const model, prompt, why: UTF8String);
  var reply, err: UTF8String; ok: boolean;
  begin
    ResetFake;
    c.Transport := @FakeTransport;
    ok := c.SendOpenAI(p, model, prompt, reply, err);
    Check(not ok, why + ': returns False');
    Check(err <> '', why + ': error text set');
    Check(reply = '', why + ': reply empty');
    Check(not FakeCalled, why + ': transport NOT called');
    Check(c.History.Count = 0, why + ': history unchanged');
  end;
var c: TAIClient; p, pAnthropic: TAIProvider;
begin
  writeln('TestValidationNoCall');
  c := TAIClient.Create;
  p := MakeProvider;
  pAnthropic := MakeProvider;
  pAnthropic.Protocol := apAnthropic;
  try
    ExpectNoCall(c, nil, 'gpt-4o', 'hi', 'nil provider');
    ExpectNoCall(c, pAnthropic, 'gpt-4o', 'hi', 'wrong protocol');
    ExpectNoCall(c, p, 'gpt-nope', 'hi', 'model not in list');
    ExpectNoCall(c, p, 'GPT-4O', 'hi', 'model wrong case (exact match required)');
    ExpectNoCall(c, p, 'gpt-4o', '   ', 'blank prompt');
  finally
    p.Free; pAnthropic.Free; c.Free;
  end;
end;

begin
  writeln('=== AIClient.SendOpenAI tests (slice 4C1) ===');
  TestSuccess;
  TestTransportFailureInvariant;
  TestNon2xxStatusBlocker;
  TestParseFailureInvariant;
  TestErrorNeverLeaksKey;
  TestAppendExchangePair;
  TestSendDispatchesOpenAI;
  TestSendDispatcherNilGuard;
  TestValidationNoCall;
  writeln;
  if Failures = 0 then
    writeln('ALL PASSED')
  else
  begin
    writeln(Failures, ' FAILURE(S)');
    ExitCode := 1;
  end;
end.
