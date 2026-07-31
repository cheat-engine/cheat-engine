program testaiclientanthropic;

{$mode objfpc}{$H+}

// Test-first console runner for AIClient.SendAnthropic (slice 4C2).
// Built with -dAICLIENT_TEST so a fake transport can be injected.
// Assert-based: any failed Check increments Failures; non-empty -> ExitCode=1.
//
// Vertical matrix mirrors the SendOpenAI invariants, retargeted to the Anthropic
// wire shape: endpoint /v1/messages, x-api-key + anthropic-version headers, NO
// Authorization header, BuildAnthropicRequest body, ParseAnthropicResponse reply.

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
  FakeSawXApiKey: UTF8String;       // captured value of the x-api-key header ('' if absent)
  FakeSawVersion: boolean;          // anthropic-version: 2023-06-01 present
  FakeSawContentType: boolean;
  FakeSawAuthorization: boolean;    // MUST stay False for Anthropic
  FakeRaiseMsg: UTF8String;         // non-empty -> transport raises with this message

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
const XKey = 'x-api-key: ';
var i: integer;
begin
  FakeCalled := True;
  FakeSawURL := AURL;
  FakeSawBody := ABody;
  if FakeRaiseMsg <> '' then
    raise Exception.Create(string(FakeRaiseMsg));
  FakeSawXApiKey := '';
  FakeSawVersion := False;
  FakeSawContentType := False;
  FakeSawAuthorization := False;
  if AHeaders <> nil then
    for i := 0 to AHeaders.Count - 1 do
    begin
      if Pos(XKey, AHeaders[i]) = 1 then
        FakeSawXApiKey := Copy(AHeaders[i], Length(XKey) + 1, MaxInt);
      if AHeaders[i] = 'anthropic-version: 2023-06-01' then FakeSawVersion := True;
      if AHeaders[i] = 'Content-Type: application/json' then FakeSawContentType := True;
      if Pos('Authorization:', AHeaders[i]) = 1 then FakeSawAuthorization := True;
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

// Assert the FULL Anthropic request shape: exact model string; integer
// max_tokens=2048; exact top-level system prompt; a single user message whose
// content is the prompt. Returns False on any malformed/missing/wrong-type part.
function BodyIsAnthropicUserPrompt(const ABody, AModel, APrompt: UTF8String): boolean;
var root: TJSONData; obj, msg: TJSONObject; node: TJSONData; msgs: TJSONArray;
begin
  Result := False;
  try
    root := GetJSON(ABody);
  except
    Exit;
  end;
  try
    if root.JSONType <> jtObject then Exit;
    obj := TJSONObject(root);

    node := obj.Find('model');
    if (node = nil) or (node.JSONType <> jtString) or (node.AsString <> AModel) then Exit;

    node := obj.Find('max_tokens');
    if (node = nil) or (node.JSONType <> jtNumber)
       or (TJSONNumber(node).NumberType <> ntInteger) or (node.AsInteger <> 2048) then Exit;

    node := obj.Find('system');
    if (node = nil) or (node.JSONType <> jtString)
       or (node.AsString <> 'Provide advice only; do not claim you executed changes.') then Exit;

    node := obj.Find('messages');
    if (node = nil) or (node.JSONType <> jtArray) then Exit;
    msgs := TJSONArray(node);
    if msgs.Count <> 1 then Exit;
    if msgs[0].JSONType <> jtObject then Exit;
    msg := TJSONObject(msgs[0]);

    node := msg.Find('role');
    if (node = nil) or (node.JSONType <> jtString) or (node.AsString <> 'user') then Exit;
    node := msg.Find('content');
    if (node = nil) or (node.JSONType <> jtString) or (node.AsString <> APrompt) then Exit;

    Result := True;
  finally
    root.Free;
  end;
end;

// A fully-valid Anthropic provider with two models.
function MakeProvider: TAIProvider;
begin
  Result := TAIProvider.Create;
  Result.Name := 'Anthropic';
  Result.Protocol := apAnthropic;
  Result.BaseURL := 'https://api.anthropic.com/';   // trailing slash on purpose
  Result.APIKey := 'sk-ant-secret-key-1234567890';
  Result.Models.Add('claude-opus-4-8');
  Result.Models.Add('claude-haiku-4-5-20251001');
  Result.DefaultModel := 'claude-opus-4-8';
  Result.TimeoutMS := 30000;
end;

procedure ResetFake;
begin
  FakeCalled := False;
  FakeReturn := True;
  FakeStatus := 200;
  FakeResponse := '{"content":[{"type":"text","text":"Hi back"}]}';
  FakeError := '';
  FakeSawURL := '';
  FakeSawBody := '';
  FakeSawXApiKey := '';
  FakeSawVersion := False;
  FakeSawContentType := False;
  FakeSawAuthorization := False;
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
    ok := c.SendAnthropic(p, 'claude-opus-4-8', 'Hello there', reply, err);
    Check(ok, 'success returns True ('+err+')');
    Check(reply = 'Hi back', 'reply is the assistant content');
    Check(err = '', 'no error text on success');
    Check(FakeCalled, 'transport was called');
    Check(FakeSawURL = 'https://api.anthropic.com/v1/messages',
      'endpoint strips trailing slash and appends /v1/messages');
    Check(FakeSawXApiKey = 'sk-ant-secret-key-1234567890',
      'x-api-key header carries the provider key');
    Check(FakeSawVersion, 'anthropic-version: 2023-06-01 header present');
    Check(FakeSawContentType, 'Content-Type: application/json header present');
    Check(not FakeSawAuthorization, 'NO Authorization header for Anthropic');
    Check(BodyModel(FakeSawBody) = 'claude-opus-4-8', 'body carries the selected model');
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
    ok := c.SendAnthropic(p, 'claude-opus-4-8', 'Hello there', reply, err);
    Check(not ok, 'transport failure returns False');
    Check(reply = '', 'reply empty on transport failure');
    Check(err <> '', 'error text set on transport failure');
    Check(FakeCalled, 'transport was actually attempted');
    Check(c.History.Count = 0, 'history unchanged on transport failure');
  finally
    p.Free; c.Free;
  end;
end;

// Transport can return True yet report a non-2xx HTTP status alongside a body
// that happens to parse. That must NOT be treated as success.
procedure TestNon2xxStatusBlocker;
var c: TAIClient; p: TAIProvider; reply, err: UTF8String; ok: boolean;
begin
  writeln('TestNon2xxStatusBlocker');
  ResetFake;
  FakeReturn := True;              // transport "succeeded"...
  FakeStatus := 500;              // ...but the HTTP status is a server error...
  FakeResponse := '{"content":[{"type":"text","text":"Hi back"}]}';  // ...with a parseable body
  c := TAIClient.Create;
  p := MakeProvider;
  try
    c.Transport := @FakeTransport;
    ok := c.SendAnthropic(p, 'claude-opus-4-8', 'Hello there', reply, err);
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
  FakeResponse := '{"content":[]}';  // ...but the body is unparseable (empty content)
  c := TAIClient.Create;
  p := MakeProvider;
  try
    c.Transport := @FakeTransport;
    ok := c.SendAnthropic(p, 'claude-opus-4-8', 'Hello there', reply, err);
    Check(not ok, 'parse failure returns False');
    Check(reply = '', 'reply empty on parse failure');
    Check(err <> '', 'error text set on parse failure');
    Check(c.History.Count = 0, 'history unchanged on parse failure');
  finally
    p.Free; c.Free;
  end;
end;

// No code path may echo the API key into AErrorText. Two vectors: a transport
// that returns an error string containing the key, and a transport that raises
// an exception whose message contains the key.
procedure TestErrorNeverLeaksKey;
var c: TAIClient; p: TAIProvider; reply, err: UTF8String; theKey: UTF8String;
begin
  writeln('TestErrorNeverLeaksKey');
  theKey := 'sk-ant-secret-key-1234567890';   // must match MakeProvider

  // Vector A: transport returns False with the key embedded in its error text.
  ResetFake;
  FakeReturn := False;
  FakeError := 'HTTP 401 rejected token ' + theKey + ' upstream';
  c := TAIClient.Create;
  p := MakeProvider;
  try
    c.Transport := @FakeTransport;
    c.SendAnthropic(p, 'claude-opus-4-8', 'Hello there', reply, err);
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
    c.SendAnthropic(p, 'claude-opus-4-8', 'Hello there', reply, err);
    Check(Pos(theKey, err) = 0, 'caught-exception error text is redacted of the API key');
    Check(err <> '', 'caught-exception error still reports something');
    Check(c.History.Count = 0, 'history unchanged when transport raises with key');
  finally
    p.Free; c.Free;
  end;
end;

// Slice 5F1b: client.Send is the protocol dispatcher. For an Anthropic provider it
// must route to the Anthropic path — proving the same endpoint/auth/body success and
// exactly one user+assistant exchange as SendAnthropic, without duplicating logic.
procedure TestSendDispatchesAnthropic;
var c: TAIClient; p: TAIProvider; reply, err: UTF8String; ok: boolean;
begin
  writeln('TestSendDispatchesAnthropic');
  ResetFake;
  c := TAIClient.Create;
  p := MakeProvider;
  try
    c.Transport := @FakeTransport;
    ok := c.Send(p, 'claude-opus-4-8', 'Hello there', reply, err);
    Check(ok, 'Send success returns True ('+err+')');
    Check(reply = 'Hi back', 'Send reply is the assistant content');
    Check(err = '', 'no error text on Send success');
    Check(FakeCalled, 'transport was called via Send');
    Check(FakeSawURL = 'https://api.anthropic.com/v1/messages',
      'Send routes to Anthropic /v1/messages endpoint');
    Check(FakeSawXApiKey = 'sk-ant-secret-key-1234567890',
      'Send sends x-api-key header with the provider key');
    Check(FakeSawVersion, 'Send sends anthropic-version: 2023-06-01 header');
    Check(FakeSawContentType, 'Send sends Content-Type: application/json header');
    Check(not FakeSawAuthorization, 'Send sends NO Authorization header for Anthropic');
    Check(BodyModel(FakeSawBody) = 'claude-opus-4-8', 'Send body carries the selected model');
    Check(BodyIsAnthropicUserPrompt(FakeSawBody, 'claude-opus-4-8', 'Hello there'),
      'Send body is a well-formed Anthropic request (model, max_tokens, system, single user message)');
    Check(c.History.Count = 2, 'Send commits exactly two turns');
    Check(c.History.Role(0) = arUser, 'Send turn 0 is user');
    Check(c.History.Content(0) = 'Hello there', 'Send turn 0 content is the prompt');
    Check(c.History.Role(1) = arAssistant, 'Send turn 1 is assistant');
    Check(c.History.Content(1) = 'Hi back', 'Send turn 1 content is the reply');
  finally
    p.Free; c.Free;
  end;
end;

// Dispatcher must propagate the Anthropic failure invariant: transport error
// through Send returns False, empty reply, a nonblank key-redacted error, and
// leaves history untouched.
procedure TestSendDispatchesAnthropicFailure;
var c: TAIClient; p: TAIProvider; reply, err: UTF8String; ok: boolean; theKey: UTF8String;
begin
  writeln('TestSendDispatchesAnthropicFailure');
  theKey := 'sk-ant-secret-key-1234567890';   // must match MakeProvider
  ResetFake;
  FakeReturn := False;
  FakeStatus := 500;
  FakeResponse := '';
  FakeError := 'HTTP 500 rejected token ' + theKey + ' upstream';
  c := TAIClient.Create;
  p := MakeProvider;
  try
    c.Transport := @FakeTransport;
    ok := c.Send(p, 'claude-opus-4-8', 'Hello there', reply, err);
    Check(not ok, 'Send transport failure returns False');
    Check(reply = '', 'Send reply empty on transport failure');
    Check(err <> '', 'Send error text set on transport failure');
    Check(Pos(theKey, err) = 0, 'Send error text is redacted of the API key');
    Check(FakeCalled, 'transport was attempted via Send');
    Check(c.History.Count = 0, 'Send leaves history unchanged on transport failure');
  finally
    p.Free; c.Free;
  end;
end;

procedure TestValidationNoCall;
  // Each case must fail BEFORE the transport is touched.
  procedure ExpectNoCall(c: TAIClient; p: TAIProvider; const model, prompt, why: UTF8String);
  var reply, err: UTF8String; ok: boolean;
  begin
    ResetFake;
    c.Transport := @FakeTransport;
    ok := c.SendAnthropic(p, model, prompt, reply, err);
    Check(not ok, why + ': returns False');
    Check(err <> '', why + ': error text set');
    Check(reply = '', why + ': reply empty');
    Check(not FakeCalled, why + ': transport NOT called');
    Check(c.History.Count = 0, why + ': history unchanged');
  end;
var c: TAIClient; p, pOpenAI: TAIProvider;
begin
  writeln('TestValidationNoCall');
  c := TAIClient.Create;
  p := MakeProvider;
  pOpenAI := MakeProvider;
  pOpenAI.Protocol := apOpenAI;
  try
    ExpectNoCall(c, nil, 'claude-opus-4-8', 'hi', 'nil provider');
    ExpectNoCall(c, pOpenAI, 'claude-opus-4-8', 'hi', 'wrong protocol');
    ExpectNoCall(c, p, 'claude-nope', 'hi', 'model not in list');
    ExpectNoCall(c, p, 'CLAUDE-OPUS-4-8', 'hi', 'model wrong case (exact match required)');
    ExpectNoCall(c, p, 'claude-opus-4-8', '   ', 'blank prompt');
  finally
    p.Free; pOpenAI.Free; c.Free;
  end;
end;

begin
  writeln('=== AIClient.SendAnthropic tests (slice 4C2) ===');
  TestSuccess;
  TestTransportFailureInvariant;
  TestNon2xxStatusBlocker;
  TestParseFailureInvariant;
  TestErrorNeverLeaksKey;
  TestSendDispatchesAnthropic;
  TestSendDispatchesAnthropicFailure;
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
