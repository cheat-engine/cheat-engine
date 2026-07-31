program testaisettingsconnectioncore;

// Task 5F2a2: synchronous TryTestCurrentConnection, OpenAI success path only.
// Built with -dAICLIENT_TEST so a fake transport can be injected through the
// form-owned client's TestClient.Transport. Proves the core flushes the current
// controls, resolves the model, sends the fixed prompt through FClient.Send to
// the OpenAI route, and returns the reply -- all without switching provider,
// mutating the caller's source, or touching UI/modal/persistence state.

{$mode objfpc}{$H+}

uses
  Interfaces, // LCL widgetset
  SysUtils, Classes, jsonparser, fpjson,
  Forms,
  AIConfig, AIClient,
  frmAISettingsUnit;

var
  Failures: integer = 0;

  // Fake-transport config + spies (TAITransportFunc is a plain function pointer,
  // so state rides in module globals; ResetFake restores defaults per case).
  FakeReturn: boolean;         // config: transport return value
  FakeResponse: UTF8String;    // config: response body handed back on success
  FakeError: UTF8String;       // config: error text handed back on failure
  FakeCalled: boolean;
  FakeSawURL: UTF8String;
  FakeSawBody: UTF8String;
  FakeSawAuth: boolean;            // Authorization: Bearer header present
  FakeSawAuthValue: UTF8String;
  FakeSawXApiKey: boolean;         // x-api-key header present
  FakeSawXApiKeyValue: UTF8String;
  FakeSawVersion: boolean;         // anthropic-version: 2023-06-01 present

procedure Check(cond: Boolean; const msg: string);
begin
  if cond then
    WriteLn('  PASS: ', msg)
  else
  begin
    WriteLn('  FAIL: ', msg);
    Inc(Failures);
  end;
end;

procedure ResetFake;
begin
  FakeReturn := True;
  FakeResponse := '{"choices":[{"message":{"role":"assistant","content":"OK"}}]}';
  FakeError := '';
  FakeCalled := False;
  FakeSawURL := '';
  FakeSawBody := '';
  FakeSawAuth := False;
  FakeSawAuthValue := '';
  FakeSawXApiKey := False;
  FakeSawXApiKeyValue := '';
  FakeSawVersion := False;
end;

function FakeTransport(const AURL: UTF8String; AHeaders: TStrings;
  const ABody: UTF8String; ATimeoutMS: LongWord;
  out AStatus: LongWord; out AResponse, AErrorText: UTF8String): Boolean;
const Bearer = 'Authorization: Bearer '; XKey = 'x-api-key: ';
var i: integer;
begin
  FakeCalled := True;
  FakeSawURL := AURL;
  FakeSawBody := ABody;
  FakeSawAuth := False;
  FakeSawAuthValue := '';
  FakeSawXApiKey := False;
  FakeSawXApiKeyValue := '';
  FakeSawVersion := False;
  if AHeaders <> nil then
    for i := 0 to AHeaders.Count - 1 do
    begin
      if Pos(Bearer, AHeaders[i]) = 1 then
      begin
        FakeSawAuth := True;
        FakeSawAuthValue := Copy(AHeaders[i], Length(Bearer) + 1, MaxInt);
      end;
      if Pos(XKey, AHeaders[i]) = 1 then
      begin
        FakeSawXApiKey := True;
        FakeSawXApiKeyValue := Copy(AHeaders[i], Length(XKey) + 1, MaxInt);
      end;
      if AHeaders[i] = 'anthropic-version: 2023-06-01' then FakeSawVersion := True;
    end;
  AStatus := 200;
  AResponse := FakeResponse;
  AErrorText := FakeError;
  Result := FakeReturn;
end;

// The user-message content in an OpenAI request body ('' if malformed/absent).
function BodyUserContent(const ABody: UTF8String): UTF8String;
var root, mNode, item, cNode, rNode: TJSONData; msgs: TJSONArray; i: integer;
begin
  Result := '';
  try
    root := GetJSON(ABody);
  except
    Exit;
  end;
  try
    if root.JSONType <> jtObject then Exit;
    mNode := TJSONObject(root).Find('messages');
    if (mNode = nil) or (mNode.JSONType <> jtArray) then Exit;
    msgs := TJSONArray(mNode);
    for i := 0 to msgs.Count - 1 do
    begin
      item := msgs.Items[i];
      if item.JSONType <> jtObject then Continue;
      rNode := TJSONObject(item).Find('role');
      cNode := TJSONObject(item).Find('content');
      if (rNode <> nil) and (rNode.JSONType = jtString) and (rNode.AsString = 'user')
         and (cNode <> nil) and (cNode.JSONType = jtString) then
        Exit(cNode.AsString);
    end;
  finally
    root.Free;
  end;
end;

// Order-independent textual snapshot to prove the caller's source is untouched.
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

function MakeProvider(const AName, AURL, AKey: string; AProto: TAIProtocol;
  const AModels: array of string; const ADefault: string): TAIProvider;
var m: string;
begin
  Result := TAIProvider.Create;
  Result.Name := AName;
  Result.Protocol := AProto;
  Result.BaseURL := AURL;
  Result.APIKey := AKey;
  for m in AModels do Result.Models.Add(m);
  Result.DefaultModel := ADefault;
end;

const
  FixedPrompt = 'Reply with OK.';
  OpenAIKey = 'sk-secret-key-1234567890';

// One valid single-provider settings object bound into a fresh form with the fake
// transport injected. Caller owns and frees both via the out params.
procedure NewBoundForm(AProto: TAIProtocol; out f: TfrmAISettings;
  out src: TAISettings; out before: string);
var p: TAIProvider;
begin
  src := TAISettings.Create;
  if AProto = apAnthropic then
    p := src.AddProvider(MakeProvider('Claude', 'https://api.anthropic.com/',
      OpenAIKey, apAnthropic, ['sonnet', 'opus'], 'sonnet'))
  else
    p := src.AddProvider(MakeProvider('OpenAI', 'https://api.example.com/v1/',
      OpenAIKey, apOpenAI, ['gpt-4o', 'gpt-4o-mini'], 'gpt-4o'));
  src.ActiveProviderID := p.ID;
  before := Snapshot(src);

  f := TfrmAISettings.Create(nil);
  f.LoadSettings(src);
  f.TestClient.Transport := @FakeTransport;
end;

// Case 0 (kept): OpenAI success + control-flush + source isolation.
procedure TestOpenAISuccess;
var f: TfrmAISettings; src: TAISettings; before: string; ok: boolean; resultText: UTF8String;
begin
  WriteLn('TestOpenAISuccess');
  ResetFake;
  NewBoundForm(apOpenAI, f, src, before);
  try
    // Edit the current provider's controls WITHOUT switching provider. The core
    // must flush these into the working clone before sending.
    f.edtName.Text := 'OpenAI edited';
    f.edtBaseURL.Text := 'https://api.example.com/v1/';
    f.edtAPIKey.Text := 'sk-edited-key-999';
    f.cmbDefaultModel.ItemIndex := f.cmbDefaultModel.Items.IndexOf('gpt-4o-mini');

    resultText := 'poison';
    ok := f.TryTestCurrentConnection(resultText);

    Check(ok, 'OpenAI test connection succeeds');
    Check(resultText = 'OK', 'result text is the assistant reply');
    Check(FakeCalled, 'transport was called');
    Check(FakeSawURL = 'https://api.example.com/v1/chat/completions',
      'endpoint is the OpenAI route');
    Check(FakeSawAuth, 'Authorization: Bearer header present');
    Check(FakeSawAuthValue = 'sk-edited-key-999', 'Bearer uses the flushed edited key');
    Check(BodyUserContent(FakeSawBody) = FixedPrompt, 'body carries the fixed user prompt');

    Check(f.WorkingSettings.Providers[0].Name = 'OpenAI edited', 'edit flushed (name)');
    Check(f.WorkingSettings.Providers[0].APIKey = 'sk-edited-key-999', 'edit flushed (key)');
    Check(f.WorkingSettings.Providers[0].DefaultModel = 'gpt-4o-mini', 'edit flushed (default model)');

    Check(f.TestClient.History.Count = 2, 'history has exactly one exchange');
    Check(f.TestClient.History.Role(0) = arUser, 'turn 0 is user');
    Check(f.TestClient.History.Content(0) = FixedPrompt, 'turn 0 content is the fixed prompt');
    Check(f.TestClient.History.Role(1) = arAssistant, 'turn 1 is assistant');
    Check(f.TestClient.History.Content(1) = 'OK', 'turn 1 content is the reply');

    Check(Snapshot(src) = before, 'caller source was not mutated');
  finally
    f.Free; src.Free;
  end;
end;

// Case 1: Anthropic success proves the dispatcher's other route: /v1/messages,
// x-api-key + version headers, NO Authorization, fixed user prompt, one pair.
procedure TestAnthropicSuccess;
var f: TfrmAISettings; src: TAISettings; before: string; ok: boolean; resultText: UTF8String;
begin
  WriteLn('TestAnthropicSuccess');
  ResetFake;
  FakeResponse := '{"content":[{"type":"text","text":"OK-anthropic"}]}';
  NewBoundForm(apAnthropic, f, src, before);
  try
    resultText := 'poison';
    ok := f.TryTestCurrentConnection(resultText);

    Check(ok, 'Anthropic test connection succeeds ('+resultText+')');
    Check(resultText = 'OK-anthropic', 'result text is the Anthropic reply');
    Check(FakeCalled, 'transport was called');
    Check(FakeSawURL = 'https://api.anthropic.com/v1/messages',
      'endpoint is the Anthropic route');
    Check(FakeSawXApiKey, 'x-api-key header present');
    Check(FakeSawXApiKeyValue = OpenAIKey, 'x-api-key carries the provider key');
    Check(FakeSawVersion, 'anthropic-version header present');
    Check(not FakeSawAuth, 'Authorization header absent for Anthropic');
    Check(BodyUserContent(FakeSawBody) = FixedPrompt, 'body carries the fixed user prompt');

    Check(f.TestClient.History.Count = 2, 'history has exactly one exchange');
    Check(f.TestClient.History.Content(0) = FixedPrompt, 'turn 0 is the fixed prompt');
    Check(f.TestClient.History.Content(1) = 'OK-anthropic', 'turn 1 is the reply');

    Check(Snapshot(src) = before, 'caller source was not mutated');
  finally
    f.Free; src.Free;
  end;
end;

// Case 2: nothing loaded / no current provider -> False, nonblank error, no send.
procedure TestNoLoadedSettings;
var f: TfrmAISettings; ok: boolean; resultText: UTF8String;
begin
  WriteLn('TestNoLoadedSettings');
  ResetFake;
  f := TfrmAISettings.Create(nil);   // no LoadSettings: FSettings nil, no current provider
  try
    f.TestClient.Transport := @FakeTransport;
    resultText := 'poison';
    ok := f.TryTestCurrentConnection(resultText);
    Check(not ok, 'no settings returns False');
    Check(Trim(resultText) <> '', 'no settings sets a nonblank error');
    Check(not FakeCalled, 'transport NOT called with no settings');
    Check(f.TestClient.History.Count = 0, 'history unchanged with no settings');
  finally
    f.Free;
  end;
end;

// Case 3: invalid/blank model reaches delegated client validation -> False,
// nonblank error, and the transport is never touched.
procedure TestInvalidModelNoSend;
var f: TfrmAISettings; src: TAISettings; before: string; ok: boolean; resultText: UTF8String;
begin
  WriteLn('TestInvalidModelNoSend');
  ResetFake;
  NewBoundForm(apOpenAI, f, src, before);
  try
    // Blank out the selected model AND the provider default so resolution yields
    // a blank/absent model that the client must reject before any transport call.
    f.cmbDefaultModel.ItemIndex := -1;
    f.cmbDefaultModel.Text := '';
    f.WorkingSettings.Providers[0].DefaultModel := '';

    resultText := 'poison';
    ok := f.TryTestCurrentConnection(resultText);
    Check(not ok, 'invalid model returns False');
    Check(Trim(resultText) <> '', 'invalid model sets a nonblank error');
    Check(not FakeCalled, 'transport NOT called on invalid model');
    Check(f.TestClient.History.Count = 0, 'history unchanged on invalid model');
  finally
    f.Free; src.Free;
  end;
end;

// Case 4: transport fails with an error string embedding the exact API key. The
// core must surface a nonblank error with the key redacted, and not touch history.
procedure TestTransportFailureRedacted;
var f: TfrmAISettings; src: TAISettings; before: string; ok: boolean; resultText: UTF8String;
begin
  WriteLn('TestTransportFailureRedacted');
  ResetFake;
  FakeReturn := False;
  FakeError := 'HTTP 401 rejected token ' + OpenAIKey + ' upstream';
  NewBoundForm(apOpenAI, f, src, before);
  try
    resultText := 'poison';
    ok := f.TryTestCurrentConnection(resultText);
    Check(not ok, 'transport failure returns False');
    Check(Trim(resultText) <> '', 'transport failure sets a nonblank error');
    Check(Pos(OpenAIKey, resultText) = 0, 'error text is redacted of the API key');
    Check(FakeCalled, 'transport was actually attempted');
    Check(f.TestClient.History.Count = 0, 'history unchanged on transport failure');
  finally
    f.Free; src.Free;
  end;
end;

// Case 5: two forms own isolated clients/history. A successful call on the first
// leaves the second form's client history empty.
procedure TestClientIsolation;
var f1, f2: TfrmAISettings; src1, src2: TAISettings; b1, b2: string;
    ok: boolean; resultText: UTF8String;
begin
  WriteLn('TestClientIsolation');
  ResetFake;
  NewBoundForm(apOpenAI, f1, src1, b1);
  NewBoundForm(apOpenAI, f2, src2, b2);   // second form re-points the shared fake spies
  try
    resultText := 'poison';
    ok := f1.TryTestCurrentConnection(resultText);
    Check(ok, 'first form connection succeeds');
    Check(f1.TestClient.History.Count = 2, 'first form recorded one exchange');
    Check(f2.TestClient.History.Count = 0, 'second form history is isolated/empty');
  finally
    f1.Free; f2.Free; src1.Free; src2.Free;
  end;
end;

begin
  Application.Initialize;

  TestOpenAISuccess;
  TestAnthropicSuccess;
  TestNoLoadedSettings;
  TestInvalidModelNoSend;
  TestTransportFailureRedacted;
  TestClientIsolation;

  WriteLn;
  if Failures = 0 then
    WriteLn('ALL PASSED')
  else
  begin
    WriteLn(Failures, ' FAILURE(S)');
    ExitCode := 1;
  end;
end.
