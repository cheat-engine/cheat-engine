program testaiconnectiontestworker;

// Task 5F3a: standalone asynchronous connection-test worker core.
// Built with -dAICLIENT_TEST so the fake transport can be injected through the
// worker-owned client's TestClient before Start. Proves the worker snapshots the
// provider (owns a deep clone), runs client.Send on its own thread with the fixed
// prompt, exposes Success/ResultText after WaitFor, redacts the key on failure,
// and that distinct workers own distinct clients. No UI / Synchronize / Queue.

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  SysUtils, Classes, jsonparser, fpjson,
  AIConfig, AIClient,
  AIConnectionTestWorker;

var
  Failures: integer = 0;

  // Fake-transport config + spies (function pointer -> module globals).
  FakeReturn: boolean;
  FakeResponse: UTF8String;
  FakeError: UTF8String;
  FakeCalled: boolean;
  FakeSawURL: UTF8String;
  FakeSawBody: UTF8String;
  FakeSawAuth: boolean;
  FakeSawAuthValue: UTF8String;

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
  FakeSawAuth := False;
  FakeSawAuthValue := '';
  if AHeaders <> nil then
    for i := 0 to AHeaders.Count - 1 do
      if Pos(Bearer, AHeaders[i]) = 1 then
      begin
        FakeSawAuth := True;
        FakeSawAuthValue := Copy(AHeaders[i], Length(Bearer) + 1, MaxInt);
      end;
  AStatus := 200;
  AResponse := FakeResponse;
  AErrorText := FakeError;
  Result := FakeReturn;
end;

// Top-level "model" field of a request body ('' if malformed/missing/wrong-type).
function BodyModel(const ABody: UTF8String): UTF8String;
var root, node: TJSONData;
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

// The user-message content in a request body ('' if malformed/absent).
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

const
  FixedPrompt = 'Reply with OK.';
  OrigKey = 'sk-secret-key-1234567890';

// Success path: the worker owns a snapshot taken at construction. Mutating and
// freeing the source BEFORE Start must not change what the worker sends.
procedure TestSuccessOwnsSnapshot;
var p: TAIProvider; w: TAIConnectionTestThread;
begin
  WriteLn('TestSuccessOwnsSnapshot');
  ResetFake;
  p := MakeProvider;
  w := TAIConnectionTestThread.Create(p, 'gpt-4o');   // deep-clones p now
  try
    w.TestClient.Transport := @FakeTransport;

    // Sabotage then destroy the source: a shared reference would corrupt the send.
    p.APIKey := 'sk-TAMPERED';
    p.BaseURL := 'https://evil.example.com';
    p.DefaultModel := 'gpt-tampered';
    FreeAndNil(p);

    w.Start;
    w.WaitFor;

    Check(w.Success, 'worker reports success');
    Check(w.ResultText = 'OK', 'ResultText is the assistant reply');
    Check(FakeCalled, 'transport was called');
    Check(FakeSawURL = 'https://api.example.com/v1/chat/completions',
      'endpoint uses the original snapshot BaseURL');
    Check(FakeSawAuth, 'Authorization: Bearer header present');
    Check(FakeSawAuthValue = OrigKey, 'Bearer uses the original snapshot key');
    Check(BodyUserContent(FakeSawBody) = FixedPrompt, 'body carries the fixed user prompt');
    Check(BodyModel(FakeSawBody) = 'gpt-4o', 'body carries the original constructor model');
    Check(w.TestClient.History.Count = 2, 'history has exactly one exchange');
    Check(w.TestClient.History.Role(0) = arUser, 'turn 0 is user');
    Check(w.TestClient.History.Content(0) = FixedPrompt, 'turn 0 content is the fixed prompt');
    Check(w.TestClient.History.Role(1) = arAssistant, 'turn 1 is assistant');
    Check(w.TestClient.History.Content(1) = 'OK', 'turn 1 content is the reply');
  finally
    w.Free;
  end;
end;

// Failure path: transport error embedding the exact original key. The worker must
// report False, a nonblank ResultText with the key redacted, and leave history empty.
procedure TestTransportFailureRedacted;
var p: TAIProvider; w: TAIConnectionTestThread;
begin
  WriteLn('TestTransportFailureRedacted');
  ResetFake;
  FakeReturn := False;
  FakeError := 'HTTP 401 rejected token ' + OrigKey + ' upstream';
  p := MakeProvider;
  w := TAIConnectionTestThread.Create(p, 'gpt-4o');
  try
    w.TestClient.Transport := @FakeTransport;
    FreeAndNil(p);   // snapshot owns everything from here
    w.Start;
    w.WaitFor;

    Check(not w.Success, 'worker reports failure');
    Check(Trim(w.ResultText) <> '', 'failure sets a nonblank ResultText');
    Check(Pos(OrigKey, w.ResultText) = 0, 'ResultText is redacted of the API key');
    Check(FakeCalled, 'transport was actually attempted');
    Check(w.TestClient.History.Count = 0, 'history unchanged on failure');
  finally
    w.Free;
  end;
end;

// Two workers own independent clients (and thus independent history).
procedure TestDistinctClients;
var p1, p2: TAIProvider; w1, w2: TAIConnectionTestThread;
begin
  WriteLn('TestDistinctClients');
  ResetFake;
  p1 := MakeProvider;
  p2 := MakeProvider;
  w1 := TAIConnectionTestThread.Create(p1, 'gpt-4o');
  w2 := TAIConnectionTestThread.Create(p2, 'gpt-4o');
  try
    Check(w1.TestClient <> nil, 'worker 1 owns a client');
    Check(w2.TestClient <> nil, 'worker 2 owns a client');
    Check(w1.TestClient <> w2.TestClient, 'each worker owns a distinct client');
    // Run the workers SERIALLY: FakeTransport writes shared module-global spies, so
    // concurrent Starts would race. This test proves ownership/isolation, not
    // parallel transport -- each worker records exactly its own single exchange.
    w1.TestClient.Transport := @FakeTransport;
    w2.TestClient.Transport := @FakeTransport;
    w1.Start; w1.WaitFor;
    ResetFake;
    w2.Start; w2.WaitFor;
    Check(w1.TestClient.History.Count = 2, 'worker 1 recorded its own exchange');
    Check(w2.TestClient.History.Count = 2, 'worker 2 recorded its own exchange');
  finally
    w1.Free; w2.Free; p1.Free; p2.Free;
  end;
end;

// A nil source must raise safely at construction (no worker leak, no crash).
procedure TestNilSourceRaises;
var raised: boolean; w: TAIConnectionTestThread;
begin
  WriteLn('TestNilSourceRaises');
  raised := False;
  w := nil;
  try
    w := TAIConnectionTestThread.Create(nil, 'gpt-4o');
  except
    on E: Exception do raised := True;
  end;
  Check(raised, 'nil source raises at construction');
  Check(w = nil, 'no worker instance escapes on nil source');
end;

// A clone failure mid-construction must also raise safely: the TThread ancestor is
// initialized first, so FPC's automatic Destroy runs cleanly. This is the exit-217
// regression guard -- the process must still terminate with no access violation.
procedure TestCloneFailureRaises;
var p: TAIProvider; raised: boolean; w: TAIConnectionTestThread;
begin
  WriteLn('TestCloneFailureRaises');
  raised := False;
  w := nil;
  p := MakeProvider;
  try
    AIConfigTestSetCloneFailureCountdown(1);   // next Clone raises deterministically
    try
      w := TAIConnectionTestThread.Create(p, 'gpt-4o');
    except
      on E: Exception do raised := True;
    end;
    AIConfigTestSetCloneFailureCountdown(0);   // disarm
    Check(raised, 'clone failure raises at construction');
    Check(w = nil, 'no worker instance escapes on clone failure');
  finally
    p.Free;
  end;
end;

begin
  TestSuccessOwnsSnapshot;
  TestTransportFailureRedacted;
  TestDistinctClients;
  TestNilSourceRaises;
  TestCloneFailureRaises;

  WriteLn;
  if Failures = 0 then
    WriteLn('ALL PASSED')
  else
  begin
    WriteLn(Failures, ' FAILURE(S)');
    ExitCode := 1;
  end;
end.
