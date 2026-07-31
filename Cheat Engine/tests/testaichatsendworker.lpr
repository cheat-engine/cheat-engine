program testaichatsendworker;

{$mode objfpc}{$H+}
{$APPTYPE CONSOLE}
{$DEFINE AICLIENT_TEST}

// Task 6B1a TEST-ONLY tracer that verifies the AIChatSendWorker unit.
//
// Exercises the public API the async send worker exposes:
//   constructor TAIChatSendThread.Create(Settings: TAISettings;
//                                         const RequestedModel, Prompt: UTF8String);
//     -- created SUSPENDED (start via inherited TThread.Start)
//   property IsFinished: boolean;        // False until the worker run completes
//   property Success: boolean;  read-only // True on a fully successful round-trip
//   property ResultText: UTF8String; read-only // assistant reply on success;
//                                              // on failure, the REDACTED error text
//   {$IFDEF AICLIENT_TEST} property TestSession: TAIChatSession; {$ENDIF}
//
// The worker owns a TAIChatSession snapshot at construction, so the source TAISettings
// may be mutated and freed before Start without affecting the in-flight run.

uses
  Classes, SysUtils, fpjson, jsonparser,
  AIConfig, AIClient, AIChatSession, AIChatSendWorker;

const
  KEY = 'secret-key-123';

var
  Failures: integer = 0;
  // --- Fake transport configuration + capture (globals; one worker in flight). ---
  gFailTransport: boolean = False;
  gCalls: integer = 0;
  gURL:   UTF8String = '';
  gModel: UTF8String = '';
  gPrompt: UTF8String = '';

procedure Check(Cond: boolean; const Name: string);
begin
  if Cond then
    WriteLn('PASS: ', Name)
  else
  begin
    WriteLn('FAIL: ', Name);
    Inc(Failures);
  end;
end;

// Configurable fake OpenAI transport. Captures URL + (model, LAST user prompt) from
// the body. When gFailTransport: returns a transport failure whose error text embeds
// the raw key (proving the worker/client redaction path scrubs it). Otherwise a 200
// with a fixed assistant reply. Signature must match AIClient.TAITransportFunc.
function FakeTransport(const AURL: UTF8String; AHeaders: TStrings;
  const ABody: UTF8String; ATimeoutMS: LongWord;
  out AStatus: LongWord; out AResponse, AErrorText: UTF8String): Boolean;
var
  root, msgN: TJSONData;
  obj: TJSONObject;
  msgs: TJSONArray;
begin
  Inc(gCalls);
  gURL := AURL;
  gModel := '';
  gPrompt := '';
  root := GetJSON(ABody);
  try
    obj := root as TJSONObject;
    gModel := UTF8String(obj.Get('model', ''));
    msgs := obj.Arrays['messages'];
    if (msgs <> nil) and (msgs.Count > 0) then
    begin
      msgN := msgs.Items[msgs.Count - 1];   // last message = current user prompt
      gPrompt := UTF8String((msgN as TJSONObject).Get('content', ''));
    end;
  finally
    root.Free;
  end;

  if gFailTransport then
  begin
    AStatus := 0;
    AResponse := '';
    AErrorText := 'network failed ' + KEY;   // raw key present -> must be redacted
    Result := False;
    Exit;
  end;

  AStatus := 200;
  AResponse :=
    '{"choices":[{"message":{"role":"assistant","content":"assistant reply"}}]}';
  AErrorText := '';
  Result := True;
end;

// Build the active settings snapshot: OpenAI provider at the given endpoint/key/model.
// Uses AddProvider + the auto-generated provider ID (working fixture API).
function MakeSettings: TAISettings;
var
  prov: TAIProvider;
begin
  Result := TAISettings.Create;
  prov := TAIProvider.Create;
  prov.Name := 'Test Provider';
  prov.Protocol := apOpenAI;
  prov.BaseURL := 'https://example.test/v1';
  prov.APIKey := KEY;
  prov.Models.Add('gpt-4o');
  prov.DefaultModel := 'gpt-4o';
  Result.AddProvider(prov);
  Result.ActiveProviderID := prov.ID;
end;

// ---------------------------------------------------------------------------
// Test: happy path. Snapshot survives a mutate+free of the source before Start;
// exact URL/model/prompt reach the transport; history holds the user+assistant pair.
// ---------------------------------------------------------------------------
procedure TestSuccess;
var
  Settings: TAISettings;
  worker: TAIChatSendThread;
begin
  gFailTransport := False;
  Settings := MakeSettings;
  worker := TAIChatSendThread.Create(Settings, 'gpt-4o', 'async arbitrary prompt');
  try
    worker.TestSession.TestClient.Transport := @FakeTransport;

    // Prove the session snapshotted: corrupt then free the source before Start.
    Settings.Providers[0].BaseURL := 'https://tampered.invalid';
    Settings.Providers[0].APIKey := 'tampered';
    FreeAndNil(Settings);

    Check(not worker.IsFinished, 'success: not IsFinished before Start');

    worker.Start;
    worker.WaitFor;

    Check(worker.IsFinished, 'success: IsFinished after WaitFor');
    Check(worker.Success, 'success: Success = True');
    Check(worker.ResultText = 'assistant reply', 'success: ResultText = assistant reply');
    Check(gURL = 'https://example.test/v1/chat/completions', 'success: exact request URL');
    Check(gModel = 'gpt-4o', 'success: exact model in body');
    Check(gPrompt = 'async arbitrary prompt', 'success: exact prompt in body');

    Check(worker.TestSession.History <> nil, 'success: session History present');
    if worker.TestSession.History <> nil then
    begin
      Check(worker.TestSession.History.Count = 2, 'success: History has exactly 2 turns');
      if worker.TestSession.History.Count = 2 then
      begin
        Check(worker.TestSession.History.Role(0) = arUser, 'success: turn 0 is user');
        Check(worker.TestSession.History.Content(0) = 'async arbitrary prompt',
          'success: turn 0 content = prompt');
        Check(worker.TestSession.History.Role(1) = arAssistant, 'success: turn 1 is assistant');
        Check(worker.TestSession.History.Content(1) = 'assistant reply',
          'success: turn 1 content = reply');
      end;
    end;
  finally
    worker.Free;
  end;
end;

// ---------------------------------------------------------------------------
// Test 1: nil settings -> generic, key-free, nonblank exception; no worker escapes.
// ---------------------------------------------------------------------------
procedure TestNilSettingsRaises;
var
  worker: TAIChatSendThread;
  raised: boolean;
  msg: string;
begin
  worker := nil;
  raised := False;
  msg := '';
  try
    worker := TAIChatSendThread.Create(nil, 'gpt-4o', 'p');
  except
    on E: Exception do
    begin
      raised := True;
      msg := E.Message;
    end;
  end;
  Check(raised, 'nil settings: constructor raises');
  Check(Trim(msg) <> '', 'nil settings: message is nonblank');
  Check(Pos(KEY, msg) = 0, 'nil settings: message is key-free');
  Check(worker = nil, 'nil settings: no worker instance escaped');
  // Failed ctor frees the instance itself; nothing to Free here.
end;

// ---------------------------------------------------------------------------
// Test 2: deterministic clone fault. Arm the AICONFIG_TEST countdown so the next
// provider Clone raises inside the worker ctor; verify the source is left intact and
// the live-clone balance is restored, then that a normal worker builds and can be
// freed WITHOUT Start (suspended destructor path).
// ---------------------------------------------------------------------------
procedure TestCloneFaultThenClean;
var
  Settings: TAISettings;
  worker: TAIChatSendThread;
  raised: boolean;
  msg: string;
  baseline: integer;
begin
  gFailTransport := False;
  Settings := MakeSettings;
  try
    {$IFDEF AICONFIG_TEST}
    baseline := AIConfigTestLiveCloneAllocations;
    AIConfigTestSetCloneFailureCountdown(1);   // next Clone raises
    raised := False;
    msg := '';
    worker := nil;
    try
      try
        worker := TAIChatSendThread.Create(Settings, 'gpt-4o', 'p');
      except
        on E: Exception do
        begin
          raised := True;
          msg := E.Message;
        end;
      end;
    finally
      AIConfigTestSetCloneFailureCountdown(0); // always disarm
    end;
    Check(raised, 'clone fault: constructor raises on injected clone failure');
    Check(Pos(KEY, msg) = 0, 'clone fault: message is key-free');
    Check(worker = nil, 'clone fault: no worker instance escaped');
    Check(AIConfigTestLiveCloneAllocations = baseline, 'clone fault: live-clone balance restored');
    {$ENDIF}

    // Source must be untouched by the failed clone.
    Check(Settings.Providers[0].APIKey = KEY, 'clone fault: source still usable');

    // A normal worker now constructs; free it WITHOUT Start (suspended destructor).
    worker := TAIChatSendThread.Create(Settings, 'gpt-4o', 'p');
    worker.Free;
    Check(True, 'clone fault: suspended worker freed without Start');
  finally
    Settings.Free;
  end;
end;

// ---------------------------------------------------------------------------
// Test 3: failure worker. Transport fails with a key-bearing error; the worker
// reports Success=False, a nonblank REDACTED ResultText (exact key absent), and an
// empty history. Runs the full async path with no AV.
// ---------------------------------------------------------------------------
procedure TestFailureWorker;
var
  Settings: TAISettings;
  worker: TAIChatSendThread;
begin
  gFailTransport := True;
  Settings := MakeSettings;
  worker := TAIChatSendThread.Create(Settings, 'gpt-4o', 'will fail');
  try
    worker.TestSession.TestClient.Transport := @FakeTransport;
    FreeAndNil(Settings);

    worker.Start;
    worker.WaitFor;

    Check(worker.IsFinished, 'failure: IsFinished after WaitFor');
    Check(not worker.Success, 'failure: Success = False');
    Check(Trim(worker.ResultText) <> '', 'failure: ResultText is nonblank');
    Check(Pos(KEY, worker.ResultText) = 0, 'failure: exact key absent from ResultText');
    Check(worker.TestSession.History <> nil, 'failure: session History present');
    if worker.TestSession.History <> nil then
      Check(worker.TestSession.History.Count = 0, 'failure: History has 0 turns');
  finally
    worker.Free;
  end;
end;

// ---------------------------------------------------------------------------
// Test 4: two workers built from one source own fully distinct state. Freed while
// still suspended (never Started) without AV.
// ---------------------------------------------------------------------------
procedure TestDistinctWorkers;
var
  Settings: TAISettings;
  w1, w2: TAIChatSendThread;
begin
  gFailTransport := False;
  Settings := MakeSettings;
  w1 := nil; w2 := nil;
  try
    w1 := TAIChatSendThread.Create(Settings, 'gpt-4o', 'p1');
    w2 := TAIChatSendThread.Create(Settings, 'gpt-4o', 'p2');

    Check(w1.TestSession <> w2.TestSession, 'distinct: TestSession pointers differ');
    Check(w1.TestSession.TestClient <> w2.TestSession.TestClient,
      'distinct: TestClient pointers differ');
    Check(w1.TestSession.History <> w2.TestSession.History,
      'distinct: History pointers differ');
  finally
    w1.Free;   // both freed suspended (never Started)
    w2.Free;
  end;
  Settings.Free;
  Check(True, 'distinct: both suspended workers freed safely');
end;

begin
  TestSuccess;
  TestNilSettingsRaises;
  TestCloneFaultThenClean;
  TestFailureWorker;
  TestDistinctWorkers;

  WriteLn('----------------------------------------');
  if Failures = 0 then
    WriteLn('ALL PASSED')
  else
  begin
    WriteLn(Failures, ' CHECK(S) FAILED');
    ExitCode := 1;
  end;
end.
