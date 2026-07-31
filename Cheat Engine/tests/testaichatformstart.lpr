program testaichatformstart;

{ TEST-ONLY: TfrmAIChat first-popup start behaviour (Task 6D1a).
  Drives the expected LoadSettings/send seams on the chat form:
    - LoadSettings(Settings) populates provider/model captions from an
      application-owned copy, surviving mutation/free of the source.
    - btnSend.Click on a valid config starts an async send: controls lock,
      the prompt is echoed into the transcript, memPrompt clears.
    - a fake TAITransportFunc parses the outgoing JSON and captures the LAST
      messages[].content (the user prompt) verbatim, then returns a canned
      200 assistant reply.
    - invalid/empty settings never start a worker and surface a safe,
      keyless setup error.
  Regression (Task 6D1): the sent prompt must be byte-for-byte the memPrompt
  text, including internal LineEnding and trailing spaces. RED against
  current TrimRight production.
  ponytail: hand-rolled assert harness, no fpcunit. add framework when suite grows. }

{$mode objfpc}{$H+}
{$DEFINE AICHATFORM_TEST}

uses
  Interfaces, Forms, Classes, SysUtils, fpjson, jsonparser,
  AIConfig, AIClient, AIChatSendWorker, frmAIChatUnit;

var
  Failures: Integer = 0;
  LastPrompt: UTF8String = '';

procedure Check(const Msg: string; Cond: Boolean);
begin
  if Cond then
    WriteLn('  ok  - ', Msg)
  else
  begin
    WriteLn('  FAIL- ', Msg);
    Inc(Failures);
  end;
end;

// Build a valid, active OpenAI settings object with a single provider/model.
function BuildValidSettings: TAISettings;
var
  P: TAIProvider;
begin
  Result := TAISettings.Create;
  P := TAIProvider.Create;
  P.Name := 'Local Test';
  P.Protocol := apOpenAI;
  P.BaseURL := 'https://example.test/v1';
  P.APIKey := 'secret-key-123';
  P.Models.Add('gpt-4o');
  P.DefaultModel := 'gpt-4o';
  Result.AddProvider(P);
  Result.ActiveProviderID := P.ID;
end;

// Fake transport matching TAITransportFunc: parse the outgoing body, extract
// the LAST messages[].content into LastPrompt, and return a canned 200 reply.
function FakeTransport(const AURL: UTF8String; AHeaders: TStrings;
  const ABody: UTF8String; ATimeoutMS: LongWord;
  out AStatus: LongWord; out AResponse, AErrorText: UTF8String): Boolean;
var
  Root: TJSONData;
  Msgs: TJSONArray;
begin
  LastPrompt := '';
  Root := GetJSON(ABody);
  try
    Msgs := TJSONObject(Root).Arrays['messages'];
    if Msgs.Count > 0 then
      LastPrompt := TJSONObject(Msgs.Items[Msgs.Count - 1]).Get('content', '');
  finally
    Root.Free;
  end;
  AStatus := 200;
  AErrorText := '';
  AResponse :=
    '{"choices":[{"message":{"role":"assistant","content":"canned reply"}}]}';
  Result := True;
end;

var
  frm: TfrmAIChat;
  Settings: TAISettings;
  ExactPrompt: UTF8String;

begin
  Application.Initialize;

  // ==================== Valid settings: load + real send ====================
  frm := TfrmAIChat.Create(nil);
  try
    Settings := BuildValidSettings;

    frm.LoadSettings(Settings);
    // Source is the caller's to mutate/free; the form must keep its own copy.
    Settings.ActiveProviderID := 'mutated-after-load';
    FreeAndNil(Settings);

    Check('lblProvider caption = "Provider: Local Test"',
      frm.lblProvider.Caption = 'Provider: Local Test');
    Check('lblModel caption = "Model: gpt-4o"',
      frm.lblModel.Caption = 'Model: gpt-4o');
    Check('TestSettingsLoaded after LoadSettings', frm.TestSettingsLoaded);
    Check('TestSendActive false before send', not frm.TestSendActive);

    // Inject the fake transport and click Send for real.
    frm.TestTransport := @FakeTransport;

    // Prompt with an internal newline and two trailing spaces: production must
    // NOT trim these away on the wire.
    ExactPrompt := 'first popup prompt' + LineEnding + 'tail  ';
    frm.memPrompt.Text := ExactPrompt;
    frm.btnSend.Click;

    Check('TestSendActive true after click', frm.TestSendActive);
    Check('btnSend disabled during send', not frm.btnSend.Enabled);
    Check('btnClear disabled during send', not frm.btnClear.Enabled);
    Check('memPrompt disabled during send', not frm.memPrompt.Enabled);
    Check('transcript echoes exact "You: " + prompt contiguously',
      Pos('You: ' + ExactPrompt, frm.memTranscript.Text) > 0);
    Check('memPrompt cleared after send start', frm.memPrompt.Text = '');

    // Wait for the worker to finish WITHOUT letting the UI timer settle the
    // send (transcript settle is a later slice).
    frm.TestWaitForSend;
    Check('TestWorkerFinished after wait', frm.TestWorkerFinished);
    Check('captured JSON prompt equals memPrompt text exactly',
      LastPrompt = ExactPrompt);
  finally
    frm.Free;   // safe after TestWaitForSend joined the worker
  end;

  // ==================== Invalid/empty settings: no send ====================
  frm := TfrmAIChat.Create(nil);
  try
    Settings := TAISettings.Create;   // empty: no active provider, no key
    frm.LoadSettings(Settings);
    FreeAndNil(Settings);

    Check('lblProvider not configured on empty',
      Pos('Local Test', frm.lblProvider.Caption) = 0);
    Check('lblModel not configured on empty',
      Pos('gpt-4o', frm.lblModel.Caption) = 0);

    frm.memPrompt.Text := 'ignored prompt';
    frm.btnSend.Click;

    Check('empty settings do not start worker', not frm.TestSendActive);
    Check('transcript has nonblank setup error',
      Trim(frm.memTranscript.Text) <> '');
    Check('setup error leaks no key',
      Pos('secret-key-123', frm.memTranscript.Text) = 0);
  finally
    frm.Free;
  end;

  if Failures = 0 then
    WriteLn('ALL PASSED')
  else
  begin
    WriteLn(Failures, ' CHECK(S) FAILED');
    Halt(1);
  end;
end.
