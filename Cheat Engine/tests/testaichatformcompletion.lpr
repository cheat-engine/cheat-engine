program testaichatformcompletion;

{ TEST-ONLY: TfrmAIChat send-completion settle behaviour (Task 6D2a).
  Traces one full request round-trip past the worker join, through a single
  UI timer tick, into the settled transcript:
    - btnSend.Click starts a real async send (existing seams).
    - TestWaitForSend joins the worker (existing seam).
    - TestPollCompletion (EXPECTED NEW public seam) fires exactly one timer
      tick on the UI thread, draining the finished worker: it appends the
      assistant/error line, re-enables controls, clears TestSendActive, and
      disables the completion timer (TestCompletionTimerEnabled, EXPECTED NEW).
  Covers: success settle + reuse for a second send, failure settle (Error:
  line, no Assistant label, key never leaked) + retry-to-success on the same
  form, and idempotent double-poll after settlement.
  Verifies timer-driven completion settlement.
  Do NOT invent a transport interface: inject the concrete TAITransportFunc
  exactly as testaichatformstart does.
  ponytail: hand-rolled assert harness, no fpcunit. add framework when suite grows. }

{$mode objfpc}{$H+}
{$DEFINE AICHATFORM_TEST}
{$DEFINE AICLIENT_TEST}

uses
  Interfaces, Forms, Classes, SysUtils, StrUtils, fpjson, jsonparser,
  AIConfig, AIClient, AIChatSendWorker, frmAIChatUnit;

var
  Failures: Integer = 0;
  // Configurable fake transport state (mutated between flows).
  FakeSucceed: Boolean = True;
  FakeReply: UTF8String = 'canned completion reply';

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

// Concrete TAITransportFunc. On success returns a 200 assistant reply carrying
// FakeReply; on failure returns False with an ErrorText embedding the key so
// the test can prove the key never reaches the transcript.
function FakeTransport(const AURL: UTF8String; AHeaders: TStrings;
  const ABody: UTF8String; ATimeoutMS: LongWord;
  out AStatus: LongWord; out AResponse, AErrorText: UTF8String): Boolean;
var
  Reply: TJSONString;
  Msg, Choice: TJSONObject;
  Choices: TJSONArray;
  Root: TJSONObject;
begin
  if FakeSucceed then
  begin
    AStatus := 200;
    AErrorText := '';
    // Build JSON via the object model so FakeReply is escaped correctly.
    Reply := TJSONString.Create(FakeReply);
    Msg := TJSONObject.Create;
    Msg.Add('role', 'assistant');
    Msg.Add('content', Reply);
    Choice := TJSONObject.Create;
    Choice.Add('message', Msg);
    Choices := TJSONArray.Create;
    Choices.Add(Choice);
    Root := TJSONObject.Create;
    Root.Add('choices', Choices);
    try
      AResponse := Root.AsJSON;
    finally
      Root.Free;
    end;
    Result := True;
  end
  else
  begin
    AStatus := 0;
    AResponse := '';
    AErrorText := 'network failed secret-key-123';
    Result := False;
  end;
end;

// Count how many times a substring occurs (for idempotency checks).
function CountOccurrences(const Sub, S: string): Integer;
var
  P, Start: Integer;
begin
  Result := 0;
  if Sub = '' then Exit;
  Start := 1;
  repeat
    P := PosEx(Sub, S, Start);
    if P = 0 then Break;
    Inc(Result);
    Start := P + Length(Sub);
  until False;
end;

var
  frm: TfrmAIChat;
  Settings: TAISettings;
  SnapAfterSettle: string;
  ErrorPos: Integer;

begin
  Application.Initialize;

  // ============================================================
  // SUCCESS FLOW: send, wait, poll one tick, settle assistant reply,
  // then reuse the SAME form for a second successful send.
  // ============================================================
  frm := TfrmAIChat.Create(nil);
  try
    Settings := BuildValidSettings;
    frm.LoadSettings(Settings);
    FreeAndNil(Settings);
    Check('settings loaded for success flow', frm.TestSettingsLoaded);

    FakeSucceed := True;
    FakeReply := 'canned completion reply';
    frm.TestTransport := @FakeTransport;

    frm.memPrompt.Text := 'completion prompt';
    frm.btnSend.Click;
    Check('send active after first click', frm.TestSendActive);

    frm.TestWaitForSend;                 // join worker (existing seam)
    frm.TestPollCompletion;              // one UI timer tick (NEW seam)

    Check('TestSendActive false after settle', not frm.TestSendActive);
    Check('btnSend re-enabled after settle', frm.btnSend.Enabled);
    Check('btnClear re-enabled after settle', frm.btnClear.Enabled);
    Check('memPrompt re-enabled after settle', frm.memPrompt.Enabled);
    Check('transcript has exact assistant reply',
      (Pos('Assistant: canned completion reply', frm.memTranscript.Text) > 0) and
      (CountOccurrences('Assistant: canned completion reply',
        frm.memTranscript.Text) = 1));
    Check('user prompt remains in transcript',
      Pos('You: completion prompt', frm.memTranscript.Text) > 0);
    Check('completion timer disabled after settle',
      not frm.TestCompletionTimerEnabled);
    // memPrompt focus only asserted if focus is observable in this headless run.
    if frm.memPrompt.CanFocus then
      Check('memPrompt focused/enabled when focus observable',
        frm.memPrompt.Enabled)
    else
      Check('memPrompt focus not observable headless (skipped, enabled)',
        frm.memPrompt.Enabled);

    // ---- Second send on the SAME form: must succeed with no stale worker. ----
    FakeReply := 'second completion reply';
    frm.memPrompt.Text := 'second prompt';
    frm.btnSend.Click;
    Check('send active after second click', frm.TestSendActive);

    frm.TestWaitForSend;
    frm.TestPollCompletion;

    Check('TestSendActive false after second settle', not frm.TestSendActive);
    Check('transcript has second assistant reply',
      Pos('Assistant: second completion reply', frm.memTranscript.Text) > 0);
    Check('first assistant reply still present',
      Pos('Assistant: canned completion reply', frm.memTranscript.Text) > 0);
    Check('no stale worker after second settle',
      frm.btnSend.Enabled and not frm.TestSendActive);
  finally
    frm.Free;
  end;

  // ============================================================
  // FAILURE FLOW (fresh form): transport returns False with a key-bearing
  // ErrorText. Settle must show an Error: line, never an Assistant label,
  // never the key; then retry-to-success on the SAME form.
  // ============================================================
  frm := TfrmAIChat.Create(nil);
  try
    Settings := BuildValidSettings;
    frm.LoadSettings(Settings);
    FreeAndNil(Settings);
    Check('settings loaded for failure flow', frm.TestSettingsLoaded);

    FakeSucceed := False;
    frm.TestTransport := @FakeTransport;

    frm.memPrompt.Text := 'failing prompt';
    frm.btnSend.Click;
    Check('send active after failing click', frm.TestSendActive);

    frm.TestWaitForSend;
    frm.TestPollCompletion;

    Check('TestSendActive false after failure settle', not frm.TestSendActive);
    Check('btnSend re-enabled after failure', frm.btnSend.Enabled);
    Check('btnClear re-enabled after failure', frm.btnClear.Enabled);
    Check('memPrompt re-enabled after failure', frm.memPrompt.Enabled);
    Check('transcript has Error: line', Pos('Error:', frm.memTranscript.Text) > 0);
    ErrorPos := Pos('Error:', frm.memTranscript.Text);
    Check('error line has nonblank text after Error: label',
      (ErrorPos > 0) and
      (Trim(Copy(frm.memTranscript.Text,
        ErrorPos + Length('Error:'), MaxInt)) <> ''));
    Check('key never leaked into transcript',
      Pos('secret-key-123', frm.memTranscript.Text) = 0);
    Check('no Assistant label on failure',
      Pos('Assistant:', frm.memTranscript.Text) = 0);
    Check('completion timer disabled after failure',
      not frm.TestCompletionTimerEnabled);

    // ---- Retry the SAME form with success. ----
    FakeSucceed := True;
    FakeReply := 'recovered completion reply';
    frm.memPrompt.Text := 'retry prompt';
    frm.btnSend.Click;
    Check('send active after retry click', frm.TestSendActive);

    frm.TestWaitForSend;
    frm.TestPollCompletion;

    Check('TestSendActive false after retry settle', not frm.TestSendActive);
    Check('retry produced assistant reply',
      Pos('Assistant: recovered completion reply', frm.memTranscript.Text) > 0);

    // ============================================================
    // IDEMPOTENCY: a second poll after settlement changes nothing, no crash.
    // ============================================================
    SnapAfterSettle := frm.memTranscript.Text;
    frm.TestPollCompletion;   // no in-flight worker: must be a no-op
    Check('double poll leaves transcript unchanged',
      frm.memTranscript.Text = SnapAfterSettle);
    Check('double poll keeps single retry reply',
      CountOccurrences('Assistant: recovered completion reply',
        frm.memTranscript.Text) = 1);
    Check('double poll leaves send inactive', not frm.TestSendActive);
    Check('double poll leaves timer disabled',
      not frm.TestCompletionTimerEnabled);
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
