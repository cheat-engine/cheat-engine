program testaichatformlifecycle;

{ TEST-ONLY: TfrmAIChat worker-lifecycle tracer (Task 6D3a, 6D3 reviewer fix).
  Holds a real async send frozen INSIDE the transport (blocking on a global
  event) and probes the form's teardown/reload joins while a worker is in
  flight — the paths a canned/instant transport can never exercise:
    A. In-flight UI lock: prompt+click, wait until the transport has entered,
       then prove disabled btnSend.Click/btnClear.Click are inert AND that
       directly invoking the public handlers while busy hits their in-handler
       guards (send counts its click then bails on FWorker<>nil; clear returns
       before its counter). Worker still active, controls disabled, transcript
       keeps only the one You entry. Release, join, poll: settles and unlocks.
    B. Close while blocked: Free must BLOCK in Destroy's FWorker.WaitFor until
       the transport is released, then return with no leak/exception.
    C. LoadSettings while blocked: LoadSettings(second) must block in
       WaitAndFreeWorker, drop the old result safely, disable the timer, null
       the worker, re-enable controls, and repaint captions to the new
       provider; a follow-up send then settles normally.

  6D3 reviewer hardening: the transport records TransportTimedOut when its
  BLOCK_TIMEOUT_MS safety valve fires instead of a real release. Each blocked
  send resets the flag and asserts it stays 0 after the join/settle, so a lost
  release FAILS the test at the 30s valve rather than false-passing. Blocking
  joins (B Free, C LoadSettings) also assert an upper elapsed bound (<5000ms)
  so a hung join is caught well before the valve.

  Global Windows-compatible sync via SyncObjs TEvent (EnteredEvent/ReleaseEvent),
  one worker so a plain interlocked Calls counter suffices. TReleaseThread sleeps
  ~100ms then signals ReleaseEvent so a destructor/reload join has something to
  unblock it; the caller owns, waits on, and frees each releaser.
  Inject the concrete TAITransportFunc exactly as the sibling form tests do —
  no invented transport interface.
  ponytail: hand-rolled assert harness, no fpcunit. add framework when suite grows. }

{$mode objfpc}{$H+}
{$DEFINE AICHATFORM_TEST}
{$DEFINE AICLIENT_TEST}

uses
  Interfaces, Forms, Classes, SysUtils, SyncObjs,
  AIConfig, AIClient, AIChatSendWorker, frmAIChatUnit;

const
  ENTER_TIMEOUT_MS = 5000;    // generous ceiling for the worker to reach the transport
  BLOCK_TIMEOUT_MS = 30000;   // transport safety valve so a lost release can't hang forever
  JOIN_UPPER_MS    = 5000;    // a real join unblocks in ~100ms; anything near the valve is a hang

var
  Failures: Integer = 0;
  EnteredEvent: TEvent;       // set by the transport once it is inside (worker running)
  ReleaseEvent: TEvent;       // manual-reset; set to let the frozen transport return 200
  Calls: Integer = 0;         // transport invocations; one worker => interlocked is enough
  TransportTimedOut: Integer = 0; // set to 1 iff the transport hit BLOCK_TIMEOUT_MS unreleased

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

// A blocking TAITransportFunc: count the call, announce entry, then park on the
// global release gate. Return a canned 200 ONLY when genuinely released; if the
// safety valve fires instead, flag TransportTimedOut and fail the call so the
// test surfaces the lost release rather than silently completing at 30s.
function BlockingTransport(const AURL: UTF8String; AHeaders: TStrings;
  const ABody: UTF8String; ATimeoutMS: LongWord;
  out AStatus: LongWord; out AResponse, AErrorText: UTF8String): Boolean;
var
  WaitResult: TWaitResult;
begin
  InterLockedIncrement(Calls);
  EnteredEvent.SetEvent;                              // caller may now observe an in-flight worker
  WaitResult := ReleaseEvent.WaitFor(BLOCK_TIMEOUT_MS);// freeze here until the test releases us
  if WaitResult <> wrSignaled then
  begin
    InterLockedExchange(TransportTimedOut, 1);        // valve fired: this run must fail loudly
    AStatus := 0;
    AResponse := '';
    AErrorText := 'test transport release timeout';
    Result := False;
    Exit;
  end;
  AStatus := 200;
  AErrorText := '';
  AResponse := '{"choices":[{"message":{"role":"assistant","content":"lifecycle reply"}}]}';
  Result := True;
end;

type
  // Releaser for join tests: after a short sleep it opens ReleaseEvent so a
  // destructor/reload blocked in WaitFor unblocks. Caller waits on + frees it.
  TReleaseThread = class(TThread)
  protected
    procedure Execute; override;
  public
    constructor Create;
  end;

constructor TReleaseThread.Create;
begin
  inherited Create(True);       // suspended; caller Starts it at the blocking moment
  FreeOnTerminate := False;     // caller owns the lifetime (WaitFor + Free)
end;

procedure TReleaseThread.Execute;
begin
  Sleep(100);                   // give the join a moment to actually be blocking
  ReleaseEvent.SetEvent;
end;

// Build a valid, active OpenAI settings object with a single provider/model.
function BuildValidSettings(const AProviderName: string): TAISettings;
var
  P: TAIProvider;
begin
  Result := TAISettings.Create;
  P := TAIProvider.Create;
  P.Name := AProviderName;
  P.Protocol := apOpenAI;
  P.BaseURL := 'https://example.test/v1';
  P.APIKey := 'secret-key-123';
  P.Models.Add('gpt-4o');
  P.DefaultModel := 'gpt-4o';
  Result.AddProvider(P);
  Result.ActiveProviderID := P.ID;
end;

function WaitSignaled(Ev: TEvent; TimeoutMS: LongWord): Boolean;
begin
  Result := Ev.WaitFor(TimeoutMS) = wrSignaled;
end;

var
  frm: TfrmAIChat;
  Settings, Second: TAISettings;
  Snap: string;
  rel: TReleaseThread;
  t0, elapsed: QWord;
  BeforeSendClicks, BeforeClearClicks: Integer;

begin
  Application.Initialize;
  EnteredEvent := TEvent.Create(nil, True, False, '');  // manual reset, initially unset
  ReleaseEvent := TEvent.Create(nil, True, False, '');
  try
    // ============================================================
    // TEST A — in-flight UI: locked controls + inert re-clicks while blocked.
    // ============================================================
    WriteLn('TEST A: in-flight UI lock');
    frm := TfrmAIChat.Create(nil);
    try
      Settings := BuildValidSettings('Local Test');
      frm.LoadSettings(Settings);
      FreeAndNil(Settings);
      Check('A: settings loaded', frm.TestSettingsLoaded);

      Calls := 0;
      TransportTimedOut := 0;             // must remain 0: a genuine release settles this send
      EnteredEvent.ResetEvent;
      ReleaseEvent.ResetEvent;            // transport WILL block until we release it
      frm.TestTransport := @BlockingTransport;

      frm.memPrompt.Text := 'lifecycle prompt';
      frm.btnSend.Click;

      Check('A: transport entered (worker in flight)',
        WaitSignaled(EnteredEvent, ENTER_TIMEOUT_MS));
      Check('A: transport called exactly once', Calls = 1);
      Check('A: TestSendActive while blocked', frm.TestSendActive);
      Check('A: completion timer enabled while blocked', frm.TestCompletionTimerEnabled);
      Check('A: controls disabled while blocked',
        (not frm.btnSend.Enabled) and (not frm.btnClear.Enabled) and
        (not frm.memPrompt.Enabled));

      // Disabled real clicks first: Click is a no-op on a disabled control, so
      // neither the transport nor the transcript may move.
      Snap := frm.memTranscript.Text;
      frm.btnSend.Click;
      frm.btnClear.Click;

      // Now bypass the disabled guard and invoke the public handlers directly,
      // exercising their in-handler busy guards: btnSendClick counts its click
      // then bails on FWorker<>nil; btnClearClick returns before its counter
      // because btnClear.Enabled is false. Neither may touch state or transport.
      BeforeSendClicks := frm.TestSendClicks;
      BeforeClearClicks := frm.TestClearClicks;
      frm.btnSendClick(frm.btnSend);
      frm.btnClearClick(frm.btnClear);
      Check('A: transport still called once after busy re-invokes', Calls = 1);
      Check('A: transcript unchanged by busy re-invokes', frm.memTranscript.Text = Snap);
      Check('A: send handler counted exactly once while busy',
        frm.TestSendClicks = BeforeSendClicks + 1);
      Check('A: clear handler exited before its counter while busy',
        frm.TestClearClicks = BeforeClearClicks);
      Check('A: only the original You entry present',
        Pos('You: lifecycle prompt', frm.memTranscript.Text) > 0);
      Check('A: worker still active after busy re-invokes', frm.TestSendActive);
      Check('A: controls still disabled after busy re-invokes',
        (not frm.btnSend.Enabled) and (not frm.btnClear.Enabled));

      // Release the frozen transport, then join + settle.
      ReleaseEvent.SetEvent;
      frm.TestWaitForSend;
      frm.TestPollCompletion;
      Check('A: transport released cleanly (no valve timeout)', TransportTimedOut = 0);
      Check('A: TestSendActive false after settle', not frm.TestSendActive);
      Check('A: completion timer disabled after settle', not frm.TestCompletionTimerEnabled);
      Check('A: controls re-enabled after settle',
        frm.btnSend.Enabled and frm.btnClear.Enabled and frm.memPrompt.Enabled);
      Check('A: assistant reply settled into transcript',
        Pos('Assistant: lifecycle reply', frm.memTranscript.Text) > 0);
    finally
      frm.Free;
    end;

    // ============================================================
    // TEST B — close while blocked: Free must block in Destroy until released.
    // ============================================================
    WriteLn('TEST B: close while blocked');
    ReleaseEvent.ResetEvent;
    rel := nil;
    frm := TfrmAIChat.Create(nil);
    try
      Settings := BuildValidSettings('Local Test');
      frm.LoadSettings(Settings);
      FreeAndNil(Settings);

      Calls := 0;
      TransportTimedOut := 0;             // the releaser, not the valve, must free this send
      EnteredEvent.ResetEvent;
      frm.TestTransport := @BlockingTransport;

      frm.memPrompt.Text := 'close while blocked';
      frm.btnSend.Click;
      Check('B: transport entered (worker in flight)',
        WaitSignaled(EnteredEvent, ENTER_TIMEOUT_MS));

      // Start the releaser, then Free WITHOUT joining first: Destroy's FWorker.WaitFor
      // must block until the releaser opens the gate, then return cleanly.
      rel := TReleaseThread.Create;
      rel.Start;
      t0 := GetTickCount64;
      frm.Free;                           // blocks here until ReleaseEvent is set
      frm := nil;
      elapsed := GetTickCount64 - t0;
      Check('B: Free blocked until release (>=40ms)', elapsed >= 40);
      Check('B: Free join bounded, not hung (<5000ms)', elapsed < JOIN_UPPER_MS);
      Check('B: transport called exactly once', Calls = 1);
      Check('B: transport released cleanly (no valve timeout)', TransportTimedOut = 0);
      Check('B: process alive after blocked Free', True);
    finally
      if rel <> nil then
      begin
        rel.WaitFor;
        rel.Free;
      end;
      if frm <> nil then frm.Free;
    end;

    // ============================================================
    // TEST C — LoadSettings while blocked: reload joins, drops result, repaints.
    // ============================================================
    WriteLn('TEST C: LoadSettings while blocked');
    ReleaseEvent.ResetEvent;
    rel := nil;
    Second := nil;
    frm := TfrmAIChat.Create(nil);
    try
      Settings := BuildValidSettings('Local Test');
      frm.LoadSettings(Settings);
      FreeAndNil(Settings);

      Calls := 0;
      TransportTimedOut := 0;             // reload's join must be freed by the releaser
      EnteredEvent.ResetEvent;
      frm.TestTransport := @BlockingTransport;

      frm.memPrompt.Text := 'reload while blocked';
      frm.btnSend.Click;
      Check('C: transport entered (worker in flight)',
        WaitSignaled(EnteredEvent, ENTER_TIMEOUT_MS));
      Check('C: worker active before reload', frm.TestSendActive);

      // Second valid settings: different provider name, same (listed) model.
      Second := BuildValidSettings('Replacement');

      // Reload directly while a send is frozen: WaitAndFreeWorker must block on the
      // releaser, then swap config, drop the old worker's result, and repaint.
      rel := TReleaseThread.Create;
      rel.Start;
      t0 := GetTickCount64;
      frm.LoadSettings(Second);           // blocks until releaser opens the gate
      elapsed := GetTickCount64 - t0;

      Check('C: LoadSettings blocked until release (>=40ms)', elapsed >= 40);
      Check('C: LoadSettings join bounded, not hung (<5000ms)', elapsed < JOIN_UPPER_MS);
      Check('C: transport called exactly once during reload', Calls = 1);
      Check('C: transport released cleanly (no valve timeout)', TransportTimedOut = 0);
      Check('C: worker nil after reload join', not frm.TestSendActive);
      Check('C: completion timer off after reload', not frm.TestCompletionTimerEnabled);
      Check('C: controls re-enabled after reload',
        frm.btnSend.Enabled and frm.btnClear.Enabled and frm.memPrompt.Enabled);
      Check('C: new settings resolved after reload', frm.TestSettingsLoaded);
      Check('C: provider caption repainted to Replacement',
        Pos('Replacement', frm.lblProvider.Caption) > 0);
      Check('C: old blocked result dropped (no Assistant line)',
        Pos('Assistant:', frm.memTranscript.Text) = 0);

      rel.WaitFor;
      FreeAndNil(rel);
      FreeAndNil(Second);

      // Follow-up send after reload: ReleaseEvent is already open (manual-reset), so
      // the transport no longer blocks. It must run to a clean settle on this form.
      Calls := 0;
      EnteredEvent.ResetEvent;            // ReleaseEvent left SET => nonblocking transport
      frm.memPrompt.Text := 'post-reload prompt';
      frm.btnSend.Click;
      Check('C: follow-up send active', frm.TestSendActive);
      frm.TestWaitForSend;
      frm.TestPollCompletion;
      Check('C: follow-up transport called once', Calls = 1);
      Check('C: follow-up TestSendActive false after settle', not frm.TestSendActive);
      Check('C: follow-up assistant reply settled',
        Pos('Assistant: lifecycle reply', frm.memTranscript.Text) > 0);
    finally
      if rel <> nil then
      begin
        rel.WaitFor;
        rel.Free;
      end;
      Second.Free;
      frm.Free;
    end;
  finally
    EnteredEvent.Free;
    ReleaseEvent.Free;
  end;

  if Failures = 0 then
    WriteLn('ALL PASSED')
  else
  begin
    WriteLn(Failures, ' CHECK(S) FAILED');
    Halt(1);
  end;
end.
