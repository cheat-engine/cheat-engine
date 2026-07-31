unit frmAIChatUnit;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ExtCtrls,
  LCLType, AIConfig, AIClient, AIChatSendWorker;

type

  { TfrmAIChat }

  TfrmAIChat = class(TForm)
    lblProvider: TLabel;
    lblModel: TLabel;
    memTranscript: TMemo;
    lblPrompt: TLabel;
    memPrompt: TMemo;
    btnSend: TButton;
    btnClear: TButton;
    procedure btnSendClick(Sender: TObject);
    procedure btnClearClick(Sender: TObject);
    procedure memPromptKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
  private
    FSettings: TAISettings;
    FWorker: TAIChatSendThread;
    FResolvedModel: UTF8String;
    FCompletionTimer: TTimer;    // polls the in-flight worker; on only while sending
    {$IFDEF AICHATFORM_TEST}
    {$IFDEF AICLIENT_TEST}
    FTestTransport: TAITransportFunc;
    {$ENDIF}
    function GetTestSettingsLoaded: boolean;
    function GetTestSendActive: boolean;
    function GetTestWorkerFinished: boolean;
    function GetTestCompletionTimerEnabled: boolean;
    {$ENDIF}
    procedure ResetLoadedState;
    // Resolves the active provider + its default model, exactly as a session would,
    // without touching the transport. False if nothing is loaded/active/valid.
    function ResolveActive(out ProviderName: string; out Model: UTF8String): boolean;
    procedure WaitAndFreeWorker;   // block on any in-flight worker, then free it
    procedure CompletionTimerTick(Sender: TObject);
    procedure SetSendingControls(Sending: boolean);
    procedure AppendTranscriptEntry(const AText: string);
  public
    {$IFDEF AICHATFORM_TEST}
    TestSendClicks: Integer;
    TestClearClicks: Integer;
    {$ENDIF}
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure LoadSettings(const Source: TAISettings);
    {$IFDEF AICHATFORM_TEST}
    property TestSettingsLoaded: boolean read GetTestSettingsLoaded;
    property TestSendActive: boolean read GetTestSendActive;
    property TestWorkerFinished: boolean read GetTestWorkerFinished;
    property TestCompletionTimerEnabled: boolean read GetTestCompletionTimerEnabled;
    {$IFDEF AICLIENT_TEST}
    property TestTransport: TAITransportFunc write FTestTransport;
    {$ENDIF}
    procedure TestWaitForSend;
    procedure TestPollCompletion;
    {$ENDIF}
  end;

implementation

{$R *.lfm}

{ TfrmAIChat }

constructor TfrmAIChat.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FSettings := nil;
  FWorker := nil;
  FResolvedModel := '';
  FCompletionTimer := TTimer.Create(Self);   // owned; freed with the form
  FCompletionTimer.Enabled := False;
  FCompletionTimer.Interval := 50;
  FCompletionTimer.OnTimer := @CompletionTimerTick;
end;

destructor TfrmAIChat.Destroy;
begin
  if FCompletionTimer <> nil then
    FCompletionTimer.Enabled := False;    // stop polling before we tear anything down
  if FWorker <> nil then
    FWorker.WaitFor;                      // never free a running thread
  FreeAndNil(FWorker);
  FreeAndNil(FSettings);
  FreeAndNil(FCompletionTimer);
  inherited Destroy;
end;

procedure TfrmAIChat.WaitAndFreeWorker;
begin
  if FCompletionTimer <> nil then
    FCompletionTimer.Enabled := False;    // no tick can settle behind our back
  if FWorker <> nil then
    FWorker.WaitFor;
  FreeAndNil(FWorker);
  SetSendingControls(False);              // unlock the UI we may have locked
end;

procedure TfrmAIChat.SetSendingControls(Sending: boolean);
begin
  btnSend.Enabled := not Sending;
  btnClear.Enabled := not Sending;
  memPrompt.Enabled := not Sending;
end;

procedure TfrmAIChat.AppendTranscriptEntry(const AText: string);
begin
  if memTranscript.Lines.Count > 0 then
    memTranscript.Lines.Add('');          // blank separator between entries
  memTranscript.Lines.Add(AText);
end;

procedure TfrmAIChat.ResetLoadedState;
begin
  FResolvedModel := '';
  lblProvider.Caption := 'Provider: not configured';
  lblModel.Caption := 'Model: not configured';
end;

// Resolve the active provider + its default model the same way a session would,
// without constructing one (no transport, no client). Exact GUID + exact,
// case-sensitive model membership, both non-blank.
function TfrmAIChat.ResolveActive(out ProviderName: string; out Model: UTF8String): boolean;
var
  idx, i: integer;
  p: TAIProvider;
begin
  Result := False;
  ProviderName := '';
  Model := '';
  if FSettings = nil then Exit;
  if Trim(FSettings.ActiveProviderID) = '' then Exit;
  idx := FSettings.IndexOfID(FSettings.ActiveProviderID);
  if idx < 0 then Exit;
  p := FSettings.Providers[idx];
  if Trim(p.DefaultModel) = '' then Exit;
  for i := 0 to p.Models.Count - 1 do
    if p.Models[i] = p.DefaultModel then   // exact, case-sensitive membership
    begin
      ProviderName := p.Name;
      Model := p.DefaultModel;
      Exit(True);
    end;
end;

procedure TfrmAIChat.LoadSettings(const Source: TAISettings);
var
  clone: TAISettings;
  pname: string;
  model: UTF8String;
begin
  WaitAndFreeWorker;          // settle any in-flight request before swapping config
  FreeAndNil(FSettings);
  ResetLoadedState;
  if Source = nil then Exit;

  clone := nil;
  try
    clone := Source.Clone;    // own an immutable snapshot; source edits can't reach us
    FSettings := clone;
    if ResolveActive(pname, model) then
    begin
      FResolvedModel := model;
      lblProvider.Caption := 'Provider: ' + pname;
      lblModel.Caption := 'Model: ' + model;
    end
    else
      FreeAndNil(FSettings);  // loaded but unusable: leave "not configured"
  except
    FSettings := nil;
    FreeAndNil(clone);        // frees the snapshot once; no key/detail surfaced
    ResetLoadedState;
  end;
end;

{$IFDEF AICHATFORM_TEST}
function TfrmAIChat.GetTestSettingsLoaded: boolean;
var pname: string; model: UTF8String;
begin
  Result := (FSettings <> nil) and ResolveActive(pname, model);
end;

function TfrmAIChat.GetTestSendActive: boolean;
begin
  Result := FWorker <> nil;
end;

function TfrmAIChat.GetTestWorkerFinished: boolean;
begin
  Result := (FWorker <> nil) and FWorker.IsFinished;
end;

function TfrmAIChat.GetTestCompletionTimerEnabled: boolean;
begin
  Result := (FCompletionTimer <> nil) and FCompletionTimer.Enabled;
end;

procedure TfrmAIChat.TestWaitForSend;
begin
  if FWorker <> nil then
    FWorker.WaitFor;          // block only; leave the worker for the form to settle
end;

procedure TfrmAIChat.TestPollCompletion;
begin
  CompletionTimerTick(nil);   // drive one settle attempt exactly as the timer would
end;
{$ENDIF}

procedure TfrmAIChat.CompletionTimerTick(Sender: TObject);
var
  ok: boolean;
  res: UTF8String;
begin
  if FWorker = nil then
  begin
    FCompletionTimer.Enabled := False;     // nothing to poll; make sure we're off
    Exit;
  end;
  if not FWorker.IsFinished then Exit;      // still running; poll again next tick

  FCompletionTimer.Enabled := False;        // finished: this is the single settle
  try
    try
      FWorker.WaitFor;                      // join the finished thread
      ok := FWorker.Success;
      res := FWorker.ResultText;
      FreeAndNil(FWorker);
      if ok then
        AppendTranscriptEntry('Assistant: ' + res)
      else
      begin
        if res = '' then
          res := 'AI request failed';       // blank fallback for a failed request
        AppendTranscriptEntry('Error: ' + res);
      end;
    except
      FreeAndNil(FWorker);                  // never surface a raw exception
      AppendTranscriptEntry('Error: AI request failed');
    end;
  finally
    FCompletionTimer.Enabled := False;
    SetSendingControls(False);
    if memPrompt.CanFocus then
      try
        memPrompt.SetFocus;
      except
      end;
  end;
end;

procedure TfrmAIChat.btnSendClick(Sender: TObject);
var
  prompt: UTF8String;
  w: TAIChatSendThread;
  pname: string;
  model: UTF8String;
begin
  {$IFDEF AICHATFORM_TEST}
  Inc(TestSendClicks);
  {$ENDIF}
  if FWorker <> nil then Exit;               // one request at a time

  prompt := memPrompt.Text;
  if Trim(prompt) = '' then
  begin
    AppendTranscriptEntry('Error: Enter a prompt.');
    Exit;
  end;

  if not ResolveActive(pname, model) then
  begin
    AppendTranscriptEntry('Error: AI settings are not configured.');
    Exit;
  end;

  // Create + inject + Start first, mutating no UI until the worker is running.
  // A failure here frees the suspended worker and leaves controls/prompt intact.
  w := nil;
  try
    w := TAIChatSendThread.Create(FSettings, FResolvedModel, prompt);
    {$IFDEF AICHATFORM_TEST}
    {$IFDEF AICLIENT_TEST}
    if Assigned(FTestTransport) then
      w.TestSession.TestClient.Transport := FTestTransport;
    {$ENDIF}
    {$ENDIF}
    w.Start;
  except
    FreeAndNil(w);
    AppendTranscriptEntry('Error: Unable to start AI request.');
    Exit;
  end;

  // Committed: record the turn and lock the UI, then poll for completion.
  FWorker := w;
  AppendTranscriptEntry('You: ' + prompt);
  memPrompt.Clear;
  SetSendingControls(True);
  FCompletionTimer.Enabled := True;
end;

procedure TfrmAIChat.btnClearClick(Sender: TObject);
begin
  if not btnClear.Enabled then Exit;         // never clear while a send is in flight
  {$IFDEF AICHATFORM_TEST}
  Inc(TestClearClicks);
  {$ENDIF}
  memTranscript.Clear;
end;

procedure TfrmAIChat.memPromptKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  if (Key = VK_RETURN) and (ssCtrl in Shift) then
  begin
    btnSend.Click;
    Key := 0;
  end;
end;

end.
