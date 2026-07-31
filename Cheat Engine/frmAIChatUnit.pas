unit frmAIChatUnit;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, LCLType,
  AIConfig, AIClient, AIChatSendWorker;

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
    {$IFDEF AICHATFORM_TEST}
    {$IFDEF AICLIENT_TEST}
    FTestTransport: TAITransportFunc;
    {$ENDIF}
    function GetTestSettingsLoaded: boolean;
    function GetTestSendActive: boolean;
    function GetTestWorkerFinished: boolean;
    {$ENDIF}
    procedure ResetLoadedState;
    // Resolves the active provider + its default model, exactly as a session would,
    // without touching the transport. False if nothing is loaded/active/valid.
    function ResolveActive(out ProviderName: string; out Model: UTF8String): boolean;
    procedure WaitAndFreeWorker;   // block on any in-flight worker, then free it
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
    {$IFDEF AICLIENT_TEST}
    property TestTransport: TAITransportFunc write FTestTransport;
    {$ENDIF}
    procedure TestWaitForSend;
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
end;

destructor TfrmAIChat.Destroy;
begin
  if FWorker <> nil then
    FWorker.WaitFor;          // never free a running thread
  FreeAndNil(FWorker);
  FreeAndNil(FSettings);
  inherited Destroy;
end;

procedure TfrmAIChat.WaitAndFreeWorker;
begin
  if FWorker <> nil then
    FWorker.WaitFor;
  FreeAndNil(FWorker);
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

procedure TfrmAIChat.TestWaitForSend;
begin
  if FWorker <> nil then
    FWorker.WaitFor;          // block only; leave the worker for the form to settle
end;
{$ENDIF}

procedure TfrmAIChat.btnSendClick(Sender: TObject);
var
  prompt: UTF8String;
  w: TAIChatSendThread;
  pname: string;
  model: UTF8String;

  procedure AppendLine(const AText: string);
  begin
    if memTranscript.Lines.Count > 0 then
      memTranscript.Lines.Add('');           // blank separator between entries
    memTranscript.Lines.Add(AText);
  end;

begin
  {$IFDEF AICHATFORM_TEST}
  Inc(TestSendClicks);
  {$ENDIF}
  if FWorker <> nil then Exit;               // one request at a time

  prompt := memPrompt.Text;
  if Trim(prompt) = '' then
  begin
    AppendLine('Error: Enter a prompt.');
    Exit;
  end;

  if not ResolveActive(pname, model) then
  begin
    AppendLine('Error: AI settings are not configured.');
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
    AppendLine('Error: Unable to start AI request.');
    Exit;
  end;

  // Committed: record the turn and lock the UI for the duration of the request.
  FWorker := w;
  AppendLine('You: ' + prompt);
  memPrompt.Clear;
  btnSend.Enabled := False;
  btnClear.Enabled := False;
  memPrompt.Enabled := False;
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
