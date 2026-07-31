unit frmAISettingsUnit;

{$mode objfpc}{$H+}

// AI provider settings form.
// Task 5A: UI shell (masking toggle, Cancel-closes).
// Task 5B: working-clone + provider-selection binding. The form owns a private
//   clone of the caller's TAISettings for its lifetime; the caller is never
//   mutated. No CRUD, no Save/persist, no connection test yet.

interface

uses
  Classes, SysUtils, Forms, Controls, StdCtrls, ExtCtrls, AIConfig, AIClient;

type

  { TfrmAISettings }

  TfrmAISettings = class(TForm)
    lblProviders: TLabel;
    lbProviders: TListBox;
    btnAddProvider: TButton;
    btnDeleteProvider: TButton;
    pnlEditor: TPanel;
    lblName: TLabel;
    edtName: TEdit;
    lblProtocol: TLabel;
    cmbProtocol: TComboBox;
    lblBaseURL: TLabel;
    edtBaseURL: TEdit;
    lblAPIKey: TLabel;
    edtAPIKey: TEdit;
    cbShowKey: TCheckBox;
    lblModels: TLabel;
    lbModels: TListBox;
    btnAddModel: TButton;
    btnRemoveModel: TButton;
    edtNewModel: TEdit;
    lblNewModel: TLabel;
    lblDefaultModel: TLabel;
    cmbDefaultModel: TComboBox;
    btnTestConnection: TButton;
    btnCancel: TButton;
    btnSave: TButton;
    procedure btnSaveClick(Sender: TObject);
    procedure cbShowKeyChange(Sender: TObject);
    procedure btnCancelClick(Sender: TObject);
    procedure btnAddProviderClick(Sender: TObject);
    procedure btnDeleteProviderClick(Sender: TObject);
    procedure btnAddModelClick(Sender: TObject);
    procedure btnRemoveModelClick(Sender: TObject);
    procedure ProvidersSelectionChange(Sender: TObject; User: boolean);
  private
    FSettings: TAISettings;   // owned working clone; freed with the form
    FClient: TAIClient;       // owned per-form chat client; freed with the form
    FPublishedSettings: TAISettings; // owned successful save clone until taken
    FCurrentIndex: integer;   // provider currently mirrored into the editor, or -1
    FSaveFileName: string;
    FLastSaveError: string;
    function EffectiveSaveFileName: string;
    procedure LoadProviderIntoControls(Index: integer);
    procedure FlushControlsToProvider(Index: integer);
    procedure ClearEditor;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    // Take a private clone of Source (nil => an empty owned clone) and bind the
    // editor to it. Safe to call more than once; the previous clone is freed.
    procedure LoadSettings(const Source: TAISettings);
    function TrySaveToFile(const FileName: string; out PublishedSettings: TAISettings;
      out Error: string): boolean;
    // Synchronously test the current provider: flush the editor, resolve the model,
    // and send a fixed prompt through the form-owned client. True => ResultText is
    // the reply; False => ResultText is a nonblank, key-safe error. No UI/modal/
    // persistence state is touched; the caller's source is never mutated.
    function TryTestCurrentConnection(out ResultText: UTF8String): boolean;
    function TakeSavedSettings: TAISettings;
    // Read-only: the form retains ownership; callers must not free or mutate it.
    property WorkingSettings: TAISettings read FSettings;
    property SaveFileName: string read FSaveFileName write FSaveFileName;
    property LastSaveError: string read FLastSaveError;
    {$IFDEF AICLIENT_TEST}
    // Read-only: the form owns and frees this client. Exposed only so tests can
    // assert ownership and (later) inject a fake Transport.
    property TestClient: TAIClient read FClient;
    {$ENDIF}
  end;

implementation

uses
  AIConfigStore;

{$R *.lfm}

{ TfrmAISettings }

function ExactIndexOf(Items: TStrings; const Value: string): integer;
var i: integer;
begin
  Result := -1;
  for i := 0 to Items.Count - 1 do
    if Items[i] = Value then Exit(i);
end;

constructor TfrmAISettings.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FClient := TAIClient.Create;   // per-form owned client; freed in Destroy
  try
    FSaveFileName := AIConfigStore_DefaultFileName;
  except
    FreeAndNil(FClient);         // later init failed: don't leak the client
    raise;
  end;
end;

function TfrmAISettings.EffectiveSaveFileName: string;
begin
  Result := FSaveFileName;
  if Trim(Result) = '' then
    Result := AIConfigStore_DefaultFileName;
end;

procedure TfrmAISettings.btnSaveClick(Sender: TObject);
var published: TAISettings; err: string;
begin
  published := nil;
  FreeAndNil(FPublishedSettings);
  FLastSaveError := '';
  if TrySaveToFile(EffectiveSaveFileName, published, err) then
  begin
    FPublishedSettings.Free;
    FPublishedSettings := published;
    published := nil;
    ModalResult := mrOk;
  end
  else
  begin
    published.Free;
    FLastSaveError := err;
    ModalResult := mrNone;
  end;
end;

procedure TfrmAISettings.cbShowKeyChange(Sender: TObject);
begin
  // Toggle masking only; does not touch the key value.
  if cbShowKey.Checked then
    edtAPIKey.PasswordChar := #0
  else
    edtAPIKey.PasswordChar := '*';
end;

procedure TfrmAISettings.btnCancelClick(Sender: TObject);
begin
  // Works for both modal (with Cancel=True/ESC) and modeless use.
  // The owned clone is discarded in Destroy; the caller's object is untouched.
  Close;
end;

destructor TfrmAISettings.Destroy;
begin
  FreeAndNil(FClient);
  FreeAndNil(FPublishedSettings);
  FreeAndNil(FSettings);
  inherited Destroy;
end;

function TfrmAISettings.TakeSavedSettings: TAISettings;
begin
  Result := FPublishedSettings;
  FPublishedSettings := nil;
end;

procedure TfrmAISettings.LoadSettings(const Source: TAISettings);
var idx: integer; temp, old: TAISettings;
begin
  // Build the replacement clone BEFORE touching the old one, so a self-source
  // alias (Source = FSettings) is cloned while still alive, and a failed
  // construction leaves the old FSettings and UI untouched.
  temp := nil;
  try
    // nil source => empty owned clone (never bind directly to the caller's object).
    if Source = nil then
      temp := TAISettings.Create
    else
      temp := Source.Clone;
    // Creation succeeded: swap in the new clone, then free the old one.
    old := FSettings;
    FSettings := temp;
    temp := nil;
    old.Free;
  finally
    temp.Free;  // only non-nil if Clone/Create raised before the swap
  end;
  FCurrentIndex := -1;

  lbProviders.Items.BeginUpdate;
  try
    lbProviders.Clear;
    for idx := 0 to FSettings.Count - 1 do
      lbProviders.Items.Add(FSettings.Providers[idx].Name);
  finally
    lbProviders.Items.EndUpdate;
  end;

  // Select active provider by ID, else first, else nothing.
  if FSettings.Count = 0 then
  begin
    lbProviders.ItemIndex := -1;
    ClearEditor;
    Exit;
  end;
  idx := FSettings.IndexOfID(FSettings.ActiveProviderID);
  if idx < 0 then idx := 0;
  lbProviders.ItemIndex := idx;
  LoadProviderIntoControls(idx);
end;

function TfrmAISettings.TrySaveToFile(const FileName: string;
  out PublishedSettings: TAISettings; out Error: string): boolean;
var candidate: TAISettings;
begin
  Result := False;
  PublishedSettings := nil;
  Error := '';
  candidate := nil;
  try
    if FSettings = nil then
    begin Error := 'Settings are not loaded'; Exit; end;
    if Trim(FileName) = '' then
    begin Error := 'File name is required'; Exit; end;

    FlushControlsToProvider(FCurrentIndex);
    candidate := FSettings.Clone;
    try
      if not candidate.Validate(Error) then Exit;
      if not AIConfigStore_Save(candidate, FileName, Error) then
      begin
        if Error = '' then Error := 'Save failed';
        Exit;
      end;

      PublishedSettings := candidate;
      candidate := nil;
      Result := True;
    finally
      candidate.Free;
    end;
  except
    on E: Exception do
      Error := E.Message;
  end;
  if (not Result) and (Error = '') then
    Error := 'Save failed';
end;

function TfrmAISettings.TryTestCurrentConnection(out ResultText: UTF8String): boolean;
const FixedPrompt = 'Reply with OK.';
var p: TAIProvider; model, reply, err: UTF8String;
begin
  Result := False;
  ResultText := '';
  try
    if (FSettings = nil) or (FClient = nil) then
    begin ResultText := 'Settings are not loaded'; Exit; end;
    if (FCurrentIndex < 0) or (FCurrentIndex >= FSettings.Count) then
    begin ResultText := 'No provider is selected'; Exit; end;

    // Commit the editor into the current provider so the test uses live edits.
    FlushControlsToProvider(FCurrentIndex);
    p := FSettings.Providers[FCurrentIndex];

    // Model = the exact selected combo item, else the provider's default. Existence
    // and non-blankness are enforced by FClient.Send (delegated validation).
    if (cmbDefaultModel.ItemIndex >= 0)
       and (cmbDefaultModel.ItemIndex < cmbDefaultModel.Items.Count) then
      model := cmbDefaultModel.Items[cmbDefaultModel.ItemIndex]
    else
      model := p.DefaultModel;

    if FClient.Send(p, model, FixedPrompt, reply, err) then
    begin
      ResultText := reply;
      Result := True;
    end
    else
    begin
      ResultText := err;
      if Trim(ResultText) = '' then ResultText := 'Connection test failed';
    end;
  except
    on E: Exception do
    begin
      Result := False;
      ResultText := 'Connection test failed';   // never leak an exception message
    end;
  end;
end;

// Fired when the provider selection changes. Flush the outgoing provider's edits
// into the clone, then load the newly-selected provider. No validation yet.
procedure TfrmAISettings.ProvidersSelectionChange(Sender: TObject; User: boolean);
begin
  if lbProviders.ItemIndex = FCurrentIndex then Exit;
  FlushControlsToProvider(FCurrentIndex);
  LoadProviderIntoControls(lbProviders.ItemIndex);
end;

// Append a fresh blank provider (OpenAI template, unique GUID) and select it.
procedure TfrmAISettings.btnAddProviderClick(Sender: TObject);
var p: TAIProvider; newIdx: integer;
begin
  if FSettings = nil then Exit;
  FlushControlsToProvider(FCurrentIndex);   // persist pending edits to the current one
  p := TAIProvider.Create;                  // blank template: apOpenAI, empty fields, fresh GUID
  try
    FSettings.AddProvider(p);               // takes ownership on success
  except
    p.Free;                                 // ownership not transferred if Add raised
    raise;
  end;
  if Trim(FSettings.ActiveProviderID) = '' then
    FSettings.ActiveProviderID := p.ID;     // adopt as active only when none was set
  newIdx := FSettings.Count - 1;
  lbProviders.Items.Add(p.Name);            // blank row
  lbProviders.ItemIndex := newIdx;
  LoadProviderIntoControls(newIdx);         // mirror the blank provider; sets FCurrentIndex
end;

// Remove the selected provider, reselect a neighbour, and move ActiveProviderID
// only when the deleted provider was the active one.
procedure TfrmAISettings.btnDeleteProviderClick(Sender: TObject);
var selIndex, newSel: integer; deletedID: string; deletedWasActive: boolean;
begin
  if FSettings = nil then Exit;
  selIndex := lbProviders.ItemIndex;
  if (selIndex < 0) or (selIndex >= FSettings.Count) then Exit;   // no selection = no-op

  deletedID := FSettings.Providers[selIndex].ID;
  deletedWasActive := (deletedID <> '') and (deletedID = FSettings.ActiveProviderID);

  // Detach the editor before freeing so no later flush writes into freed memory
  // (and so the deleted editor is never flushed into a survivor).
  FCurrentIndex := -1;
  FSettings.DeleteProvider(selIndex);
  lbProviders.Items.Delete(selIndex);

  // Keep the same slot if it still exists, else fall back to the previous row.
  if selIndex < FSettings.Count then newSel := selIndex
  else newSel := FSettings.Count - 1;       // -1 when nothing remains

  if deletedWasActive then
  begin
    if newSel >= 0 then
      FSettings.ActiveProviderID := FSettings.Providers[newSel].ID
    else
      FSettings.ActiveProviderID := '';      // no survivor: clear
  end;
  // Non-active delete: ActiveProviderID is left untouched.

  lbProviders.ItemIndex := newSel;
  if newSel >= 0 then
    LoadProviderIntoControls(newSel)
  else
    ClearEditor;
end;

// Append the trimmed new-model text to the current provider. Blank and exact
// (case-sensitive) duplicates are no-ops; the first model of an empty-default
// provider becomes the default. Writes straight into the current clone provider.
procedure TfrmAISettings.btnAddModelClick(Sender: TObject);
var modelName: string; p: TAIProvider; i: integer;
begin
  if FSettings = nil then Exit;
  if (FCurrentIndex < 0) or (FCurrentIndex >= FSettings.Count) then Exit;
  modelName := Trim(edtNewModel.Text);
  if modelName = '' then Exit;                  // blank: no-op
  for i := 0 to lbModels.Items.Count - 1 do    // exact, case-sensitive duplicate: no-op
    if lbModels.Items[i] = modelName then Exit;

  lbModels.Items.Add(modelName);
  cmbDefaultModel.Items.Add(modelName);
  edtNewModel.Text := '';

  p := FSettings.Providers[FCurrentIndex];
  p.Models.Assign(lbModels.Items);
  if Trim(p.DefaultModel) = '' then            // first/only model adopts as default
  begin
    p.DefaultModel := modelName;
    cmbDefaultModel.ItemIndex := ExactIndexOf(cmbDefaultModel.Items, modelName);
  end;
end;

// Remove the selected model from the current provider. lbModels and
// cmbDefaultModel are parallel lists, so the same index is dropped from both.
// When the removed model was the default, the new default is the model now at
// the freed slot, else the final surviving model, else empty. A non-default
// removal preserves the existing default exactly. Writes the surviving list
// straight into the current clone provider.
procedure TfrmAISettings.btnRemoveModelClick(Sender: TObject);
var removeIdx: integer; removed, curDefault, newDefault: string; p: TAIProvider;
begin
  if FSettings = nil then Exit;
  if (FCurrentIndex < 0) or (FCurrentIndex >= FSettings.Count) then Exit;
  removeIdx := lbModels.ItemIndex;
  if (removeIdx < 0) or (removeIdx >= lbModels.Items.Count) then Exit;   // no selection: no-op

  p := FSettings.Providers[FCurrentIndex];
  removed := lbModels.Items[removeIdx];
  curDefault := p.DefaultModel;

  lbModels.Items.Delete(removeIdx);
  cmbDefaultModel.Items.Delete(removeIdx);      // parallel: same index

  if removed = curDefault then                  // exact, case-sensitive
  begin
    // Prefer the model that slid into the freed slot, else the final survivor.
    if removeIdx < lbModels.Items.Count then newDefault := lbModels.Items[removeIdx]
    else if lbModels.Items.Count > 0 then newDefault := lbModels.Items[lbModels.Items.Count - 1]
    else newDefault := '';
    p.DefaultModel := newDefault;
  end
  else
    newDefault := curDefault;                   // preserved exactly

  cmbDefaultModel.ItemIndex := ExactIndexOf(cmbDefaultModel.Items, newDefault);
  if cmbDefaultModel.ItemIndex < 0 then
    cmbDefaultModel.Text := newDefault;         // '' clears; keeps combo consistent

  p.Models.Assign(lbModels.Items);
end;

procedure TfrmAISettings.ClearEditor;
begin
  edtName.Text := '';
  cmbProtocol.ItemIndex := -1;
  edtBaseURL.Text := '';
  edtAPIKey.Text := '';
  lbModels.Clear;
  edtNewModel.Text := '';
  cmbDefaultModel.Items.Clear;
  cmbDefaultModel.Text := '';
end;

procedure TfrmAISettings.LoadProviderIntoControls(Index: integer);
var p: TAIProvider;
begin
  FCurrentIndex := Index;
  edtNewModel.Text := '';
  if (Index < 0) or (Index >= FSettings.Count) then
  begin
    ClearEditor;
    Exit;
  end;
  p := FSettings.Providers[Index];
  edtName.Text := p.Name;
  cmbProtocol.ItemIndex := Ord(p.Protocol);   // items ordered as TAIProtocol
  edtBaseURL.Text := p.BaseURL;
  edtAPIKey.Text := p.APIKey;                  // masking is governed by cbShowKey
  lbModels.Items.Assign(p.Models);
  cmbDefaultModel.Items.Assign(p.Models);
  cmbDefaultModel.ItemIndex := ExactIndexOf(cmbDefaultModel.Items, p.DefaultModel);
  if cmbDefaultModel.ItemIndex < 0 then
    cmbDefaultModel.Text := p.DefaultModel;    // preserve a not-yet-listed default
end;

// Write the editor controls back into one cloned provider only. No validation.
procedure TfrmAISettings.FlushControlsToProvider(Index: integer);
var p: TAIProvider;
begin
  if (Index < 0) or (Index >= FSettings.Count) then Exit;
  p := FSettings.Providers[Index];
  p.Name := edtName.Text;
  if cmbProtocol.ItemIndex >= 0 then
    p.Protocol := TAIProtocol(cmbProtocol.ItemIndex);
  p.BaseURL := edtBaseURL.Text;
  p.APIKey := edtAPIKey.Text;
  // csDropDownList .Text can be stale/empty on Win64 after a programmatic
  // selection; read the listed item directly when the index is valid, and only
  // fall back to .Text to preserve a not-yet-listed default.
  if cmbDefaultModel.ItemIndex >= 0 then
    p.DefaultModel := cmbDefaultModel.Items[cmbDefaultModel.ItemIndex]
  else
    p.DefaultModel := cmbDefaultModel.Text;
  // Models are managed by the (not-yet-implemented) add/remove UI, so the working
  // list is authoritative here.
  // ponytail: model add/remove is Task 5B-out-of-scope; sync the list once wired.
  p.Models.Assign(lbModels.Items);
end;

end.
