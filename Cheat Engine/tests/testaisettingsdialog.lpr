program testaisettingsdialog;

{$mode objfpc}{$H+}

// Task 5G2: modal AI settings dialog coordinator.
// Windows + DPAPI store (-dAICONFIG_TEST). Drives ShowAISettingsDialog through the
// test-only runner seam (no real modal loop): cancel, save-success, mrOk-without-save,
// and save-failure. Asserts the app-state publish contract and disk secrecy.

uses
  Interfaces, // LCL widgetset
  SysUtils, Classes,
  Forms, Controls,
  AIConfig, AIConfigStore, AIAppSettings,
  frmAISettingsUnit, AISettingsDialog;

var
  Failures: integer = 0;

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

function MakeSettings(const AName, AKey: string): TAISettings;
var p: TAIProvider;
begin
  Result := TAISettings.Create;
  p := TAIProvider.Create;
  p.Name := AName;
  p.Protocol := apOpenAI;
  p.BaseURL := 'https://api.openai.com/v1';
  p.APIKey := AKey;
  p.Models.Add('gpt-4o');
  p.DefaultModel := 'gpt-4o';
  p.TimeoutMS := 30000;
  Result.AddProvider(p);
  Result.ActiveProviderID := p.ID;
end;

function TempName(const suffix: string): string;
begin
  Result := IncludeTrailingPathDelimiter(GetTempDir) + 'ce-ai-dlg-' +
            IntToStr(GetProcessID) + '-' + suffix + '.config';
end;

// Seed the app state with a known provider (via publish) so each test has a
// well-defined "prior" snapshot to compare against.
function SeedAppState(const AName, AKey: string): string;
var s: TAISettings; err: string; c: TAISettings;
begin
  AIAppSettingsFinalize;
  AIAppSettingsInitialize(TempName('seed-nofile'), err);   // empty base
  s := MakeSettings(AName, AKey);
  AIAppSettingsPublish(s);
  c := AIAppSettingsClone; Result := Snapshot(c); c.Free;
end;

// --- Runner seams (module globals; TAISettingsDialogRunner is a function pointer) ---

// 1) Cancel: mutate controls, then decline.
function RunnerCancel(Form: TfrmAISettings): TModalResult;
begin
  Form.edtName.Text := 'Should Not Persist';
  Form.edtAPIKey.Text := 'sk-should-not-persist';
  Result := mrCancel;
end;

// 2) Success: edit valid controls, click the real Save button, return its result.
function RunnerSaveSuccess(Form: TfrmAISettings): TModalResult;
begin
  Form.edtName.Text := 'Dialog Saved';
  Form.cmbProtocol.ItemIndex := Ord(apAnthropic);
  Form.edtBaseURL.Text := 'https://api.anthropic.example/v1';
  Form.edtAPIKey.Text := 'sk-dialog-saved-key';
  Form.lbModels.Items.Clear;
  Form.lbModels.Items.Add('claude-dlg');
  Form.cmbDefaultModel.Items.Assign(Form.lbModels.Items);
  Form.cmbDefaultModel.ItemIndex := 0;
  Form.ModalResult := mrNone;
  Form.btnSave.Click;             // real save + publish-to-form
  Result := Form.ModalResult;     // mrOk on success
end;

// 3) mrOk with no Save (nothing published inside the form).
function RunnerOkNoSave(Form: TfrmAISettings): TModalResult;
begin
  Result := mrOk;
end;

// 4) Save failure: invalidate a control, click Save (stays mrNone), return actual.
function RunnerSaveFailure(Form: TfrmAISettings): TModalResult;
begin
  Form.edtBaseURL.Text := 'not-a-valid-url';
  Form.edtAPIKey.Text := 'sk-must-not-leak';
  Form.ModalResult := mrCancel;
  Form.btnSave.Click;             // fails validation -> ModalResult mrNone
  Result := Form.ModalResult;
end;

procedure TestCancel;
var prior, err: string; c: TAISettings; ok: boolean; baseForms: integer;
begin
  writeln('TestCancel');
  prior := SeedAppState('Prior', 'sk-prior');
  baseForms := AISettingsDialogTestLiveForms;
  AISettingsDialogTestRunner := @RunnerCancel;
  try
    ok := ShowAISettingsDialog(nil, TempName('cancel'));
  finally
    AISettingsDialogTestRunner := nil;
  end;
  Check(not ok, 'cancel returns False');
  Check(AISettingsDialogTestLiveForms = baseForms, 'cancel freed the coordinator form');
  c := AIAppSettingsClone;
  try
    Check(Snapshot(c) = prior, 'app state unchanged after cancel');
  finally c.Free; end;
  Check(not FileExists(TempName('cancel')), 'no file published on cancel');
  AIAppSettingsFinalize;
end;

procedure TestSaveSuccess;
var prior, err: string; c, loaded, c2: TAISettings; ok: boolean; fn: string; baseForms: integer;
begin
  writeln('TestSaveSuccess');
  fn := TempName('success');
  if FileExists(fn) then SysUtils.DeleteFile(fn);
  prior := SeedAppState('Prior', 'sk-prior');
  baseForms := AISettingsDialogTestLiveForms;
  AISettingsDialogTestRunner := @RunnerSaveSuccess;
  try
    ok := ShowAISettingsDialog(nil, fn);
  finally
    AISettingsDialogTestRunner := nil;
  end;
  Check(ok, 'save success returns True');
  Check(AISettingsDialogTestLiveForms = baseForms, 'success freed the coordinator form');

  // Encrypted file exists and loads with the edited data.
  loaded := nil;
  Check(AIConfigStore_Load(loaded, fn, err), 'encrypted file loads ('+err+')');
  try
    Check(loaded.Providers[0].Name = 'Dialog Saved', 'file has edited name');
    Check(loaded.Providers[0].APIKey = 'sk-dialog-saved-key', 'file has edited key');
  finally loaded.Free; end;

  // App state now matches the saved data (and clone is deep/non-aliasing).
  c := AIAppSettingsClone;
  c2 := AIAppSettingsClone;
  try
    Check(c.Providers[0].Name = 'Dialog Saved', 'app state updated to saved data');
    Check(c.Providers[0].APIKey = 'sk-dialog-saved-key', 'app state has saved key');
    Check(Snapshot(c) <> prior, 'app state changed from prior');
    Check(c <> c2, 'clones are distinct objects');
    Check(c.Providers[0] <> c2.Providers[0], 'clones do not share providers');
    c.Providers[0].APIKey := 'sk-TAMPER';
    c2.Free; c2 := AIAppSettingsClone;
    Check(c2.Providers[0].APIKey = 'sk-dialog-saved-key', 'owned state not aliased by a clone');
  finally c.Free; c2.Free; end;

  AIAppSettingsFinalize;
  if FileExists(fn) then SysUtils.DeleteFile(fn);
end;

procedure TestOkNoSave;
var prior: string; c: TAISettings; ok: boolean; baseForms: integer;
begin
  writeln('TestOkNoSave');
  prior := SeedAppState('Prior', 'sk-prior');
  baseForms := AISettingsDialogTestLiveForms;
  AISettingsDialogTestRunner := @RunnerOkNoSave;
  try
    ok := ShowAISettingsDialog(nil, TempName('okno'));
  finally
    AISettingsDialogTestRunner := nil;
  end;
  Check(not ok, 'mrOk without Save returns False');
  Check(AISettingsDialogTestLiveForms = baseForms, 'mrOk-without-save freed the coordinator form');
  c := AIAppSettingsClone;
  try
    Check(Snapshot(c) = prior, 'app state unchanged when nothing was saved');
  finally c.Free; end;
  AIAppSettingsFinalize;
end;

procedure TestSaveFailure;
var prior, err: string; c: TAISettings; ok: boolean; fn: string; baseForms: integer;
begin
  writeln('TestSaveFailure');
  fn := TempName('fail');
  if FileExists(fn) then SysUtils.DeleteFile(fn);
  prior := SeedAppState('Prior', 'sk-prior');
  baseForms := AISettingsDialogTestLiveForms;
  AISettingsDialogTestRunner := @RunnerSaveFailure;
  try
    ok := ShowAISettingsDialog(nil, fn);
  finally
    AISettingsDialogTestRunner := nil;
  end;
  Check(not ok, 'save failure returns False');
  Check(AISettingsDialogTestLiveForms = baseForms, 'save-failure freed the coordinator form');
  c := AIAppSettingsClone;
  try
    Check(Snapshot(c) = prior, 'app state unchanged after save failure');
  finally c.Free; end;
  Check(not FileExists(fn), 'no partial/plaintext file published on save failure');
  AIAppSettingsFinalize;
end;

begin
  Application.Initialize;
  writeln('=== AISettingsDialog tests (Task 5G2) ===');
  TestCancel;
  TestSaveSuccess;
  TestOkNoSave;
  TestSaveFailure;

  writeln;
  if Failures = 0 then
    writeln('ALL PASSED')
  else
  begin
    writeln(Failures, ' FAILURE(S)');
    ExitCode := 1;
  end;
end.
