program testaisettingssavebutton;

// Task 5E2: Save button publishes successful TrySaveToFile output.

{$mode objfpc}{$H+}

uses
  Interfaces, // LCL widgetset
  Classes, SysUtils,
  Forms, Controls,
  AIConfig, AIConfigStore,
  frmAISettingsUnit;

procedure Check(cond: Boolean; const msg: string);
begin
  if not cond then
  begin
    WriteLn('FAIL: ', msg);
    Halt(1);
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

function MakeSource: TAISettings;
var p: TAIProvider;
begin
  Result := TAISettings.Create;
  p := TAIProvider.Create;
  p.Name := 'Source Provider';
  p.Protocol := apOpenAI;
  p.BaseURL := 'https://api.example.test/v1';
  p.APIKey := 'original-dummy-key';
  p.Models.Add('source-model');
  p.DefaultModel := 'source-model';
  Result.AddProvider(p);
  Result.ActiveProviderID := p.ID;
end;

var
  src, saved, savedAgain, loaded, savedB: TAISettings;
  before, err, fn, lfm: string;
  f, fDestroyOwnsResult, fCase: TfrmAISettings;
begin
  Application.Initialize;

  lfm := ExtractFilePath(ParamStr(0)) + '..' + DirectorySeparator +
    'frmAISettingsUnit.lfm';
  if not FileExists(lfm) then
    lfm := ExtractFilePath(ParamStr(0)) + '..' + DirectorySeparator + '..' +
      DirectorySeparator + 'frmAISettingsUnit.lfm';
  Check(FileExists(lfm), 'frmAISettingsUnit.lfm not found');
  with TStringList.Create do
  try
    LoadFromFile(lfm);
    Check(Pos('OnClick = btnSaveClick', Text) > 0, 'btnSave lacks real LFM OnClick');
  finally
    Free;
  end;

  fn := IncludeTrailingPathDelimiter(GetTempDir(False)) +
    'ce-ai-settings-savebutton-' + IntToHex(PtrUInt(GetTickCount64), 16) + '.cfg';
  DeleteFile(fn);

  src := MakeSource;
  before := Snapshot(src);
  saved := nil;
  savedAgain := nil;
  savedB := nil;
  loaded := nil;
  f := TfrmAISettings.Create(nil);
  try
    Check(f.SaveFileName = AIConfigStore_DefaultFileName, 'default SaveFileName wrong');
    f.SaveFileName := fn;
    f.LoadSettings(src);

    f.edtBaseURL.Text := 'not-a-url';
    f.edtAPIKey.Text := 'do-not-leak-task5e2-key';
    f.ModalResult := mrCancel;
    f.btnSave.Click;
    Check(f.ModalResult = mrNone, 'failed click closed form');
    Check(f.LastSaveError <> '', 'failed click left blank LastSaveError');
    Check(Pos('do-not-leak-task5e2-key', f.LastSaveError) = 0, 'LastSaveError leaked API key');
    Check(f.TakeSavedSettings = nil, 'failed click published settings');
    Check(not FileExists(fn), 'failed click wrote output file');

    f.edtName.Text := 'Published By Button';
    f.cmbProtocol.ItemIndex := Ord(apAnthropic);
    f.edtBaseURL.Text := 'https://api.anthropic.example/v1';
    f.edtAPIKey.Text := 'dummy-secret-key';
    f.lbModels.Items.Clear;
    f.lbModels.Items.Add('claude-dummy');
    f.cmbDefaultModel.Items.Assign(f.lbModels.Items);
    f.cmbDefaultModel.ItemIndex := 0;

    f.ModalResult := mrNone;
    f.btnSave.Click;
    Check(f.ModalResult = mrOk, 'successful click did not set mrOk');
    Check(f.LastSaveError = '', 'successful click left LastSaveError');
    Check(AIConfigStore_Load(loaded, fn, err), 'encrypted file load failed: ' + err);

    saved := f.TakeSavedSettings;
    savedAgain := f.TakeSavedSettings;
    Check(saved <> nil, 'TakeSavedSettings returned nil after success');
    Check(savedAgain = nil, 'TakeSavedSettings returned object twice');
    Check(saved <> src, 'saved settings aliases caller source');
    Check(saved <> f.WorkingSettings, 'saved settings aliases working settings');
    Check(saved.Providers[0] <> src.Providers[0], 'saved provider aliases caller source');
    Check(saved.Providers[0].Name = 'Published By Button', 'saved name wrong');
    Check(saved.Providers[0].Protocol = apAnthropic, 'saved protocol wrong');
    Check(saved.Providers[0].BaseURL = 'https://api.anthropic.example/v1', 'saved URL wrong');
    Check(saved.Providers[0].APIKey = 'dummy-secret-key', 'saved key wrong');
    Check(saved.Providers[0].Models.CommaText = 'claude-dummy', 'saved models wrong');
    Check(saved.Providers[0].DefaultModel = 'claude-dummy', 'saved default wrong');
    Check(Snapshot(loaded) = Snapshot(saved), 'loaded settings differ from published clone');
    Check(Snapshot(src) = before, 'caller source mutated');
  finally
    loaded.Free;
    saved.Free;
    savedAgain.Free;
    f.Free;
    if FileExists(fn) then DeleteFile(fn);
  end;

  // Case 1: an unclaimed successful publish must NOT survive a later failed click.
  fCase := TfrmAISettings.Create(nil);
  try
    fn := IncludeTrailingPathDelimiter(GetTempDir(False)) +
      'ce-ai-settings-savebutton-stale1-' + IntToHex(PtrUInt(GetTickCount64), 16) + '.cfg';
    DeleteFile(fn);
    fCase.SaveFileName := fn;
    fCase.LoadSettings(src);

    fCase.ModalResult := mrNone;
    fCase.btnSave.Click;                       // success, but do NOT take the result
    Check(fCase.ModalResult = mrOk, 'case1 first click did not succeed');
    Check(fCase.LastSaveError = '', 'case1 success left LastSaveError');

    fCase.edtBaseURL.Text := 'not-a-url';      // invalidate -> next click must fail
    fCase.ModalResult := mrCancel;
    fCase.btnSave.Click;
    Check(fCase.ModalResult = mrNone, 'case1 failed click closed form');
    Check(fCase.LastSaveError <> '', 'case1 failed click left blank LastSaveError');
    Check(Pos(fCase.edtAPIKey.Text, fCase.LastSaveError) = 0, 'case1 LastSaveError leaked API key');
    Check(fCase.TakeSavedSettings = nil, 'case1 stale published settings survived failed click');
  finally
    fCase.Free;
    if FileExists(fn) then DeleteFile(fn);
  end;

  // Case 2: an unclaimed success A is freed/replaced by success B; take yields only B.
  fCase := TfrmAISettings.Create(nil);
  try
    fn := IncludeTrailingPathDelimiter(GetTempDir(False)) +
      'ce-ai-settings-savebutton-stale2-' + IntToHex(PtrUInt(GetTickCount64), 16) + '.cfg';
    DeleteFile(fn);
    fCase.SaveFileName := fn;
    fCase.LoadSettings(src);

    fCase.edtName.Text := 'Publish A';
    fCase.btnSave.Click;                        // success A, unclaimed
    Check(fCase.ModalResult = mrOk, 'case2 success A did not set mrOk');

    fCase.edtName.Text := 'Publish B';
    fCase.btnSave.Click;                        // success B replaces A
    Check(fCase.ModalResult = mrOk, 'case2 success B did not set mrOk');

    savedB := fCase.TakeSavedSettings;
    Check(savedB <> nil, 'case2 TakeSavedSettings returned nil');
    Check(savedB.Providers[0].Name = 'Publish B', 'case2 take returned stale A, not B');
    Check(fCase.TakeSavedSettings = nil, 'case2 second take returned object twice');
  finally
    savedB.Free;
    fCase.Free;
    if FileExists(fn) then DeleteFile(fn);
  end;

  fDestroyOwnsResult := TfrmAISettings.Create(nil);
  try
    fn := IncludeTrailingPathDelimiter(GetTempDir(False)) +
      'ce-ai-settings-savebutton-destroy-' + IntToHex(PtrUInt(GetTickCount64), 16) + '.cfg';
    DeleteFile(fn);
    fDestroyOwnsResult.SaveFileName := fn;
    fDestroyOwnsResult.LoadSettings(src);
    fDestroyOwnsResult.btnSave.Click;
    Check(fDestroyOwnsResult.ModalResult = mrOk, 'second success did not set mrOk');
  finally
    fDestroyOwnsResult.Free;
    if FileExists(fn) then DeleteFile(fn);
    src.Free;
  end;

  WriteLn('ALL PASSED');
end.
