program testaisettingssave;

// Task 5E1a/5E1b: settings-form save transaction success and failure safety.

{$mode objfpc}{$H+}

uses
  Interfaces, // LCL widgetset
  Classes, SysUtils,
  Forms,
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

function ReadRaw(const FileName: string): rawbytestring;
var fs: TFileStream;
begin
  Result := '';
  fs := TFileStream.Create(FileName, fmOpenRead or fmShareDenyWrite);
  try
    SetLength(Result, fs.Size);
    if fs.Size > 0 then
      fs.ReadBuffer(Result[1], fs.Size);
  finally
    fs.Free;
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
  src, published, loaded: TAISettings;
  before, err, fn, badFn: string;
  f: TfrmAISettings;
  raw: rawbytestring;
begin
  Application.Initialize;

  fn := IncludeTrailingPathDelimiter(GetTempDir(False)) +
    'ce-ai-settings-save-' + IntToHex(PtrUInt(GetTickCount64), 16) + '.cfg';
  badFn := IncludeTrailingPathDelimiter(GetTempDir(False)) +
    'ce-ai-settings-save-missing-dir-' + IntToHex(PtrUInt(GetTickCount64), 16) +
    DirectorySeparator + 'settings.cfg';
  DeleteFile(fn);

  src := MakeSource;
  before := Snapshot(src);
  published := nil;
  loaded := nil;
  f := TfrmAISettings.Create(nil);
  try
    f.LoadSettings(src);

    published := TAISettings(Pointer(PtrUInt(1)));
    err := 'stale error';
    Check(not f.TrySaveToFile('', published, err), 'blank filename succeeded');
    Check(err <> '', 'blank filename returned blank error');
    Check(published = nil, 'blank filename returned PublishedSettings');

    f.edtBaseURL.Text := 'not-a-url';
    f.edtAPIKey.Text := 'do-not-leak-task5e1b-key';
    published := TAISettings(Pointer(PtrUInt(1)));
    err := 'stale error';
    Check(not f.TrySaveToFile(fn, published, err), 'invalid settings save succeeded');
    Check(err <> '', 'invalid settings returned blank error');
    Check(Pos('do-not-leak-task5e1b-key', err) = 0, 'invalid settings error leaked API key');
    Check(published = nil, 'invalid settings returned PublishedSettings');
    Check(not FileExists(fn), 'invalid settings wrote output file');
    Check(Snapshot(src) = before, 'invalid settings mutated caller source');

    f.edtName.Text := 'Published Provider';
    f.cmbProtocol.ItemIndex := Ord(apAnthropic);
    f.edtBaseURL.Text := 'https://api.anthropic.example/v1';
    f.edtAPIKey.Text := 'dummy-secret-key';
    f.lbModels.Items.Clear;
    f.lbModels.Items.Add('claude-dummy');
    f.cmbDefaultModel.Items.Assign(f.lbModels.Items);
    f.cmbDefaultModel.ItemIndex := 0;

    published := TAISettings(Pointer(PtrUInt(1)));
    err := 'stale error';
    Check(not f.TrySaveToFile(badFn, published, err), 'bad output path save succeeded');
    Check(err <> '', 'bad output path returned blank error');
    Check(Pos('dummy-secret-key', err) = 0, 'bad output path error leaked API key');
    Check(published = nil, 'bad output path returned PublishedSettings');

    Check(f.TrySaveToFile(fn, published, err), 'TrySaveToFile failed: ' + err);
    Check(err = '', 'success returned non-empty error');
    Check(published <> nil, 'success returned nil PublishedSettings');
    Check(published <> src, 'PublishedSettings aliases caller source');
    Check(published <> f.WorkingSettings, 'PublishedSettings aliases WorkingSettings');
    Check(published.Providers[0] <> src.Providers[0], 'published provider aliases caller source');
    Check(published.Providers[0] <> f.WorkingSettings.Providers[0], 'published provider aliases working provider');

    Check(f.WorkingSettings.Providers[0].Name = 'Published Provider', 'working name not flushed');
    Check(f.WorkingSettings.Providers[0].Protocol = apAnthropic, 'working protocol not flushed');
    Check(f.WorkingSettings.Providers[0].BaseURL = 'https://api.anthropic.example/v1', 'working URL not flushed');
    Check(f.WorkingSettings.Providers[0].APIKey = 'dummy-secret-key', 'working key not flushed');
    Check(f.WorkingSettings.Providers[0].Models.CommaText = 'claude-dummy', 'working models not flushed');
    Check(f.WorkingSettings.Providers[0].DefaultModel = 'claude-dummy', 'working default not flushed');

    Check(published.Providers[0].Name = 'Published Provider', 'published name wrong');
    Check(published.Providers[0].Protocol = apAnthropic, 'published protocol wrong');
    Check(published.Providers[0].BaseURL = 'https://api.anthropic.example/v1', 'published URL wrong');
    Check(published.Providers[0].APIKey = 'dummy-secret-key', 'published key wrong');
    Check(published.Providers[0].Models.CommaText = 'claude-dummy', 'published models wrong');
    Check(published.Providers[0].DefaultModel = 'claude-dummy', 'published default wrong');

    Check(AIConfigStore_Load(loaded, fn, err), 'round-trip load failed: ' + err);
    Check(Snapshot(loaded) = Snapshot(published), 'round-trip settings differ');

    raw := ReadRaw(fn);
    Check(Copy(raw, 1, Length(AICONFIG_MAGIC)) = AICONFIG_MAGIC, 'raw file missing magic');
    Check(Pos('dummy-secret-key', string(raw)) = 0, 'raw file contains plaintext API key');
    Check(Snapshot(src) = before, 'caller source mutated');
  finally
    loaded.Free;
    published.Free;
    f.Free;
    src.Free;
    if FileExists(fn) then DeleteFile(fn);
  end;

  WriteLn('ALL PASSED');
end.
