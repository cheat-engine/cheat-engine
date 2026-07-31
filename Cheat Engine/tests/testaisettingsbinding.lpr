program testaisettingsbinding;

// Task 5B smoke test: settings-form working clone + provider-selection binding.
// Proves LoadSettings clones the caller's TAISettings, selects the active provider,
// mirrors its fields into the editor controls, writes edits back into the clone on
// selection switch, leaves the caller's object untouched, and is nil/empty-safe.
// Does not exercise CRUD / Save / Test-connection (out of scope for 5B).

{$mode objfpc}{$H+}

uses
  Interfaces, // LCL widgetset
  Classes, SysUtils,
  Forms, StdCtrls, Controls,
  AIConfig,
  frmAISettingsUnit;

procedure Check(cond: Boolean; const msg: string);
begin
  if not cond then
  begin
    WriteLn('FAIL: ', msg);
    Halt(1);
  end;
end;

// Stable, order-independent textual snapshot of a settings object, used to prove
// the caller's source is not mutated by the form's working clone.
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

function MakeProvider(const AName, AURL, AKey: string; AProto: TAIProtocol;
  const AModels: array of string; const ADefault: string): TAIProvider;
var m: string;
begin
  Result := TAIProvider.Create;   // fresh GUID assigned by Create
  Result.Name := AName;
  Result.Protocol := AProto;
  Result.BaseURL := AURL;
  Result.APIKey := AKey;
  for m in AModels do Result.Models.Add(m);
  Result.DefaultModel := ADefault;
end;

var
  src, src2: TAISettings;
  p1, p2: TAIProvider;
  before, before2, selfSnap: string;
  oldWorking: TAISettings;
  f: TfrmAISettings;
  fEmpty: TfrmAISettings;
begin
  Application.Initialize;

  // Two providers, distinct GUIDs/keys/models; active = the second.
  src := TAISettings.Create;
  p1 := src.AddProvider(MakeProvider('Local OpenAI', 'http://localhost:1234', 'key-one',
    apOpenAI, ['gpt-a', 'gpt-b'], 'gpt-b'));
  p2 := src.AddProvider(MakeProvider('Claude', 'https://api.anthropic.com', 'key-two',
    apAnthropic, ['sonnet', 'opus'], 'opus'));
  src.ActiveProviderID := p2.ID;
  before := Snapshot(src);

  f := TfrmAISettings.Create(nil);
  try
    f.LoadSettings(src);

    // Working clone is a distinct object with distinct providers.
    Check(f.WorkingSettings <> nil, 'WorkingSettings nil after LoadSettings');
    Check(f.WorkingSettings <> src, 'WorkingSettings is the caller object, not a clone');
    Check(f.WorkingSettings.Count = 2, 'clone provider count wrong');
    Check(f.WorkingSettings.Providers[1] <> p2, 'clone shares provider objects with caller');

    // Provider list populated; active (second) provider selected.
    Check(f.lbProviders.Items.Count = 2, 'provider list not populated');
    Check(f.lbProviders.ItemIndex = 1, 'active provider not selected');

    // Editor controls mirror the active (second) provider.
    Check(f.edtName.Text = 'Claude', 'edtName not bound to active provider');
    Check(f.cmbProtocol.ItemIndex = Ord(apAnthropic), 'protocol not bound');
    Check(f.edtBaseURL.Text = 'https://api.anthropic.com', 'baseurl not bound');
    Check(f.edtAPIKey.Text = 'key-two', 'apikey not bound');
    Check(f.lbModels.Items.CommaText = 'sonnet,opus', 'models not bound');
    Check(f.cmbDefaultModel.Text = 'opus', 'default model not bound');

    // API key masked by default.
    Check(f.edtAPIKey.PasswordChar = '*', 'API key not masked by default');

    // Edit the active provider's controls, then switch away and back. The switch
    // must flush control values into the working clone's current provider only.
    f.edtName.Text := 'Claude v2';
    f.edtBaseURL.Text := 'https://api.anthropic.com/v9';
    f.edtAPIKey.Text := 'key-two-edited';
    f.cmbDefaultModel.ItemIndex := f.cmbDefaultModel.Items.IndexOf('sonnet');

    // Switch to provider 0 (programmatic ItemIndex does not raise OnSelectionChange,
    // so drive the handler explicitly, mirroring the 5A test's event-call style).
    f.lbProviders.ItemIndex := 0;
    f.ProvidersSelectionChange(f.lbProviders, True);

    // Provider 0's data is now shown (proves load-on-switch).
    Check(f.edtName.Text = 'Local OpenAI', 'switch did not load provider 0');
    Check(f.edtAPIKey.Text = 'key-one', 'switch did not load provider 0 key');
    Check(f.cmbProtocol.ItemIndex = Ord(apOpenAI), 'switch did not load provider 0 protocol');

    // Edits to provider 1 were flushed into the working clone.
    Check(f.WorkingSettings.Providers[1].Name = 'Claude v2', 'edit not written back to clone (name)');
    Check(f.WorkingSettings.Providers[1].BaseURL = 'https://api.anthropic.com/v9', 'edit not written back (url)');
    Check(f.WorkingSettings.Providers[1].APIKey = 'key-two-edited', 'edit not written back (key)');
    Check(f.WorkingSettings.Providers[1].DefaultModel = 'sonnet', 'edit not written back (default model)');
    // Provider 0 in the clone is untouched by the provider-1 edits.
    Check(f.WorkingSettings.Providers[0].Name = 'Local OpenAI', 'provider 0 wrongly mutated');

    // Switch back to provider 1: its edited values re-load.
    f.lbProviders.ItemIndex := 1;
    f.ProvidersSelectionChange(f.lbProviders, True);
    Check(f.edtName.Text = 'Claude v2', 'switch back did not show edited name');
    Check(f.edtAPIKey.Text = 'key-two-edited', 'switch back did not show edited key');

    // The caller's source object is byte-equivalent and unmodified throughout.
    Check(Snapshot(src) = before, 'caller source was mutated by the form');

    // --- Reload from a SECOND external source on the same form. ---
    // The working clone must be replaced wholesale, and BOTH external sources
    // must survive untouched (the form owns neither).
    src2 := TAISettings.Create;
    src2.AddProvider(MakeProvider('Groq', 'https://api.groq.com', 'key-g',
      apOpenAI, ['llama', 'mixtral'], 'mixtral'));
    src2.ActiveProviderID := src2.Providers[0].ID;
    before2 := Snapshot(src2);

    f.LoadSettings(src2);
    Check(f.WorkingSettings <> nil, 'WorkingSettings nil after reload');
    Check(f.WorkingSettings <> src2, 'reload bound to caller object, not a clone');
    Check(f.WorkingSettings.Count = 1, 'reload clone provider count wrong');
    Check(f.WorkingSettings.Providers[0].Name = 'Groq', 'reload did not rebind editor source');
    Check(f.edtName.Text = 'Groq', 'reload did not repopulate editor');
    Check(Snapshot(src) = before, 'first external source mutated by reload');
    Check(Snapshot(src2) = before2, 'second external source mutated by reload');

    // --- Self-source alias: LoadSettings(WorkingSettings). ---
    // The form's own clone is passed back in. It must NOT be freed before it is
    // cloned; the result is a distinct new object with equivalent data.
    selfSnap := Snapshot(f.WorkingSettings);
    oldWorking := f.WorkingSettings;
    f.LoadSettings(f.WorkingSettings);
    Check(f.WorkingSettings <> nil, 'self-source reload yielded nil working clone');
    Check(f.WorkingSettings <> oldWorking, 'self-source reload did not clone into a new object');
    Check(Snapshot(f.WorkingSettings) = selfSnap, 'self-source reload lost/altered working data');
  finally
    f.Free;   // must destroy cleanly after the self-source reload
  end;

  src2.Free;

  // nil source -> empty owned clone, no crash, no selection, empty editor.
  fEmpty := TfrmAISettings.Create(nil);
  try
    fEmpty.LoadSettings(nil);
    Check(fEmpty.WorkingSettings <> nil, 'nil source did not yield an owned settings object');
    Check(fEmpty.WorkingSettings.Count = 0, 'nil source clone not empty');
    Check(fEmpty.lbProviders.Items.Count = 0, 'nil source populated provider list');
    Check(fEmpty.lbProviders.ItemIndex = -1, 'nil source left a selection');
    Check(fEmpty.edtName.Text = '', 'nil source did not clear editor');
  finally
    fEmpty.Free;
  end;

  src.Free;

  WriteLn('ALL PASSED');
end.
