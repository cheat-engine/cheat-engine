program testaisettingsprovidercrud;

// Task 5C smoke test: provider Add/Delete on the settings-form working clone.
// Proves Add creates a blank-template provider with a fresh unique GUID, appends
// and selects it, and manages ActiveProviderID (adopt when empty, else preserve);
// Delete removes+frees the selected provider, reselects a valid neighbour, moves
// ActiveProviderID only when the active one was deleted (next, else previous, else
// empty), and never flushes the deleted editor into a surviving provider. The
// caller's source object is never mutated (all edits hit the form's clone).
// Does not exercise model add/remove, Save/persist, or Test-connection (out of scope).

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

// Stable, order-independent textual snapshot, used to prove the caller's source
// is never mutated by the form's working clone.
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

// Fresh two-provider source; active = the second provider.
function MakeTwoProviderSource: TAISettings;
begin
  Result := TAISettings.Create;
  Result.AddProvider(MakeProvider('Local OpenAI', 'http://localhost:1234', 'key-one',
    apOpenAI, ['gpt-a', 'gpt-b'], 'gpt-b'));
  Result.AddProvider(MakeProvider('Claude', 'https://api.anthropic.com', 'key-two',
    apAnthropic, ['sonnet', 'opus'], 'opus'));
  Result.ActiveProviderID := Result.Providers[1].ID;
end;

var
  src: TAISettings;
  f: TfrmAISettings;
  before, idOld0, idOld1, idOld2, activeBefore, newID: string;
begin
  Application.Initialize;

  // ===== ADD: preserve active, blank template, fresh GUID, select new, source-safe =====
  src := MakeTwoProviderSource;
  before := Snapshot(src);
  activeBefore := src.ActiveProviderID;
  f := TfrmAISettings.Create(nil);
  try
    f.LoadSettings(src);
    idOld0 := f.WorkingSettings.Providers[0].ID;
    idOld1 := f.WorkingSettings.Providers[1].ID;

    f.btnAddProvider.Click;

    // Count grew; list row added; new provider is last and selected.
    Check(f.WorkingSettings.Count = 3, 'Add did not grow the working clone');
    Check(f.lbProviders.Items.Count = 3, 'Add did not add a list row');
    Check(f.lbProviders.ItemIndex = 2, 'Add did not select the new provider');

    newID := f.WorkingSettings.Providers[2].ID;
    // Blank template + OpenAI protocol; no sample provider/key/model/default.
    Check(f.WorkingSettings.Providers[2].Name = '', 'new provider name not blank');
    Check(f.WorkingSettings.Providers[2].BaseURL = '', 'new provider baseurl not blank');
    Check(f.WorkingSettings.Providers[2].APIKey = '', 'new provider apikey not blank');
    Check(f.WorkingSettings.Providers[2].DefaultModel = '', 'new provider default not blank');
    Check(f.WorkingSettings.Providers[2].Models.Count = 0, 'new provider models not empty');
    Check(f.WorkingSettings.Providers[2].Protocol = apOpenAI, 'new provider protocol not OpenAI');

    // Fresh, unique GUID.
    Check(Trim(newID) <> '', 'new provider has no GUID');
    Check((newID <> idOld0) and (newID <> idOld1), 'new provider GUID not unique');

    // Editor mirrors the blank new provider.
    Check(f.edtName.Text = '', 'editor not cleared to new blank provider');
    Check(f.cmbProtocol.ItemIndex = Ord(apOpenAI), 'editor protocol not OpenAI for new provider');

    // Active preserved (was non-empty).
    Check(f.WorkingSettings.ActiveProviderID = activeBefore, 'Add wrongly changed a non-empty active id');

    // Caller source untouched.
    Check(Snapshot(src) = before, 'Add mutated the caller source');
  finally
    f.Free;
  end;
  src.Free;

  // ===== ADD when active is empty: adopt the new provider as active =====
  f := TfrmAISettings.Create(nil);
  try
    f.LoadSettings(nil);   // empty owned clone, ActiveProviderID = ''
    Check(f.WorkingSettings.ActiveProviderID = '', 'precondition: empty clone active not blank');
    f.btnAddProvider.Click;
    Check(f.WorkingSettings.Count = 1, 'Add-into-empty did not create the first provider');
    Check(f.WorkingSettings.ActiveProviderID = f.WorkingSettings.Providers[0].ID,
      'Add did not adopt the new provider as active when active was empty');
  finally
    f.Free;
  end;

  // ===== DELETE non-active: preserves active, frees selected, source-safe =====
  src := MakeTwoProviderSource;
  before := Snapshot(src);
  f := TfrmAISettings.Create(nil);
  try
    f.LoadSettings(src);
    activeBefore := f.WorkingSettings.ActiveProviderID;   // = provider 1
    f.lbProviders.ItemIndex := 0;                         // select non-active provider 0
    f.ProvidersSelectionChange(f.lbProviders, True);

    f.btnDeleteProvider.Click;
    Check(f.WorkingSettings.Count = 1, 'Delete did not remove the provider');
    Check(f.lbProviders.Items.Count = 1, 'Delete did not remove the list row');
    Check(f.WorkingSettings.ActiveProviderID = activeBefore,
      'Delete of a non-active provider changed the active id');
    Check(f.WorkingSettings.Providers[0].Name = 'Claude', 'wrong provider survived delete');
    Check(f.edtName.Text = 'Claude', 'editor not reloaded to surviving provider');
    Check(Snapshot(src) = before, 'Delete mutated the caller source');
  finally
    f.Free;
  end;
  src.Free;

  // ===== DELETE active (last row): active falls back to the previous provider =====
  src := MakeTwoProviderSource;
  f := TfrmAISettings.Create(nil);
  try
    f.LoadSettings(src);
    idOld0 := f.WorkingSettings.Providers[0].ID;
    f.lbProviders.ItemIndex := 1;                         // active provider (last)
    f.ProvidersSelectionChange(f.lbProviders, True);

    f.btnDeleteProvider.Click;
    Check(f.WorkingSettings.Count = 1, 'Delete-active did not remove the provider');
    Check(f.lbProviders.ItemIndex = 0, 'Delete of last row did not reselect the previous row');
    Check(f.WorkingSettings.ActiveProviderID = idOld0,
      'Delete of active last row did not fall back to the previous provider');
    Check(f.edtName.Text = 'Local OpenAI', 'editor not reloaded to previous provider');
  finally
    f.Free;
  end;
  src.Free;

  // ===== DELETE active (first of three): active moves to the NEXT provider =====
  src := TAISettings.Create;
  src.AddProvider(MakeProvider('A', 'https://a.example.com', 'ka', apOpenAI, ['m1'], 'm1'));
  src.AddProvider(MakeProvider('B', 'https://b.example.com', 'kb', apOpenAI, ['m2'], 'm2'));
  src.AddProvider(MakeProvider('C', 'https://c.example.com', 'kc', apOpenAI, ['m3'], 'm3'));
  src.ActiveProviderID := src.Providers[0].ID;            // active = first
  f := TfrmAISettings.Create(nil);
  try
    f.LoadSettings(src);
    idOld1 := f.WorkingSettings.Providers[1].ID;          // the "next" provider (B)
    f.lbProviders.ItemIndex := 0;                         // active provider (first)
    f.ProvidersSelectionChange(f.lbProviders, True);

    f.btnDeleteProvider.Click;
    Check(f.WorkingSettings.Count = 2, 'Delete-active-first did not remove a provider');
    Check(f.lbProviders.ItemIndex = 0, 'Delete-first did not reselect the next row');
    Check(f.WorkingSettings.ActiveProviderID = idOld1,
      'Delete of active first row did not move active to the next provider');
    Check(f.edtName.Text = 'B', 'editor not reloaded to the next provider');
  finally
    f.Free;
  end;
  src.Free;

  // ===== DELETE the last remaining provider: active cleared, editor cleared =====
  src := TAISettings.Create;
  src.AddProvider(MakeProvider('Solo', 'https://solo.example.com', 'ks', apOpenAI, ['m'], 'm'));
  src.ActiveProviderID := src.Providers[0].ID;
  f := TfrmAISettings.Create(nil);
  try
    f.LoadSettings(src);
    f.lbProviders.ItemIndex := 0;
    f.ProvidersSelectionChange(f.lbProviders, True);

    f.btnDeleteProvider.Click;
    Check(f.WorkingSettings.Count = 0, 'Delete of sole provider left it behind');
    Check(f.lbProviders.Items.Count = 0, 'Delete of sole provider left a list row');
    Check(f.lbProviders.ItemIndex = -1, 'Delete of sole provider left a selection');
    Check(f.WorkingSettings.ActiveProviderID = '', 'Delete of active sole provider did not clear active');
    Check(f.edtName.Text = '', 'Delete of sole provider did not clear the editor');
  finally
    f.Free;
  end;
  src.Free;

  // ===== Invalid delete (no selection): no-op =====
  src := MakeTwoProviderSource;
  before := Snapshot(src);
  f := TfrmAISettings.Create(nil);
  try
    f.LoadSettings(src);
    activeBefore := f.WorkingSettings.ActiveProviderID;
    f.lbProviders.ItemIndex := -1;                        // no selection
    f.btnDeleteProvider.Click;        // must be a safe no-op
    Check(f.WorkingSettings.Count = 2, 'Delete with no selection removed a provider');
    Check(f.WorkingSettings.ActiveProviderID = activeBefore, 'no-op delete changed active');
    Check(Snapshot(src) = before, 'no-op delete mutated the caller source');
  finally
    f.Free;
  end;
  src.Free;

  WriteLn('ALL PASSED');
end.
