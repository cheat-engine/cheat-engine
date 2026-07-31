program testaisettingsmodelremove;

// Task 5D2 test: Remove Model + default fallback on the current working provider.
// Proves btnRemoveModel.Click: with a valid current provider and a selected
// lbModels row it drops that row from lbModels and the same-index row from the
// parallel cmbDefaultModel, then writes the surviving list into the CURRENT
// WorkingSettings provider only. When the removed model was the current default
// the new default is the model now at the freed slot, else the final surviving
// model, else empty; a non-default removal preserves the existing default
// exactly and keeps the combo selection consistent. With no valid provider or no
// selected model the click is a safe no-op. Other providers and the caller's
// source object are never mutated, and the result survives a provider round-trip.
// Does not exercise Add, Save/persist, Test-connection (out of scope).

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

// Stable textual snapshot, used to prove the caller's source is never mutated.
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
  Result := TAIProvider.Create;
  Result.Name := AName;
  Result.Protocol := AProto;
  Result.BaseURL := AURL;
  Result.APIKey := AKey;
  for m in AModels do Result.Models.Add(m);
  Result.DefaultModel := ADefault;
end;

// Case-sensitive presence check (TStrings.IndexOf is case-insensitive).
function HasExact(items: TStrings; const s: string): boolean;
var i: integer;
begin
  Result := False;
  for i := 0 to items.Count - 1 do
    if items[i] = s then Exit(True);
end;

// The model currently selected in the default combo, or '' when none.
function ComboDefault(f: TfrmAISettings): string;
begin
  if f.cmbDefaultModel.ItemIndex >= 0 then
    Result := f.cmbDefaultModel.Items[f.cmbDefaultModel.ItemIndex]
  else
    Result := f.cmbDefaultModel.Text;
end;

var
  src: TAISettings;
  f: TfrmAISettings;
  before: string;
begin
  Application.Initialize;

  // ===== REAL EVENT WIRING: OnClick is bound in the LFM =====
  f := TfrmAISettings.Create(nil);
  try
    Check(Assigned(f.btnRemoveModel.OnClick), 'btnRemoveModel.OnClick not wired');
  finally
    f.Free;
  end;

  // ===== EXACT CASE-SENSITIVE DEFAULT IDENTITY =====
  src := TAISettings.Create;
  src.AddProvider(MakeProvider('A', 'https://a.example.com', 'ka', apOpenAI,
    ['foo', 'Foo', 'bar'], 'Foo'));
  src.AddProvider(MakeProvider('B', 'https://b.example.com', 'kb', apOpenAI,
    ['b1'], 'b1'));
  src.ActiveProviderID := src.Providers[0].ID;
  before := Snapshot(src);
  f := TfrmAISettings.Create(nil);
  try
    f.LoadSettings(src);
    Check(f.cmbDefaultModel.ItemIndex = 1, 'load did not select exact Foo row');
    Check(ComboDefault(f) = 'Foo', 'load did not expose exact Foo default');

    f.lbProviders.ItemIndex := 1;
    f.ProvidersSelectionChange(f.lbProviders, True);
    f.lbProviders.ItemIndex := 0;
    f.ProvidersSelectionChange(f.lbProviders, True);
    Check(f.WorkingSettings.Providers[0].DefaultModel = 'Foo',
      'provider round-trip did not preserve exact Foo default');
    Check(f.cmbDefaultModel.ItemIndex = 1, 'round-trip did not select exact Foo row');
    Check(ComboDefault(f) = 'Foo', 'round-trip did not expose exact Foo default');
    Check(Snapshot(src) = before, 'exact-default round-trip mutated the caller source');
  finally
    f.Free;
  end;
  src.Free;

  src := TAISettings.Create;
  src.AddProvider(MakeProvider('P', 'https://p.example.com', 'k', apOpenAI,
    ['foo', 'Foo', 'bar'], 'Foo'));
  src.ActiveProviderID := src.Providers[0].ID;
  f := TfrmAISettings.Create(nil);
  try
    f.LoadSettings(src);
    f.lbProviders.ItemIndex := 0;
    f.ProvidersSelectionChange(f.lbProviders, True);

    f.lbModels.ItemIndex := 2;         // remove bar (not the default)
    f.btnRemoveModel.Click;

    Check(f.WorkingSettings.Providers[0].Models.CommaText = 'foo,Foo',
      'case non-default remove surviving list wrong');
    Check(f.WorkingSettings.Providers[0].DefaultModel = 'Foo',
      'case non-default remove did not preserve exact Foo');
    Check(f.cmbDefaultModel.ItemIndex = 1,
      'case non-default remove did not keep exact Foo selected');
    Check(ComboDefault(f) = 'Foo',
      'case non-default remove exposed wrong default');
  finally
    f.Free;
  end;
  src.Free;

  src := TAISettings.Create;
  src.AddProvider(MakeProvider('P', 'https://p.example.com', 'k', apOpenAI,
    ['foo', 'Foo', 'bar'], 'Foo'));
  src.ActiveProviderID := src.Providers[0].ID;
  f := TfrmAISettings.Create(nil);
  try
    f.LoadSettings(src);
    f.lbProviders.ItemIndex := 0;
    f.ProvidersSelectionChange(f.lbProviders, True);

    f.lbModels.ItemIndex := 1;         // remove exact Foo; bar slides into its row
    f.btnRemoveModel.Click;

    Check(f.WorkingSettings.Providers[0].Models.CommaText = 'foo,bar',
      'case default remove surviving list wrong');
    Check(f.WorkingSettings.Providers[0].DefaultModel = 'bar',
      'case default remove did not fall back from exact Foo row');
    Check(ComboDefault(f) = 'bar',
      'case default remove did not expose fallback default');
  finally
    f.Free;
  end;
  src.Free;

  // ===== REMOVE NON-DEFAULT preserves the existing default exactly =====
  src := TAISettings.Create;
  src.AddProvider(MakeProvider('P', 'https://p.example.com', 'k', apOpenAI,
    ['m1', 'm2', 'm3'], 'm2'));
  src.ActiveProviderID := src.Providers[0].ID;
  before := Snapshot(src);
  f := TfrmAISettings.Create(nil);
  try
    f.LoadSettings(src);
    f.lbProviders.ItemIndex := 0;
    f.ProvidersSelectionChange(f.lbProviders, True);

    f.lbModels.ItemIndex := 0;         // remove m1 (not the default)
    f.btnRemoveModel.Click;

    Check(f.lbModels.Items.Count = 2, 'non-default remove did not drop a row');
    Check(not HasExact(f.lbModels.Items, 'm1'), 'removed model still in lbModels');
    Check(not HasExact(f.cmbDefaultModel.Items, 'm1'), 'removed model still in cmbDefaultModel');
    Check(f.WorkingSettings.Providers[0].DefaultModel = 'm2', 'existing default not preserved');
    Check(ComboDefault(f) = 'm2', 'combo selection not consistent with preserved default');
    Check(f.WorkingSettings.Providers[0].Models.CommaText = 'm2,m3',
      'surviving list not assigned to working provider');
    Check(Snapshot(src) = before, 'remove mutated the caller source');
  finally
    f.Free;
  end;
  src.Free;

  // ===== REMOVE DEFAULT (middle): new default is the model now at the freed slot =====
  src := TAISettings.Create;
  src.AddProvider(MakeProvider('P', 'https://p.example.com', 'k', apOpenAI,
    ['m1', 'm2', 'm3'], 'm2'));
  src.ActiveProviderID := src.Providers[0].ID;
  f := TfrmAISettings.Create(nil);
  try
    f.LoadSettings(src);
    f.lbProviders.ItemIndex := 0;
    f.ProvidersSelectionChange(f.lbProviders, True);

    f.lbModels.ItemIndex := 1;         // remove m2 (the default), m3 slides into slot 1
    f.btnRemoveModel.Click;

    Check(f.WorkingSettings.Providers[0].Models.CommaText = 'm1,m3', 'wrong surviving list');
    Check(f.WorkingSettings.Providers[0].DefaultModel = 'm3',
      'removed-default did not choose the model now at the same index');
    Check(ComboDefault(f) = 'm3', 'combo selection not moved to the new default');
  finally
    f.Free;
  end;
  src.Free;

  // ===== REMOVE DEFAULT (last): new default is the previous final surviving model =====
  src := TAISettings.Create;
  src.AddProvider(MakeProvider('P', 'https://p.example.com', 'k', apOpenAI,
    ['m1', 'm2', 'm3'], 'm3'));
  src.ActiveProviderID := src.Providers[0].ID;
  f := TfrmAISettings.Create(nil);
  try
    f.LoadSettings(src);
    f.lbProviders.ItemIndex := 0;
    f.ProvidersSelectionChange(f.lbProviders, True);

    f.lbModels.ItemIndex := 2;         // remove m3 (default, last), no model at freed slot
    f.btnRemoveModel.Click;

    Check(f.WorkingSettings.Providers[0].Models.CommaText = 'm1,m2', 'wrong surviving list');
    Check(f.WorkingSettings.Providers[0].DefaultModel = 'm2',
      'removed-last-default did not fall back to the final surviving model');
    Check(ComboDefault(f) = 'm2', 'combo selection not on the fallback default');
  finally
    f.Free;
  end;
  src.Free;

  // ===== REMOVE SOLE model: default and both lists clear =====
  src := TAISettings.Create;
  src.AddProvider(MakeProvider('P', 'https://p.example.com', 'k', apOpenAI,
    ['only'], 'only'));
  src.ActiveProviderID := src.Providers[0].ID;
  f := TfrmAISettings.Create(nil);
  try
    f.LoadSettings(src);
    f.lbProviders.ItemIndex := 0;
    f.ProvidersSelectionChange(f.lbProviders, True);

    f.lbModels.ItemIndex := 0;         // remove the only model
    f.btnRemoveModel.Click;

    Check(f.lbModels.Items.Count = 0, 'lbModels not emptied');
    Check(f.cmbDefaultModel.Items.Count = 0, 'cmbDefaultModel not emptied');
    Check(ComboDefault(f) = '', 'combo default not cleared');
    Check(f.WorkingSettings.Providers[0].Models.Count = 0, 'working provider models not emptied');
    Check(f.WorkingSettings.Providers[0].DefaultModel = '', 'working provider default not cleared');
  finally
    f.Free;
  end;
  src.Free;

  // ===== NO SELECTION and NO PROVIDER: safe no-ops =====
  src := TAISettings.Create;
  src.AddProvider(MakeProvider('P', 'https://p.example.com', 'k', apOpenAI,
    ['m1', 'm2'], 'm1'));
  src.ActiveProviderID := src.Providers[0].ID;
  before := Snapshot(src);
  f := TfrmAISettings.Create(nil);
  try
    f.LoadSettings(src);
    f.lbProviders.ItemIndex := 0;
    f.ProvidersSelectionChange(f.lbProviders, True);

    f.lbModels.ItemIndex := -1;        // nothing selected
    f.btnRemoveModel.Click;
    Check(f.lbModels.Items.Count = 2, 'remove with no selection was not a no-op');
    Check(f.WorkingSettings.Providers[0].Models.Count = 2, 'no-op remove mutated the provider');
    Check(f.WorkingSettings.Providers[0].DefaultModel = 'm1', 'no-op remove changed the default');
    Check(Snapshot(src) = before, 'no-op remove mutated the caller source');
  finally
    f.Free;
  end;
  src.Free;

  f := TfrmAISettings.Create(nil);
  try
    f.LoadSettings(nil);               // empty clone, no providers
    f.btnRemoveModel.Click;            // must not crash / must not create state
    Check(f.lbModels.Items.Count = 0, 'remove with no provider was not a no-op');
    Check(f.WorkingSettings.Count = 0, 'remove with no provider created state');
  finally
    f.Free;
  end;

  // ===== PROVIDER ISOLATION + SOURCE UNCHANGED + ROUND-TRIP RETENTION =====
  src := TAISettings.Create;
  src.AddProvider(MakeProvider('A', 'https://a.example.com', 'ka', apOpenAI, ['a1', 'a2'], 'a1'));
  src.AddProvider(MakeProvider('B', 'https://b.example.com', 'kb', apOpenAI, ['b1', 'b2'], 'b1'));
  src.ActiveProviderID := src.Providers[0].ID;
  before := Snapshot(src);
  f := TfrmAISettings.Create(nil);
  try
    f.LoadSettings(src);
    f.lbProviders.ItemIndex := 0;      // provider A
    f.ProvidersSelectionChange(f.lbProviders, True);

    f.lbModels.ItemIndex := 0;         // remove a1 (A's default)
    f.btnRemoveModel.Click;
    Check(f.WorkingSettings.Providers[0].Models.CommaText = 'a2', 'A surviving list wrong');
    Check(f.WorkingSettings.Providers[0].DefaultModel = 'a2', 'A default fallback wrong');
    // B is untouched by an operation scoped to A.
    Check(f.WorkingSettings.Providers[1].Models.CommaText = 'b1,b2', 'remove leaked into provider B');
    Check(f.WorkingSettings.Providers[1].DefaultModel = 'b1', 'remove changed provider B default');
    Check(Snapshot(src) = before, 'remove mutated the caller source');

    // Switch away to B and back to A: A's result must survive the round-trip.
    f.lbProviders.ItemIndex := 1;
    f.ProvidersSelectionChange(f.lbProviders, True);
    f.lbProviders.ItemIndex := 0;
    f.ProvidersSelectionChange(f.lbProviders, True);
    Check(f.lbModels.Items.CommaText = 'a2', 'A model list not retained across switch');
    Check(ComboDefault(f) = 'a2', 'A default not retained across switch');
    Check(f.WorkingSettings.Providers[0].DefaultModel = 'a2', 'A provider default not retained');
    Check(Snapshot(src) = before, 'round-trip mutated the caller source');
  finally
    f.Free;
  end;
  src.Free;

  WriteLn('ALL PASSED');
end.
