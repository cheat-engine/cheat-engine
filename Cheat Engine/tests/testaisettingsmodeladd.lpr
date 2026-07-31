program testaisettingsmodeladd;

// Task 5D1 test: Add Model on the current working provider.
// Proves btnAddModel.Click: trims the new-model text; blank is a no-op; an exact
// case-sensitive duplicate is a no-op ('Foo' and 'foo' are distinct); a valid
// model is appended to lbModels and cmbDefaultModel, the edit is cleared, and the
// model list is written straight into the CURRENT WorkingSettings provider only.
// When the current default is empty the new model is adopted (and selected) as
// default; a non-empty default is preserved. With no valid provider selected the
// click is a safe no-op. The caller's source object is never mutated.
// Does not exercise Remove, Save/persist, Test-connection (out of scope).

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

var
  src: TAISettings;
  f: TfrmAISettings;
  before: string;
begin
  Application.Initialize;

  // ===== TRIM ADD onto a provider with an existing (non-empty) default =====
  src := TAISettings.Create;
  src.AddProvider(MakeProvider('P', 'https://p.example.com', 'k', apOpenAI,
    ['gpt-a', 'gpt-b'], 'gpt-b'));
  src.ActiveProviderID := src.Providers[0].ID;
  before := Snapshot(src);
  f := TfrmAISettings.Create(nil);
  try
    f.LoadSettings(src);
    f.lbProviders.ItemIndex := 0;
    f.ProvidersSelectionChange(f.lbProviders, True);

    f.edtNewModel.Text := '  gpt-c  ';
    f.btnAddModel.Click;

    Check(f.lbModels.Items.Count = 3, 'trim add did not append to lbModels');
    Check(HasExact(f.lbModels.Items, 'gpt-c'), 'trimmed model not in lbModels');
    Check(HasExact(f.cmbDefaultModel.Items, 'gpt-c'), 'trimmed model not in cmbDefaultModel');
    Check(f.edtNewModel.Text = '', 'edit not cleared after add');
    // Written straight into the current working provider.
    Check(HasExact(f.WorkingSettings.Providers[0].Models, 'gpt-c'),
      'model not assigned to current working provider');
    // Non-empty default preserved.
    Check(f.WorkingSettings.Providers[0].DefaultModel = 'gpt-b',
      'add wrongly changed a non-empty default');
    // Caller source untouched.
    Check(Snapshot(src) = before, 'add mutated the caller source');
  finally
    f.Free;
  end;
  src.Free;

  // ===== BLANK no-op and EXACT DUPLICATE no-op =====
  src := TAISettings.Create;
  src.AddProvider(MakeProvider('P', 'https://p.example.com', 'k', apOpenAI,
    ['m1'], 'm1'));
  src.ActiveProviderID := src.Providers[0].ID;
  f := TfrmAISettings.Create(nil);
  try
    f.LoadSettings(src);
    f.lbProviders.ItemIndex := 0;
    f.ProvidersSelectionChange(f.lbProviders, True);

    f.edtNewModel.Text := '   ';
    f.btnAddModel.Click;
    Check(f.lbModels.Items.Count = 1, 'blank add was not a no-op');

    f.edtNewModel.Text := 'm1';        // exact duplicate
    f.btnAddModel.Click;
    Check(f.lbModels.Items.Count = 1, 'exact duplicate add was not a no-op');
    Check(f.WorkingSettings.Providers[0].Models.Count = 1,
      'duplicate leaked into working provider');
  finally
    f.Free;
  end;
  src.Free;

  // ===== CASE-DIFFERENT model accepted (Foo and foo are distinct) =====
  src := TAISettings.Create;
  src.AddProvider(MakeProvider('P', 'https://p.example.com', 'k', apOpenAI,
    ['Foo'], 'Foo'));
  src.ActiveProviderID := src.Providers[0].ID;
  f := TfrmAISettings.Create(nil);
  try
    f.LoadSettings(src);
    f.lbProviders.ItemIndex := 0;
    f.ProvidersSelectionChange(f.lbProviders, True);

    f.edtNewModel.Text := 'foo';
    f.btnAddModel.Click;
    Check(f.lbModels.Items.Count = 2, 'case-different model not accepted');
    Check(HasExact(f.lbModels.Items, 'Foo') and HasExact(f.lbModels.Items, 'foo'),
      'both cases not present in lbModels');
    Check(HasExact(f.WorkingSettings.Providers[0].Models, 'foo'),
      'case-different model not assigned to provider');
  finally
    f.Free;
  end;
  src.Free;

  // ===== FIRST model becomes default (empty default adopts + selects) =====
  src := TAISettings.Create;
  src.AddProvider(MakeProvider('Empty', 'https://e.example.com', 'k', apOpenAI,
    [], ''));
  src.ActiveProviderID := src.Providers[0].ID;
  f := TfrmAISettings.Create(nil);
  try
    f.LoadSettings(src);
    f.lbProviders.ItemIndex := 0;
    f.ProvidersSelectionChange(f.lbProviders, True);
    Check(f.WorkingSettings.Providers[0].DefaultModel = '', 'precondition: default not empty');

    f.edtNewModel.Text := 'first';
    f.btnAddModel.Click;
    Check(f.WorkingSettings.Providers[0].DefaultModel = 'first',
      'first model did not become the default');
    Check((f.cmbDefaultModel.ItemIndex >= 0) and
          (f.cmbDefaultModel.Items[f.cmbDefaultModel.ItemIndex] = 'first'),
      'first model not selected in cmbDefaultModel');
  finally
    f.Free;
  end;
  src.Free;

  // ===== SELECTED PROVIDER ONLY: model lands on the current provider, not others =====
  src := TAISettings.Create;
  src.AddProvider(MakeProvider('A', 'https://a.example.com', 'ka', apOpenAI, ['a1'], 'a1'));
  src.AddProvider(MakeProvider('B', 'https://b.example.com', 'kb', apOpenAI, ['b1'], 'b1'));
  src.ActiveProviderID := src.Providers[0].ID;
  before := Snapshot(src);
  f := TfrmAISettings.Create(nil);
  try
    f.LoadSettings(src);
    f.lbProviders.ItemIndex := 0;      // select provider A
    f.ProvidersSelectionChange(f.lbProviders, True);

    f.edtNewModel.Text := 'a2';
    f.btnAddModel.Click;
    Check(HasExact(f.WorkingSettings.Providers[0].Models, 'a2'), 'model not added to selected provider');
    Check(not HasExact(f.WorkingSettings.Providers[1].Models, 'a2'), 'model leaked into another provider');
    Check(Snapshot(src) = before, 'add mutated the caller source');
  finally
    f.Free;
  end;
  src.Free;

  // ===== DRAFT MODEL TEXT NEVER CROSSES A PROVIDER SWITCH =====
  // A typed-but-unadded draft is scratch state; switching providers (or adding)
  // must not carry it into the newly-selected provider or commit it anywhere.
  src := TAISettings.Create;
  src.AddProvider(MakeProvider('A', 'https://a.example.com', 'ka', apOpenAI, ['a1'], 'a1'));
  src.AddProvider(MakeProvider('B', 'https://b.example.com', 'kb', apOpenAI, ['b1'], 'b1'));
  src.ActiveProviderID := src.Providers[0].ID;
  before := Snapshot(src);
  f := TfrmAISettings.Create(nil);
  try
    f.LoadSettings(src);
    f.lbProviders.ItemIndex := 0;          // provider A
    f.ProvidersSelectionChange(f.lbProviders, True);

    // Type a draft under A but do NOT add it.
    f.edtNewModel.Text := 'draftX';

    // Switch to B via the selection handler: the draft must not follow.
    f.lbProviders.ItemIndex := 1;
    f.ProvidersSelectionChange(f.lbProviders, True);
    Check(f.edtNewModel.Text = '', 'draft model text leaked across provider switch');

    // Clicking Add without typing (empty edit) must not add anything to B.
    f.btnAddModel.Click;
    Check(f.lbModels.Items.Count = 1, 'empty add on B was not a no-op');
    Check(f.WorkingSettings.Providers[1].Models.Count = 1, 'empty add mutated B''s models');
    Check(not HasExact(f.WorkingSettings.Providers[1].Models, 'draftX'),
      'A''s draft leaked into B''s models');

    // A successful add commits only the model; a fresh draft then dropped by a
    // switch-away/back must never resurface or reach the provider.
    f.edtNewModel.Text := 'b2';
    f.btnAddModel.Click;                    // commit b2 to B
    Check(HasExact(f.WorkingSettings.Providers[1].Models, 'b2'), 'b2 not committed to B');
    f.edtNewModel.Text := 'leftover';       // uncommitted draft
    f.lbProviders.ItemIndex := 0;           // away to A
    f.ProvidersSelectionChange(f.lbProviders, True);
    Check(f.edtNewModel.Text = '', 'draft leaked when switching to A');
    f.lbProviders.ItemIndex := 1;           // back to B
    f.ProvidersSelectionChange(f.lbProviders, True);
    Check(f.edtNewModel.Text = '', 'draft resurfaced when returning to B');
    Check(f.lbModels.Items.Count = 2, 'B model list wrong after round-trip'); // b1,b2 only
    Check(HasExact(f.WorkingSettings.Providers[1].Models, 'b2'), 'committed b2 lost on round-trip');
    Check(not HasExact(f.WorkingSettings.Providers[1].Models, 'leftover'),
      'uncommitted draft leaked into B on round-trip');
    Check(Snapshot(src) = before, 'draft/switch test mutated the caller source');
  finally
    f.Free;
  end;
  src.Free;

  // ===== NO valid provider selected: safe no-op =====
  f := TfrmAISettings.Create(nil);
  try
    f.LoadSettings(nil);               // empty clone, no providers
    f.edtNewModel.Text := 'x';
    f.btnAddModel.Click;               // must not crash / must not add
    Check(f.lbModels.Items.Count = 0, 'add with no provider was not a no-op');
    Check(f.WorkingSettings.Count = 0, 'add with no provider created state');
  finally
    f.Free;
  end;

  WriteLn('ALL PASSED');
end.
