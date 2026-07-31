unit AISettingsDialog;

{$mode objfpc}{$H+}

// Task 5G2: modal AI settings dialog coordinator.
//
// Bridges the application-owned settings state (AIAppSettings) and the editor form
// (TfrmAISettings): seeds the form from a clone of the live app state, runs it
// modally, and — only on a successful Save (mrOk) — publishes the form's saved
// clone back into the app state. Cancel or any anomaly leaves app state untouched.
//
// The form's Save button already persisted to disk before mrOk, so this unit does
// no disk I/O of its own and never touches the raw owned app object.

interface

uses
  Classes, Forms, frmAISettingsUnit;

// Show the settings dialog for ConfigFileName. Returns True only when the user
// saved successfully AND the saved settings were published into the app state.
function ShowAISettingsDialog(AOwner: TComponent; const ConfigFileName: string): boolean;

{$IFDEF AICONFIG_TEST}
type
  // Test seam: replaces the modal loop so tests can drive the form deterministically
  // (e.g. edit controls + btnSave.Click) and return a chosen TModalResult. Assign nil
  // to restore the real ShowModal. Absent in production.
  TAISettingsDialogRunner = function(Form: TfrmAISettings): TModalResult;
var
  AISettingsDialogTestRunner: TAISettingsDialogRunner = nil;
// Count of coordinator-owned forms currently alive. Incremented only after a
// successful Create, decremented in the outer finally before Free. Tests assert it
// returns to baseline on every branch, proving no form leaks. Absent in production.
function AISettingsDialogTestLiveForms: integer;
{$ENDIF}

implementation

uses
  SysUtils, Controls, AIConfig, AIAppSettings;

{$IFDEF AICONFIG_TEST}
var
  GLiveForms: integer = 0;

function AISettingsDialogTestLiveForms: integer;
begin
  Result := GLiveForms;
end;
{$ENDIF}

function RunModal(Form: TfrmAISettings): TModalResult;
begin
  {$IFDEF AICONFIG_TEST}
  if Assigned(AISettingsDialogTestRunner) then
    Exit(AISettingsDialogTestRunner(Form));
  {$ENDIF}
  Result := Form.ShowModal;
end;

function ShowAISettingsDialog(AOwner: TComponent; const ConfigFileName: string): boolean;
var form: TfrmAISettings; seed, taken: TAISettings;
begin
  Result := False;
  form := nil;
  seed := nil;
  taken := nil;
  // Outer try/finally ALWAYS frees taken/seed/form on every branch (including the
  // Exit paths for cancel and mrOk-without-publication).
  try
    try
      form := TfrmAISettings.Create(AOwner);
      {$IFDEF AICONFIG_TEST}
      Inc(GLiveForms);   // only after a successful Create
      {$ENDIF}

      // Seed the form from a snapshot of the live app state; the form deep-clones it,
      // so we drop our copy immediately and never share the owned object.
      seed := AIAppSettingsClone;
      form.LoadSettings(seed);
      FreeAndNil(seed);
      form.SaveFileName := ConfigFileName;

      if RunModal(form) <> mrOk then
        Exit;   // cancelled / not saved: app state untouched (outer finally frees)

      // mrOk means the Save button already persisted and stashed a published clone.
      taken := form.TakeSavedSettings;
      if taken = nil then
        Exit;   // unexpected: nothing to publish, leave app state untouched

      AIAppSettingsPublish(taken);   // adopts + nils taken on success
      Result := True;
    except
      // Never propagate an unexpected failure; app state, only ever touched by a
      // successful Publish, stays consistent. Cleanup happens in the finally.
      Result := False;
    end;
  finally
    taken.Free;         // nil if published; frees any leftover otherwise
    seed.Free;          // nil on the normal path; frees if LoadSettings raised
    {$IFDEF AICONFIG_TEST}
    if form <> nil then Dec(GLiveForms);
    {$ENDIF}
    form.Free;
  end;
end;

end.
