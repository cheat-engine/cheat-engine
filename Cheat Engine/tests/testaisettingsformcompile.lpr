program testaisettingsformcompile;

// Compile/smoke test for the Task 5A AI settings form shell.
// Creates TfrmAISettings directly (no auto-create), checks controls,
// captions, protocol items, API-key masking toggle, and min-size resize.
// Does not show the form or enter the Run loop.

{$mode objfpc}{$H+}

uses
  Interfaces, // LCL widgetset
  Forms, StdCtrls, Controls,
  frmAISettingsUnit;

var
  f: TfrmAISettings;

procedure Check(cond: Boolean; const msg: string);
begin
  if not cond then
  begin
    WriteLn('FAIL: ', msg);
    Halt(1);
  end;
end;

begin
  Application.Initialize;

  f := TfrmAISettings.Create(nil);
  try
    // Required controls exist (loaded from the .lfm).
    Check(f.lbProviders <> nil, 'lbProviders missing');
    Check(f.btnAddProvider <> nil, 'btnAddProvider missing');
    Check(f.btnDeleteProvider <> nil, 'btnDeleteProvider missing');
    Check(f.pnlEditor <> nil, 'pnlEditor missing');
    Check(f.edtName <> nil, 'edtName missing');
    Check(f.cmbProtocol <> nil, 'cmbProtocol missing');
    Check(f.edtBaseURL <> nil, 'edtBaseURL missing');
    Check(f.edtAPIKey <> nil, 'edtAPIKey missing');
    Check(f.cbShowKey <> nil, 'cbShowKey missing');
    Check(f.lbModels <> nil, 'lbModels missing');
    Check(f.btnAddModel <> nil, 'btnAddModel missing');
    Check(f.btnRemoveModel <> nil, 'btnRemoveModel missing');
    Check(f.lblNewModel <> nil, 'lblNewModel missing');
    Check(f.edtNewModel <> nil, 'edtNewModel missing');
    Check(f.lblNewModel.FocusControl = f.edtNewModel, 'lblNewModel focus control wrong');
    Check(f.cmbDefaultModel <> nil, 'cmbDefaultModel missing');
    Check(f.btnTestConnection <> nil, 'btnTestConnection missing');
    Check(f.btnCancel <> nil, 'btnCancel missing');
    Check(f.btnSave <> nil, 'btnSave missing');

    // Captions present.
    Check(f.Caption = 'AI Settings', 'form caption wrong');
    Check(f.btnSave.Caption = 'Save', 'btnSave caption wrong');
    Check(f.btnCancel.Caption = 'Cancel', 'btnCancel caption wrong');
    Check(f.btnTestConnection.Caption = 'Test connection', 'btnTestConnection caption wrong');

    // Protocol items present.
    Check(f.cmbProtocol.Items.IndexOf('OpenAI-compatible') >= 0, 'protocol OpenAI-compatible missing');
    Check(f.cmbProtocol.Items.IndexOf('Anthropic') >= 0, 'protocol Anthropic missing');

    // API key masked by default.
    Check(f.edtAPIKey.PasswordChar = '*', 'API key not masked by default');

    // Toggle show -> unmasked.
    f.cbShowKey.Checked := True;
    f.cbShowKeyChange(f.cbShowKey);
    Check(f.edtAPIKey.PasswordChar = #0, 'API key not revealed when Show checked');

    // Toggle off -> remasked.
    f.cbShowKey.Checked := False;
    f.cbShowKeyChange(f.cbShowKey);
    Check(f.edtAPIKey.PasswordChar = '*', 'API key not remasked when Show unchecked');

    // Realize the layout off-screen so LCL actually reflows the anchored
    // children. HandleNeeded alone does not lay out anchors on Win32 — the
    // form must be shown. Park it off-screen and keep it out of the taskbar
    // so nothing flashes; we never enter the Run loop.
    f.ShowInTaskBar := stNever;
    f.Position := poDesigned;
    f.Left := -4000;
    f.Top := -4000;
    f.Show;
    Application.ProcessMessages;

    // Resize to the declared minimum and let the widgetset reflow.
    f.Width := f.Constraints.MinWidth;
    f.Height := f.Constraints.MinHeight;
    Application.ProcessMessages;
    Check(f.Width = f.Constraints.MinWidth, 'min width not applied');
    Check(f.Height = f.Constraints.MinHeight, 'min height not applied');

    // Report live geometry so RED values are visible.
    WriteLn('form.ClientHeight       = ', f.ClientHeight);
    WriteLn('pnlEditor.Height        = ', f.pnlEditor.Height);
    WriteLn('pnlEditor.Top+Height    = ', f.pnlEditor.Top + f.pnlEditor.Height);
    WriteLn('lbModels.Height         = ', f.lbModels.Height);

    // The editor panel must fit inside the form's client area (no clipping).
    Check(f.pnlEditor.Top + f.pnlEditor.Height <= f.ClientHeight,
      'pnlEditor overflows form client area at min height');
    // At the declared minimum, the models list must stay usable (>= 4 rows).
    Check(f.lbModels.Height >= 80, 'lbModels collapses below 80px at min height');
    // Lower editor controls must remain inside the panel (no overlap/clipping).
    Check(f.btnSave.Top + f.btnSave.Height <= f.pnlEditor.ClientHeight,
      'btnSave overflows editor panel at min height');
    Check(f.lbModels.Top + f.lbModels.Height <= f.btnAddModel.Top,
      'lbModels overlaps buttons at min height');
    Check(f.btnRemoveModel.Left + f.btnRemoveModel.Width <= f.lblNewModel.Left,
      'btnRemoveModel overlaps lblNewModel at min width');
    Check(f.lblNewModel.Left + f.lblNewModel.Width <= f.edtNewModel.Left,
      'lblNewModel overlaps edtNewModel at min width');
    Check(f.edtNewModel.Left + f.edtNewModel.Width <= f.pnlEditor.ClientWidth,
      'edtNewModel overflows editor panel at min width');
  finally
    f.Free;
  end;

  WriteLn('ALL PASSED');
end.
