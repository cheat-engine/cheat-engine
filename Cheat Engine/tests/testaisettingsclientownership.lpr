program testaisettingsclientownership;

// Task 5F2a1: the settings form owns a private TAIClient for its lifetime.
// Built with -dAICLIENT_TEST so the read-only TestClient accessor is visible.
// Proves each form creates its own client (nonnil, distinct per form) and both
// forms free cleanly. No connection test / transport behaviour here (5F2a).

{$mode objfpc}{$H+}

uses
  Interfaces, // LCL widgetset
  SysUtils,
  Forms,
  AIClient,
  frmAISettingsUnit;

var
  Failures: integer = 0;

procedure Check(cond: Boolean; const msg: string);
begin
  if cond then
    WriteLn('  PASS: ', msg)
  else
  begin
    WriteLn('  FAIL: ', msg);
    Inc(Failures);
  end;
end;

var
  f1, f2: TfrmAISettings;
begin
  Application.Initialize;

  f1 := TfrmAISettings.Create(nil);
  f2 := TfrmAISettings.Create(nil);
  try
    Check(f1.TestClient <> nil, 'form 1 owns a client');
    Check(f2.TestClient <> nil, 'form 2 owns a client');
    Check(f1.TestClient <> f2.TestClient, 'each form owns a distinct client');
  finally
    f1.Free;   // must destroy cleanly (client freed with the form)
    f2.Free;
  end;

  WriteLn;
  if Failures = 0 then
    WriteLn('ALL PASSED')
  else
  begin
    WriteLn(Failures, ' FAILURE(S)');
    ExitCode := 1;
  end;
end.
