unit frmAISettingsUnit;

{$mode objfpc}{$H+}

// AI provider settings form — UI shell only (Task 5A).
// No data binding, no clone/save/cancel logic, no CRUD, no connection test.
// Only the API-key masking toggle and Cancel-closes behaviour are wired.

interface

uses
  Classes, SysUtils, Forms, Controls, StdCtrls, ExtCtrls;

type

  { TfrmAISettings }

  TfrmAISettings = class(TForm)
    lblProviders: TLabel;
    lbProviders: TListBox;
    btnAddProvider: TButton;
    btnDeleteProvider: TButton;
    pnlEditor: TPanel;
    lblName: TLabel;
    edtName: TEdit;
    lblProtocol: TLabel;
    cmbProtocol: TComboBox;
    lblBaseURL: TLabel;
    edtBaseURL: TEdit;
    lblAPIKey: TLabel;
    edtAPIKey: TEdit;
    cbShowKey: TCheckBox;
    lblModels: TLabel;
    lbModels: TListBox;
    btnAddModel: TButton;
    btnRemoveModel: TButton;
    lblDefaultModel: TLabel;
    cmbDefaultModel: TComboBox;
    btnTestConnection: TButton;
    btnCancel: TButton;
    btnSave: TButton;
    procedure cbShowKeyChange(Sender: TObject);
    procedure btnCancelClick(Sender: TObject);
  private
    { private declarations }
  public
    { public declarations }
  end;

implementation

{$R *.lfm}

{ TfrmAISettings }

procedure TfrmAISettings.cbShowKeyChange(Sender: TObject);
begin
  // Toggle masking only; does not touch the key value.
  if cbShowKey.Checked then
    edtAPIKey.PasswordChar := #0
  else
    edtAPIKey.PasswordChar := '*';
end;

procedure TfrmAISettings.btnCancelClick(Sender: TObject);
begin
  // Works for both modal (with Cancel=True/ESC) and modeless use.
  Close;
end;

end.
