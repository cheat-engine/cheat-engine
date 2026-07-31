unit frmAIChatUnit;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, LCLType;

type

  { TfrmAIChat }

  TfrmAIChat = class(TForm)
    lblProvider: TLabel;
    lblModel: TLabel;
    memTranscript: TMemo;
    lblPrompt: TLabel;
    memPrompt: TMemo;
    btnSend: TButton;
    btnClear: TButton;
    procedure btnSendClick(Sender: TObject);
    procedure btnClearClick(Sender: TObject);
    procedure memPromptKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
  public
    {$IFDEF AICHATFORM_TEST}
    TestSendClicks: Integer;
    TestClearClicks: Integer;
    {$ENDIF}
  end;

implementation

{$R *.lfm}

{ TfrmAIChat }

procedure TfrmAIChat.btnSendClick(Sender: TObject);
begin
  {$IFDEF AICHATFORM_TEST}
  Inc(TestSendClicks);
  {$ENDIF}
end;

procedure TfrmAIChat.btnClearClick(Sender: TObject);
begin
  {$IFDEF AICHATFORM_TEST}
  Inc(TestClearClicks);
  {$ENDIF}
  memTranscript.Clear;
end;

procedure TfrmAIChat.memPromptKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  if (Key = VK_RETURN) and (ssCtrl in Shift) then
  begin
    btnSend.Click;
    Key := 0;
  end;
end;

end.
