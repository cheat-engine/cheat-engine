program testaichatformshell;

{ TEST-ONLY tracer for TfrmAIChat shell (frmAIChatUnit).
  Verifies the streamed TfrmAIChat shell.
  ponytail: hand-rolled assert harness, no fpcunit. add framework when suite grows. }

{$mode objfpc}{$H+}

uses
  Interfaces, Forms, Controls, StdCtrls, Classes, LCLType,
  frmAIChatUnit;

var
  Failures: Integer = 0;

procedure Check(const Msg: string; Cond: Boolean);
begin
  if Cond then
    WriteLn('  ok  - ', Msg)
  else
  begin
    WriteLn('  FAIL- ', Msg);
    Inc(Failures);
  end;
end;

procedure CheckOverlapFree(f: TfrmAIChat; const Tag: string);
begin
  // vertical stacking: transcript -> prompt label -> prompt -> buttons
  Check(Tag + ': memTranscript above lblPrompt',
    f.memTranscript.Top + f.memTranscript.Height <= f.lblPrompt.Top);
  Check(Tag + ': lblPrompt above memPrompt',
    f.lblPrompt.Top + f.lblPrompt.Height <= f.memPrompt.Top);
  Check(Tag + ': memPrompt above btnSend',
    f.memPrompt.Top + f.memPrompt.Height <= f.btnSend.Top);
  Check(Tag + ': memPrompt above btnClear',
    f.memPrompt.Top + f.memPrompt.Height <= f.btnClear.Top);
  // containment within client area
  Check(Tag + ': memTranscript within client',
    (f.memTranscript.Left >= 0) and
    (f.memTranscript.Left + f.memTranscript.Width <= f.ClientWidth) and
    (f.memTranscript.Top >= 0));
  Check(Tag + ': memPrompt within client',
    (f.memPrompt.Left >= 0) and
    (f.memPrompt.Left + f.memPrompt.Width <= f.ClientWidth));
  Check(Tag + ': btnSend within client',
    (f.btnSend.Top + f.btnSend.Height <= f.ClientHeight) and
    (f.btnSend.Left + f.btnSend.Width <= f.ClientWidth));
  Check(Tag + ': btnClear within client',
    (f.btnClear.Top + f.btnClear.Height <= f.ClientHeight) and
    (f.btnClear.Left + f.btnClear.Width <= f.ClientWidth));
  // widths track right edge (transcript & prompt share right margin)
  Check(Tag + ': transcript/prompt widths track right edge',
    f.memTranscript.Left + f.memTranscript.Width =
    f.memPrompt.Left + f.memPrompt.Width);
  // minimum heights
  Check(Tag + ': memPrompt height >= 80', f.memPrompt.Height >= 80);
  Check(Tag + ': memTranscript height >= 120', f.memTranscript.Height >= 120);
end;

var
  frm: TfrmAIChat;
  K: Word;
  BeforeSend: Integer;
  BeforeClear: Integer;

begin
  Application.Initialize;

  frm := TfrmAIChat.Create(nil);
  try
    // --- streamed controls are non-nil ---
    Check('lblProvider non-nil', frm.lblProvider <> nil);
    Check('lblModel non-nil', frm.lblModel <> nil);
    Check('memTranscript non-nil', frm.memTranscript <> nil);
    Check('lblPrompt non-nil', frm.lblPrompt <> nil);
    Check('memPrompt non-nil', frm.memPrompt <> nil);
    Check('btnSend non-nil', frm.btnSend <> nil);
    Check('btnClear non-nil', frm.btnClear <> nil);

    // --- static properties ---
    Check('caption is "AI Chat"', frm.Caption = 'AI Chat');
    Check('transcript ReadOnly', frm.memTranscript.ReadOnly);
    Check('transcript TabStop false', not frm.memTranscript.TabStop);
    Check('lblPrompt.FocusControl = memPrompt',
      frm.lblPrompt.FocusControl = frm.memPrompt);
    Check('memPrompt WantReturns true', frm.memPrompt.WantReturns);
    Check('btnSend caption "Send"', frm.btnSend.Caption = 'Send');
    Check('btnSend Default false', not frm.btnSend.Default);
    Check('btnClear caption "Clear"', frm.btnClear.Caption = 'Clear');

    // --- logical tab order ---
    Check('memPrompt TabOrder = 0', frm.memPrompt.TabOrder = 0);
    Check('btnSend TabOrder = 1', frm.btnSend.TabOrder = 1);
    Check('btnClear TabOrder = 2', frm.btnClear.TabOrder = 2);

    // --- real button clicks bump counters ---
    BeforeSend := frm.TestSendClicks;
    frm.btnSend.Click;
    Check('btnSend.Click increments TestSendClicks',
      frm.TestSendClicks = BeforeSend + 1);

    BeforeClear := frm.TestClearClicks;
    frm.memTranscript.Text := 'to clear';
    frm.btnClear.Click;
    Check('btnClear.Click increments TestClearClicks',
      frm.TestClearClicks = BeforeClear + 1);
    Check('btnClear.Click empties transcript', frm.memTranscript.Text = '');

    // --- Ctrl+Enter sends and swallows the key ---
    BeforeSend := frm.TestSendClicks;
    K := VK_RETURN;
    frm.memPromptKeyDown(frm.memPrompt, K, [ssCtrl]);
    Check('Ctrl+Enter swallows key (Key=0)', K = 0);
    Check('Ctrl+Enter increments Send counter',
      frm.TestSendClicks = BeforeSend + 1);

    // --- plain Enter inserts newline (no send, key preserved) ---
    BeforeSend := frm.TestSendClicks;
    K := VK_RETURN;
    frm.memPromptKeyDown(frm.memPrompt, K, []);
    Check('plain Enter does not send', frm.TestSendClicks = BeforeSend);
    Check('plain Enter preserves key', K = VK_RETURN);

    // --- layout at min constraints and expanded, no overlap ---
    frm.ShowOnTop;
    frm.Left := -2000; // offscreen
    Application.ProcessMessages;

    frm.Width := frm.Constraints.MinWidth;
    frm.Height := frm.Constraints.MinHeight;
    Application.ProcessMessages;
    CheckOverlapFree(frm, 'min');

    frm.Width := 760;
    frm.Height := 560;
    Application.ProcessMessages;
    CheckOverlapFree(frm, '760x560');

  finally
    frm.Free;
  end;

  if Failures = 0 then
    WriteLn('ALL PASSED')
  else
  begin
    WriteLn(Failures, ' CHECK(S) FAILED');
    Halt(1);
  end;
end.
