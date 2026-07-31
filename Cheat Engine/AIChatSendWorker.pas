unit AIChatSendWorker;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, AIConfig, AIChatSession;

type
  TAIChatSendThread = class(TThread)
  private
    FSession: TAIChatSession;
    FPrompt: UTF8String;
    FSuccess: boolean;
    FResultText: UTF8String;
  protected
    procedure Execute; override;
  public
    constructor Create(SourceSettings: TAISettings; const RequestedModel, Prompt: UTF8String);
    destructor Destroy; override;
    function IsFinished: boolean;
    property Success: boolean read FSuccess;
    property ResultText: UTF8String read FResultText;
    {$IFDEF AICLIENT_TEST}
    property TestSession: TAIChatSession read FSession;
    {$ENDIF}
  end;

implementation

constructor TAIChatSendThread.Create(SourceSettings: TAISettings; const RequestedModel, Prompt: UTF8String);
begin
  inherited Create(True);
  FreeOnTerminate := False;
  FSession := nil;
  FPrompt := '';
  FSuccess := False;
  FResultText := '';
  try
    FSession := TAIChatSession.Create(SourceSettings, RequestedModel);
    FPrompt := Prompt;
  except
    FreeAndNil(FSession);
    FPrompt := '';
    raise Exception.Create('Unable to create AI chat send worker');
  end;
end;

destructor TAIChatSendThread.Destroy;
begin
  FreeAndNil(FSession);
  inherited Destroy;
end;

procedure TAIChatSendThread.Execute;
var
  Reply, Err: UTF8String;
begin
  try
    if FSession.Send(FPrompt, Reply, Err) then
    begin
      FSuccess := True;
      FResultText := Reply;
    end
    else
    begin
      FSuccess := False;
      if Err <> '' then
        FResultText := Err
      else
        FResultText := 'AI request failed';
    end;
  except
    FSuccess := False;
    FResultText := 'AI request failed';
  end;
end;

function TAIChatSendThread.IsFinished: boolean;
begin
  Result := Finished;
end;

end.
