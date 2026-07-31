program testaiclientopenaiintegration;

{$mode objfpc}{$H+}

// Integration runner for AIClient.SendOpenAI over the REAL WinHTTP transport
// (slice 4D1). Built WITHOUT -dAICLIENT_TEST, so SendOpenAI calls the wired
// AIHttpClient.PostJSON instead of a fake. Point it at a loopback mock:
//
//   testaiclientopenaiintegration http://127.0.0.1:8800
//
// The mock (tests/mock_openai_server.py) validates auth+JSON and returns a
// canned OpenAI reply. Asserts full success: True, reply text, and the
// committed user+assistant history pair. Non-empty Failures -> ExitCode=1.

uses
  SysUtils, jsonparser, AIConfig, AIClient;   // jsonparser registers the JSON handler used by the adapter

var
  Failures: integer = 0;

procedure Check(cond: boolean; const msg: string);
begin
  if cond then
    writeln('  PASS: ', msg)
  else
  begin
    writeln('  FAIL: ', msg);
    Inc(Failures);
  end;
end;

// A fully-valid OpenAI provider aimed at the loopback mock URL.
function MakeProvider(const ABaseURL: UTF8String): TAIProvider;
begin
  Result := TAIProvider.Create;
  Result.Name := 'OpenAI-mock';
  Result.Protocol := apOpenAI;
  Result.BaseURL := string(ABaseURL);      // loopback http:// is allowed by policy
  Result.APIKey := 'sk-dummy-integration-key';
  Result.Models.Add('gpt-4o');
  Result.DefaultModel := 'gpt-4o';
  Result.TimeoutMS := 5000;                // >= MinTimeoutMS
end;

procedure TestLiveSuccess(const ABaseURL: UTF8String);
var c: TAIClient; p: TAIProvider; reply, err: UTF8String; ok: boolean;
begin
  writeln('TestLiveSuccess against ', ABaseURL);
  c := TAIClient.Create;
  p := MakeProvider(ABaseURL);
  try
    ok := c.SendOpenAI(p, 'gpt-4o', 'Hello there', reply, err);
    Check(ok, 'live success returns True ('+err+')');
    Check(reply = 'integration-ok', 'reply is the mock assistant content');
    Check(err = '', 'no error text on success');
    Check(c.History.Count = 2, 'history has exactly two turns');
    Check(c.History.Role(0) = arUser, 'turn 0 is user');
    Check(c.History.Content(0) = 'Hello there', 'turn 0 content is the prompt');
    Check(c.History.Role(1) = arAssistant, 'turn 1 is assistant');
    Check(c.History.Content(1) = 'integration-ok', 'turn 1 content is the reply');
  finally
    p.Free; c.Free;
  end;
end;

begin
  writeln('=== AIClient.SendOpenAI live integration (slice 4D1) ===');
  if ParamCount < 1 then
  begin
    writeln('usage: ', ExtractFileName(ParamStr(0)), ' <baseURL>   e.g. http://127.0.0.1:8800');
    ExitCode := 2;
    Exit;
  end;
  TestLiveSuccess(ParamStr(1));
  writeln;
  if Failures = 0 then
    writeln('ALL PASSED')
  else
  begin
    writeln(Failures, ' FAILURE(S)');
    ExitCode := 1;
  end;
end.
