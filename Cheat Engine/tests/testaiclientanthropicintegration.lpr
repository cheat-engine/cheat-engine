program testaiclientanthropicintegration;

{$mode objfpc}{$H+}

// Integration runner for AIClient.SendAnthropic over the REAL WinHTTP transport
// (slice 4D2). Built WITHOUT -dAICLIENT_TEST, so SendAnthropic calls the wired
// AIHttpClient.PostJSON instead of a fake. Point it at a loopback mock:
//
//   testaiclientanthropicintegration http://127.0.0.1:8801
//
// The mock (tests/mock_anthropic_server.py) validates x-api-key + anthropic-version
// + JSON body and returns a canned Anthropic content array. Asserts full success:
// True, reply text, and the committed user+assistant history pair. Non-empty
// Failures -> ExitCode=1.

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

// A fully-valid Anthropic provider aimed at the loopback mock URL.
function MakeProvider(const ABaseURL: UTF8String): TAIProvider;
begin
  Result := TAIProvider.Create;
  Result.Name := 'Anthropic-mock';
  Result.Protocol := apAnthropic;
  Result.BaseURL := string(ABaseURL);        // loopback http:// is allowed by policy
  Result.APIKey := 'integration-anthropic-key';
  Result.Models.Add('claude-opus-4-8');
  Result.DefaultModel := 'claude-opus-4-8';
  Result.TimeoutMS := 5000;                  // >= MinTimeoutMS
end;

procedure TestLiveSuccess(const ABaseURL: UTF8String);
var c: TAIClient; p: TAIProvider; reply, err: UTF8String; ok: boolean;
begin
  writeln('TestLiveSuccess against ', ABaseURL);
  c := TAIClient.Create;
  p := MakeProvider(ABaseURL);
  try
    ok := c.SendAnthropic(p, 'claude-opus-4-8', 'Hello there', reply, err);
    Check(ok, 'live success returns True ('+err+')');
    Check(reply = 'integration-anthropic-ok', 'reply is the mock assistant content');
    Check(err = '', 'no error text on success');
    Check(c.History.Count = 2, 'history has exactly two turns');
    Check(c.History.Role(0) = arUser, 'turn 0 is user');
    Check(c.History.Content(0) = 'Hello there', 'turn 0 content is the prompt');
    Check(c.History.Role(1) = arAssistant, 'turn 1 is assistant');
    Check(c.History.Content(1) = 'integration-anthropic-ok', 'turn 1 content is the reply');
  finally
    p.Free; c.Free;
  end;
end;

begin
  writeln('=== AIClient.SendAnthropic live integration (slice 4D2) ===');
  if ParamCount < 1 then
  begin
    writeln('usage: ', ExtractFileName(ParamStr(0)), ' <baseURL>   e.g. http://127.0.0.1:8801');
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
