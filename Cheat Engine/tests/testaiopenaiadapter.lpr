program testaiopenaiadapter;

{$mode objfpc}{$H+}

// Test-first console runner for AIOpenAIAdapter.pas (slice 4A).
// Assert-based: any failed Check increments Failures; non-empty -> ExitCode=1.

uses
  SysUtils, Classes, fpjson, jsonparser, AIOpenAIAdapter;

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

procedure TestBuildBasic;
var body, err: UTF8String; ok: boolean; j: TJSONData; msgs: TJSONArray;
begin
  writeln('TestBuildBasic');
  ok := BuildOpenAIRequest('gpt-4o', 'Hello there', body, err);
  Check(ok, 'valid model+prompt builds ('+err+')');
  Check(err = '', 'no error text on success');
  j := GetJSON(body);
  try
    Check(j.FindPath('model').AsString = 'gpt-4o', 'model field set');
    msgs := j.FindPath('messages') as TJSONArray;
    Check((msgs <> nil) and (msgs.Count = 2), 'exactly two messages (system+user)');
    Check(msgs.Objects[0].Get('role', '') = 'system', 'first message is system');
    Check(msgs.Objects[0].Get('content', '') =
      'Provide advice only; do not claim you executed changes.',
      'system prompt is the exact fixed string');
    Check(msgs.Objects[1].Get('role', '') = 'user', 'second message is user');
    Check(msgs.Objects[1].Get('content', '') = 'Hello there', 'user content is the prompt');
  finally
    j.Free;
  end;
end;

procedure TestBuildEscaping;
var body, err: UTF8String; ok: boolean; j: TJSONData; got: UTF8String;
const
  // quote, backslash, CR, LF, tab, a control char (0x01), and non-ASCII UTF-8.
  Tricky: UTF8String = 'q"b\c'#13#10#9'x'#1'y — café €';
begin
  writeln('TestBuildEscaping');
  ok := BuildOpenAIRequest('gpt-4o', Tricky, body, err);
  Check(ok, 'builds with tricky content ('+err+')');
  // Round-trip: parse the body back and confirm the content is byte-identical.
  j := GetJSON(body);
  try
    got := (j.FindPath('messages') as TJSONArray).Objects[1].Get('content', '');
    Check(got = Tricky, 'special chars round-trip byte-identical through JSON');
  finally
    j.Free;
  end;
end;

procedure TestBuildValidation;
var body, err: UTF8String; ok: boolean;
begin
  writeln('TestBuildValidation');
  ok := BuildOpenAIRequest('', 'hi', body, err);
  Check(not ok, 'blank model rejected');
  Check(err <> '', 'blank model gives error text');
  Check(body = '', 'body empty on blank-model failure');

  ok := BuildOpenAIRequest('   ', 'hi', body, err);
  Check(not ok, 'whitespace-only model rejected');

  ok := BuildOpenAIRequest('gpt-4o', '', body, err);
  Check(not ok, 'blank prompt rejected');
  Check(err <> '', 'blank prompt gives error text');

  ok := BuildOpenAIRequest('gpt-4o', '   ', body, err);
  Check(not ok, 'whitespace-only prompt rejected');
end;

procedure TestBuildSizeCap;
var body, err: UTF8String; ok: boolean; big: UTF8String;
begin
  writeln('TestBuildSizeCap');
  // Prompt just over 8 MiB -> body exceeds cap -> reject.
  big := StringOfChar('a', 8 * 1024 * 1024 + 1);
  ok := BuildOpenAIRequest('gpt-4o', big, body, err);
  Check(not ok, 'over-8MiB request rejected');
  Check(err <> '', 'size-cap failure gives error text');
  Check(body = '', 'body empty on size-cap failure');
end;

procedure TestParseValid;
var reply, err: UTF8String; ok: boolean;
begin
  writeln('TestParseValid');
  ok := ParseOpenAIResponse(
    '{"choices":[{"message":{"role":"assistant","content":"Hi é there"}}]}',
    reply, err);
  Check(ok, 'well-formed response parses ('+err+')');
  Check(err = '', 'no error text on success');
  Check(reply = 'Hi '#$C3#$A9' there', 'content extracted and UTF-8 decoded');
end;

procedure TestParseReject;
  procedure Expect(const resp, why: UTF8String);
  var reply, err: UTF8String; ok: boolean;
  begin
    ok := ParseOpenAIResponse(resp, reply, err);
    Check(not ok, why);
    Check(reply = '', 'reply empty on failure: '+why);
    Check(err <> '', 'error text set on failure: '+why);
  end;
begin
  writeln('TestParseReject');
  Expect('', 'empty body rejected');
  Expect('not json at all', 'malformed JSON rejected');
  Expect('{"choices":[]}', 'empty choices array rejected');
  Expect('{"foo":1}', 'missing choices rejected');
  Expect('{"choices":[{}]}', 'choice missing message rejected');
  Expect('{"choices":[{"message":{}}]}', 'message missing content rejected');
  Expect('{"choices":[{"message":{"content":""}}]}', 'empty content rejected');
  Expect('{"choices":[{"message":{"content":123}}]}', 'non-string content rejected');
  Expect('{"choices":{"message":{"content":"x"}}}', 'choices wrong type (object) rejected');
  Expect('{"error":{"message":"bad key","type":"auth"}}', 'API error shape rejected');
end;

begin
  writeln('=== AIOpenAIAdapter tests ===');
  TestBuildBasic;
  TestBuildEscaping;
  TestBuildValidation;
  TestBuildSizeCap;
  TestParseValid;
  TestParseReject;
  writeln;
  if Failures = 0 then
    writeln('ALL PASSED')
  else
  begin
    writeln(Failures, ' FAILURE(S)');
    ExitCode := 1;
  end;
end.
