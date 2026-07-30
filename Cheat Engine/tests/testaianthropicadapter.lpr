program testaianthropicadapter;

{$mode objfpc}{$H+}

// Test-first console runner for AIAnthropicAdapter.pas (slice 4B).
// Assert-based: any failed Check increments Failures; non-empty -> ExitCode=1.

uses
  SysUtils, Classes, fpjson, jsonparser, AIAnthropicAdapter;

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
  ok := BuildAnthropicRequest('claude-opus-4-8', 'Hello there', body, err);
  Check(ok, 'valid model+prompt builds ('+err+')');
  Check(err = '', 'no error text on success');
  j := GetJSON(body);
  try
    Check(j.FindPath('model').AsString = 'claude-opus-4-8', 'model field set');
    Check(j.FindPath('max_tokens').AsInteger = 2048, 'max_tokens is 2048');
    Check(j.FindPath('system').AsString =
      'Provide advice only; do not claim you executed changes.',
      'top-level system is the exact fixed string');
    msgs := j.FindPath('messages') as TJSONArray;
    Check((msgs <> nil) and (msgs.Count = 1), 'exactly one message');
    Check(msgs.Objects[0].Get('role', '') = 'user', 'the one message is user');
    Check(msgs.Objects[0].Get('content', '') = 'Hello there', 'user content is the prompt');
    // system must never be encoded as a message.
    Check(msgs.Objects[0].Get('role', '') <> 'system', 'no system role in messages');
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
  ok := BuildAnthropicRequest('claude-opus-4-8', Tricky, body, err);
  Check(ok, 'builds with tricky content ('+err+')');
  // Round-trip: parse the body back and confirm the content is byte-identical.
  j := GetJSON(body);
  try
    got := (j.FindPath('messages') as TJSONArray).Objects[0].Get('content', '');
    Check(got = Tricky, 'special chars round-trip byte-identical through JSON');
  finally
    j.Free;
  end;
end;

procedure TestBuildValidation;
var body, err: UTF8String; ok: boolean;
begin
  writeln('TestBuildValidation');
  ok := BuildAnthropicRequest('', 'hi', body, err);
  Check(not ok, 'blank model rejected');
  Check(err <> '', 'blank model gives error text');
  Check(body = '', 'body empty on blank-model failure');

  ok := BuildAnthropicRequest('   ', 'hi', body, err);
  Check(not ok, 'whitespace-only model rejected');

  ok := BuildAnthropicRequest('claude-opus-4-8', '', body, err);
  Check(not ok, 'blank prompt rejected');
  Check(err <> '', 'blank prompt gives error text');

  ok := BuildAnthropicRequest('claude-opus-4-8', '   ', body, err);
  Check(not ok, 'whitespace-only prompt rejected');
end;

procedure TestBuildSizeCap;
var body, err: UTF8String; ok: boolean; big: UTF8String;
begin
  writeln('TestBuildSizeCap');
  // Prompt just over 8 MiB -> body exceeds cap -> reject.
  big := StringOfChar('a', 8 * 1024 * 1024 + 1);
  ok := BuildAnthropicRequest('claude-opus-4-8', big, body, err);
  Check(not ok, 'over-8MiB request rejected');
  Check(err <> '', 'size-cap failure gives error text');
  Check(body = '', 'body empty on size-cap failure');
end;

procedure TestParseValid;
var reply, err: UTF8String; ok: boolean;
begin
  writeln('TestParseValid');
  ok := ParseAnthropicResponse(
    '{"content":[{"type":"text","text":"Hi é there"}]}',
    reply, err);
  Check(ok, 'well-formed response parses ('+err+')');
  Check(err = '', 'no error text on success');
  Check(reply = 'Hi '#$C3#$A9' there', 'content extracted and UTF-8 decoded');
end;

procedure TestParseConcatAndSkip;
var reply, err: UTF8String; ok: boolean;
begin
  writeln('TestParseConcatAndSkip');
  // Multiple text blocks concatenate in order; non-text items are skipped.
  ok := ParseAnthropicResponse(
    '{"content":[' +
      '{"type":"text","text":"Hello "},' +
      '{"type":"tool_use","name":"x","input":{}},' +
      '{"type":"text","text":"world"}' +
    ']}',
    reply, err);
  Check(ok, 'response with mixed blocks parses ('+err+')');
  Check(reply = 'Hello world', 'text blocks concatenated in order, non-text skipped');
end;

procedure TestParseReject;
  procedure Expect(const resp, why: UTF8String);
  var reply, err: UTF8String; ok: boolean;
  begin
    ok := ParseAnthropicResponse(resp, reply, err);
    Check(not ok, why);
    Check(reply = '', 'reply empty on failure: '+why);
    Check(err <> '', 'error text set on failure: '+why);
  end;
begin
  writeln('TestParseReject');
  Expect('', 'empty body rejected');
  Expect('not json at all', 'malformed JSON rejected');
  Expect('[]', 'root array (not object) rejected');
  Expect('{"foo":1}', 'missing content rejected');
  Expect('{"content":{}}', 'content wrong type (object) rejected');
  Expect('{"content":[]}', 'empty content array rejected');
  Expect('{"content":[{"type":"tool_use","name":"x"}]}', 'no text items rejected');
  Expect('{"content":[{"type":"text","text":""}]}', 'empty text yields empty reply rejected');
  Expect('{"content":[{"type":"text","text":123}]}', 'non-string text rejected');
  // A valid text block followed by an invalid one must not leak the partial reply.
  Expect('{"content":[{"type":"text","text":"Hello "},{"type":"text","text":123}]}',
    'valid text then non-string text rejected without partial reply');
  Expect('{"type":"error","error":{"type":"invalid_request_error","message":"bad key"}}',
    'API error shape rejected');
end;

begin
  writeln('=== AIAnthropicAdapter tests ===');
  TestBuildBasic;
  TestBuildEscaping;
  TestBuildValidation;
  TestBuildSizeCap;
  TestParseValid;
  TestParseConcatAndSkip;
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
