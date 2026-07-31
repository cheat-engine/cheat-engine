unit AIAnthropicAdapter;

{$mode objfpc}{$H+}

// Anthropic Messages API JSON builder + parser (slice 4B).
// Pure: no I/O, no transport. Uses fpjson for all escaping/parsing.

interface

function BuildAnthropicRequest(const Model, UserPrompt: UTF8String;
  out Body, ErrorText: UTF8String): Boolean;

// Concatenates content[].text (type=text only, in order). Returns False (with
// ErrorText) on any malformed/empty/missing/wrong-type/error-shape response.
function ParseAnthropicResponse(const ResponseBody: UTF8String;
  out Reply, ErrorText: UTF8String): Boolean;

implementation

uses
  SysUtils, fpjson;

const
  SystemPrompt = 'Provide advice only; do not claim you executed changes.';
  MaxBodyBytes = 8 * 1024 * 1024;   // 8 MiB request body cap
  MaxTokens    = 2048;

function BuildAnthropicRequest(const Model, UserPrompt: UTF8String;
  out Body, ErrorText: UTF8String): Boolean;
var
  root, usr: TJSONObject;
  msgs: TJSONArray;
begin
  Result := False;
  Body := '';
  ErrorText := '';
  if Trim(Model) = '' then
  begin
    ErrorText := 'Model must not be blank';
    Exit;
  end;
  if Trim(UserPrompt) = '' then
  begin
    ErrorText := 'Prompt must not be blank';
    Exit;
  end;
  root := TJSONObject.Create;
  try
    try
      // A raising Add would leave a just-created child un-parented, so it can't
      // be reclaimed by root.Free. Hold each child in a local, transfer it, and
      // null the local only once the owning Add has returned; the inner finally
      // frees whatever is still owned by us.
      msgs := nil;
      usr := nil;
      try
        root.Add('model', Model);
        root.Add('max_tokens', MaxTokens);
        // system is a TOP-LEVEL field, never a message.
        root.Add('system', SystemPrompt);

        usr := TJSONObject.Create;
        usr.Add('role', 'user');
        usr.Add('content', UserPrompt);

        msgs := TJSONArray.Create;
        msgs.Add(usr);
        usr := nil;          // ownership transferred to msgs
        root.Add('messages', msgs);
        msgs := nil;         // ownership transferred to root

        Body := root.AsJSON;
        if Length(Body) > MaxBodyBytes then
        begin
          Body := '';
          ErrorText := 'Request body exceeds 8 MiB cap';
          Exit;
        end;
        Result := True;
      finally
        // Free any child whose owning Add did not complete; nil once transferred.
        usr.Free;
        msgs.Free;
      end;
    except
      on E: Exception do
      begin
        Body := '';
        ErrorText := 'Failed to build request: ' + E.Message;
        Result := False;
      end;
    end;
  finally
    root.Free;
  end;
end;

function ParseAnthropicResponse(const ResponseBody: UTF8String;
  out Reply, ErrorText: UTF8String): Boolean;
var
  root: TJSONData;
  content: TJSONArray;
  item: TJSONObject;
  typeNode, textNode, errNode: TJSONData;
  i: integer;
  sawText: boolean;
  acc: UTF8String;   // accumulate here; only assign Reply once all blocks validate
begin
  Result := False;
  Reply := '';
  ErrorText := '';
  if Trim(ResponseBody) = '' then
  begin
    ErrorText := 'Empty response body';
    Exit;
  end;
  try
    root := GetJSON(ResponseBody);
  except
    on E: Exception do
    begin
      ErrorText := 'Malformed JSON: ' + E.Message;
      Exit;
    end;
  end;

  try
   try
    if root.JSONType <> jtObject then
    begin
      ErrorText := 'Response root is not an object';
      Exit;
    end;

    // Surface an API error shape as a failure with its message.
    errNode := TJSONObject(root).Find('error');
    if errNode <> nil then
    begin
      ErrorText := 'API error';
      if (errNode.JSONType = jtObject) and
         (TJSONObject(errNode).Find('message', jtString) <> nil) then
        ErrorText := 'API error: ' + TJSONObject(errNode).Get('message', '');
      Exit;
    end;

    if (TJSONObject(root).Find('content') = nil) or
       (TJSONObject(root).Find('content').JSONType <> jtArray) then
    begin
      ErrorText := 'Response missing content array';
      Exit;
    end;
    content := TJSONObject(root).Arrays['content'];
    if content.Count = 0 then
    begin
      ErrorText := 'Response has empty content';
      Exit;
    end;

    sawText := False;
    acc := '';
    for i := 0 to content.Count - 1 do
    begin
      if content.Items[i].JSONType <> jtObject then
        Continue;  // skip malformed block; text-item requirement checked below
      item := TJSONObject(content.Items[i]);
      typeNode := item.Find('type');
      if (typeNode = nil) or (typeNode.JSONType <> jtString) or
         (typeNode.AsString <> 'text') then
        Continue;  // non-text item: skip
      textNode := item.Find('text');
      if (textNode = nil) or (textNode.JSONType <> jtString) then
      begin
        ErrorText := 'Text block missing string text field';
        Exit;
      end;
      sawText := True;
      acc := acc + textNode.AsString;
    end;

    if not sawText then
    begin
      ErrorText := 'Response has no text content';
      Exit;
    end;
    if acc = '' then
    begin
      ErrorText := 'Response text content is empty';
      Exit;
    end;
    Reply := acc;   // only now, after full validation, publish the reply
    Result := True;
  except
    on E: Exception do
    begin
      Reply := '';
      ErrorText := 'Failed to parse response: ' + E.Message;
      Result := False;
    end;
   end;
  finally
    root.Free;
  end;
end;

end.
