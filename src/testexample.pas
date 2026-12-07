program TestExample;

{$ifdef fpc}{$mode delphi}{$endif}

{$apptype console}

uses
  SysUtils,
  Classes,
  PasDblStrUtils in '..\externals\pasdblstrutils\src\PasDblStrUtils.pas',
  PasJSON in '..\externals\pasjson\src\PasJSON.pas',
  Pinja,
  PinjaChatTemplate;

procedure TestBasicTemplate;
var
  Template: TPinja.TTemplate;
  Context: TPinja.TContext;
  Output: string;
begin
  WriteLn('Test 1: Basic Variable Substitution');
  WriteLn('====================================');
  
  // Create a simple template
  Template := TPinja.TTemplate.Create('Hello, {{ name }}! You are {{ age }} years old.', []);
  try
    Context := TPinja.TContext.Create;
    try
      // Set variables in context
      Context.SetVariable('name', TPinja.TValue.From('Alice'));
      Context.SetVariable('age', TPinja.TValue.From(25));
      
      // Render template
      Output := Template.RenderToString(Context);
      WriteLn('Output: ', Output);
    finally
      Context.Free;
    end;
  finally
    Template.Free;
  end;
  WriteLn;
end;

procedure TestForLoop;
var
  Template: TPinja.TTemplate;
  Context: TPinja.TContext;
  Items: TPinja.TValue;
  Output: string;
  I: Integer;
begin
  WriteLn('Test 2: For Loop');
  WriteLn('================');
  
  // Create template with for loop
  Template := TPinja.TTemplate.Create(
    '{% for item in items %}' +
    '  - {{ item }}' + #10 +
    '{% endfor %}', 
    []
  );
  try
    Context := TPinja.TContext.Create;
    try
      // Create an array
      Items := TPinja.TValue.NewArray;
      Items.Append(TPinja.TValue.From('Apple'));
      Items.Append(TPinja.TValue.From('Banana'));
      Items.Append(TPinja.TValue.From('Cherry'));
      
      Context.SetVariable('items', Items);
      
      // Render template
      Output := Template.RenderToString(Context);
      WriteLn('Output:');
      WriteLn(Output);
    finally
      Context.Free;
    end;
  finally
    Template.Free;
  end;
  WriteLn;
end;

procedure TestConditional;
var
  Template: TPinja.TTemplate;
  Context: TPinja.TContext;
  Output: string;
begin
  WriteLn('Test 3: Conditional Statements');
  WriteLn('==============================');
  
  // Create template with if/else
  Template := TPinja.TTemplate.Create(
    '{% if score >= 90 %}' +
    'Grade: A' +
    '{% elif score >= 80 %}' +
    'Grade: B' +
    '{% elif score >= 70 %}' +
    'Grade: C' +
    '{% else %}' +
    'Grade: F' +
    '{% endif %}', 
    []
  );
  try
    Context := TPinja.TContext.Create;
    try
      // Test with score = 85
      Context.SetVariable('score', TPinja.TValue.From(85));
      Output := Template.RenderToString(Context);
      WriteLn('Score 85: ', Output);
      
      // Test with score = 95
      Context.SetVariable('score', TPinja.TValue.From(95));
      Output := Template.RenderToString(Context);
      WriteLn('Score 95: ', Output);
    finally
      Context.Free;
    end;
  finally
    Template.Free;
  end;
  WriteLn;
end;

procedure TestFilters;
var
  Template: TPinja.TTemplate;
  Context: TPinja.TContext;
  Output: string;
begin
  WriteLn('Test 4: Filters');
  WriteLn('===============');
  
  // Create template with filters
  Template := TPinja.TTemplate.Create(
    'Original: {{ text }}' + #10 +
    'Upper: {{ text|upper }}' + #10 +
    'Lower: {{ text|lower }}', 
    []
  );
  try
    Context := TPinja.TContext.Create;
    try
      Context.SetVariable('text', TPinja.TValue.From('Hello World'));
      Output := Template.RenderToString(Context);
      WriteLn(Output);
    finally
      Context.Free;
    end;
  finally
    Template.Free;
  end;
  WriteLn;
end;

procedure TestObject;
var
  Template: TPinja.TTemplate;
  Context: TPinja.TContext;
  User: TPinja.TValue;
  Output: string;
begin
  WriteLn('Test 5: Object Access');
  WriteLn('=====================');
  
  // Create template accessing object properties
  Template := TPinja.TTemplate.Create(
    'User: {{ user.name }} ({{ user.email }})', 
    []
  );
  try
    Context := TPinja.TContext.Create;
    try
      // Create an object
      User := TPinja.TValue.NewObject;
      User.ObjSet('name', TPinja.TValue.From('Bob'));
      User.ObjSet('email', TPinja.TValue.From('bob@example.com'));
      
      Context.SetVariable('user', User);
      
      Output := Template.RenderToString(Context);
      WriteLn('Output: ', Output);
    finally
      Context.Free;
    end;
  finally
    Template.Free;
  end;
  WriteLn;
end;

procedure TestJinjaSemantics;
const
  Expected = 'bpm=120;mode=fast;[bpm]TFNSYO';
var
  Template: TPinja.TTemplate;
  Context: TPinja.TContext;
  Args: TPinja.TValue;
  Output: string;
begin
  WriteLn('Test 6: Literals and Mapping Loops');
  WriteLn('==================================');

  // true, false and none are literals in both spellings, a single loop variable iterates the keys of a mapping
  Template := TPinja.TTemplate.Create(
    '{% set ns = namespace(flag=true, other=None) %}' +
    '{% for k in args %}{{ k }}={{ args[k] }};{% endfor %}' +
    '{% for k in args if k != ''mode'' %}[{{ k }}]{% endfor %}' +
    '{% if true %}T{% endif %}{% if not false %}F{% endif %}{% if none is none %}N{% endif %}' +
    '{% if ns.flag %}S{% endif %}{% if True and not False %}Y{% endif %}{% if ns.other is none %}O{% endif %}',
    []
  );
  try
    Context := TPinja.TContext.Create;
    try
      Args := TPinja.TValue.NewObject;
      Args.ObjSet('bpm', TPinja.TValue.From('120'));
      Args.ObjSet('mode', TPinja.TValue.From('fast'));
      Context.SetVariable('args', Args);

      Output := Template.RenderToString(Context);
      WriteLn('Output: ', Output);
      if Output <> Expected then
        raise Exception.Create('Expected ' + Expected);
    finally
      Context.Free;
    end;
  finally
    Template.Free;
  end;
  WriteLn;
end;

procedure TestToJSON;
const
  Umlaut = #$C3#$A4;
  Expected = '{"z": "' + Umlaut + '", "a": [1, {}]}|{"a":[1,{}],"z":"' + Umlaut + '"}|2Y|' +
             '{'#10' "z": "' + Umlaut + '",'#10' "a": ['#10'  1,'#10'  {}'#10' ]'#10'}|{"z": "'#92'u00e4", "a": [1, {}]}';
var
  Template: TPinja.TTemplate;
  Context: TPinja.TContext;
  Data, Items: TPinja.TValue;
  Output: RawByteString;
begin
  WriteLn('Test 7: tojson and Tuples');
  WriteLn('=========================');

  // tojson writes like json.dumps with ensure_ascii=False as in transformers, tuples are lists
  Template := TPinja.TTemplate.Create(
    '{{ data|tojson }}|{{ data|tojson(sort_keys=true, separators=(",", ":")) }}|' +
    '{{ ("a", "b")|length }}{% if ''b'' in (''a'', ''b'') %}Y{% endif %}|' +
    '{{ data|tojson(indent=1) }}|{{ data|tojson(ensure_ascii=true) }}',
    []
  );
  try
    Context := TPinja.TContext.Create;
    try
      Items := TPinja.TValue.NewArray;
      Items.Append(TPinja.TValue.From(1));
      Items.Append(TPinja.TValue.NewObject);
      Data := TPinja.TValue.NewObject;
      Data.ObjSet('z', TPinja.TValue.From(RawByteString(Umlaut)));
      Data.ObjSet('a', Items);
      Context.SetVariable('data', Data);

      Output := Template.RenderToString(Context);
      WriteLn('Output: ', Output);
      if Output <> Expected then
        raise Exception.Create('Expected ' + Expected);
    finally
      Context.Free;
    end;
  finally
    Template.Free;
  end;
  WriteLn;
end;

procedure TestSystemPolyfill;
const
  Expected = 'user=S'#13#10'U;assistant=A;';
var
  Template: TPinjaChatTemplate;
  Inputs: TPinjaChatTemplateInputs;
  Output: RawByteString;
begin
  WriteLn('Test 8: System Message Polyfill');
  WriteLn('===============================');

  // A template without a system role gets the system message merged into the first user message
  Template := TPinjaChatTemplate.Create(
    '{% for message in messages %}{% if message.role != ''system'' %}{{ message.role }}={{ message.content }};{% endif %}{% endfor %}'
  );
  try
    Inputs := TPinjaChatTemplateInputs.Create;
    try
      Inputs.Messages := TPasJSON.Parse('[{"role":"system","content":"S"},{"role":"user","content":"U"},' +
                                        '{"role":"assistant","content":"A"}]');
      Output := Template.Apply(Inputs);
      WriteLn('Output: ', Output);
      if Output <> Expected then
        raise Exception.Create('Expected ' + Expected);
    finally
      Inputs.Free;
    end;
  finally
    Template.Free;
  end;
  WriteLn;
end;

begin
  WriteLn('Pinja Template Engine Test Examples');
  WriteLn('====================================');
  WriteLn;
  
  try
    TestBasicTemplate;
    TestForLoop;
    TestConditional;
    TestFilters;
    TestObject;
    TestJinjaSemantics;
    TestToJSON;
    TestSystemPolyfill;
    
    WriteLn('All tests completed successfully!');
  except
    on E: Exception do
    begin
      WriteLn('Error: ', E.ClassName, ': ', E.Message);
      ExitCode := 1;
    end;
  end;
  
  {$ifndef fpc}
  // Delphi only: wait for enter key
  WriteLn;
  WriteLn('Press Enter to exit...');
  ReadLn;
  {$endif}
end.
