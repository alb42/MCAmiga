unit syntaxunit;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Video, Math;

type
  THighlighter = (hiNone, hiDiff, hiPascal, hiIni, hiC);

function DetectHighlighter(const AFileName: string): THighlighter;
procedure DrawHighlightedLine(y, XOffset: Integer; const Line: string; Highlighter: THighlighter);

implementation

uses
  toolsunit, colorunit, FileListUnit;

const
  PascalKeywords: array[0..50] of string = (
    'and', 'array', 'begin', 'break', 'case', 'class', 'const',
    'constructor', 'continue', 'destructor', 'div', 'do', 'downto',
    'else', 'end', 'except', 'exit', 'finally', 'for', 'function',
    'if', 'implementation', 'in', 'inherited', 'interface', 'mod',
    'nil', 'not', 'of', 'or', 'override', 'private', 'procedure',
    'program', 'property', 'protected', 'public', 'record', 'repeat',
    'shl', 'shr', 'then', 'to', 'try', 'until', 'uses', 'var',
    'virtual', 'while', 'with', 'xor'
  );

  CKeywords: array[0..53] of string = (
    'auto', 'bool', 'break', 'case', 'char', 'class', 'const',
    'continue', 'default', 'delete', 'do', 'double', 'else', 'enum',
    'extern', 'false', 'float', 'for', 'friend', 'goto', 'if',
    'inline', 'int', 'long', 'namespace', 'new', 'nullptr', 'NULL',
    'operator', 'private', 'protected', 'public', 'register', 'return',
    'short', 'signed', 'sizeof', 'static', 'struct', 'switch',
    'template', 'this', 'throw', 'true', 'try', 'typedef', 'typename',
    'union', 'unsigned', 'using', 'virtual', 'void', 'volatile', 'while'
  );

function IsPascalKeyword(const WordStr: string): Boolean;
var
  i: Integer;
  LowWord: string;
begin
  LowWord := LowerCase(WordStr);
  for i := 0 to High(PascalKeywords) do
  begin
    if LowWord = PascalKeywords[i] then
      Exit(True);
  end;
  Result := False;
end;

function IsCKeyword(const WordStr: string): Boolean;
var
  i: Integer;
begin
  for i := 0 to High(CKeywords) do
  begin
    if WordStr = CKeywords[i] then
      Exit(True);
  end;
  Result := False;
end;

function DetectHighlighter(const AFileName: string): THighlighter;
var
  Ext: string;
begin
  Ext := LowerCase(ExtractFileExt(AFileName));
  if (Ext = '.diff') or (Ext = '.patch') then
    Result := hiDiff
  else if (Ext = '.pas') or (Ext = '.pp') or (Ext = '.lpr') or (Ext = '.dpr') or (Ext = '.inc') then
    Result := hiPascal
  else if (Ext = '.c') or (Ext = '.h') or (Ext = '.cpp') or (Ext = '.hpp') or (Ext = '.cc') or (Ext = '.cxx') then
    Result := hiC
  else if (Ext = '.ini') or (Ext = '.cfg') or (Ext = '.inf') then
    Result := hiIni
  else
    Result := hiNone;
end;

procedure DrawTokenClipped(y, XOffset, LinePos: Integer; const Token: string);
var
  ScreenX, CutLeft: Integer;
  VisiblePart: string;
begin
  ScreenX := (LinePos - 1) - XOffset;
  VisiblePart := Token;

  if ScreenX < 0 then
  begin
    CutLeft := -ScreenX;
    if CutLeft >= Length(VisiblePart) then
      Exit;
    Delete(VisiblePart, 1, CutLeft);
    ScreenX := 0;
  end;

  if ScreenX >= ScreenWidth then
    Exit;
  if ScreenX + Length(VisiblePart) > ScreenWidth then
    VisiblePart := Copy(VisiblePart, 1, ScreenWidth - ScreenX);

  if VisiblePart <> '' then
    SetTextA(ScreenX, y, VisiblePart);
end;

procedure DrawPascalLine(y, XOffset: Integer; const Line: string);
var
  i, StartIdx, Len: Integer;
  WordBuf: string;
  c: Char;
begin
  Len := Length(Line);
  i := 1;
  BGPen := GetColor(BackgroundColor);

  while i <= Len do
  begin
    if (i - 1) - XOffset >= ScreenWidth then
      Exit;

    c := Line[i];

    // 1. Einzeiliger Kommentar (// ...)
    if (c = '/') and (i < Len) and (Line[i + 1] = '/') then
    begin
      FGPen := Green;
      DrawTokenClipped(y, XOffset, i, Copy(Line, i, Len - i + 1));
      Exit;
    end;

    // 2. Einzeiliger Block-Kommentar ({ ... } oder (* ... *))
    if (c = '{') or ((c = '(') and (i < Len) and (Line[i + 1] = '*')) then
    begin
      StartIdx := i;
      FGPen := Green;
      if c = '{' then
      begin
        while (i <= Len) and (Line[i] <> '}') do
          Inc(i);
        if i <= Len then Inc(i);
      end
      else
      begin
        Inc(i, 2);
        while (i < Len) and not ((Line[i] = '*') and (Line[i + 1] = ')')) do
          Inc(i);
        if i < Len then Inc(i, 2) else i := Len + 1;
      end;
      DrawTokenClipped(y, XOffset, StartIdx, Copy(Line, StartIdx, i - StartIdx));
      Continue;
    end;

    // 3. String-Literal ('...')
    if c = '''' then
    begin
      StartIdx := i;
      Inc(i);
      while i <= Len do
      begin
        if Line[i] = '''' then
        begin
          Inc(i);
          if (i <= Len) and (Line[i] = '''') then
            Inc(i)
          else
            Break;
        end
        else
          Inc(i);
      end;
      FGPen := Cyan;
      DrawTokenClipped(y, XOffset, StartIdx, Copy(Line, StartIdx, i - StartIdx));
      Continue;
    end;

    // 4. Zahlen (Dezimal & Hex mit $)
    if (c in ['0'..'9']) or ((c = '$') and (i < Len) and (Line[i + 1] in ['0'..'9', 'a'..'f', 'A'..'F'])) then
    begin
      StartIdx := i;
      Inc(i);
      while (i <= Len) and (Line[i] in ['0'..'9', 'a'..'f', 'A'..'F', '.']) do
        Inc(i);
      FGPen := LightMagenta;
      DrawTokenClipped(y, XOffset, StartIdx, Copy(Line, StartIdx, i - StartIdx));
      Continue;
    end;

    // 5. Bezeichner / Schlüsselwörter
    if c in ['a'..'z', 'A'..'Z', '_'] then
    begin
      StartIdx := i;
      while (i <= Len) and (Line[i] in ['a'..'z', 'A'..'Z', '0'..'9', '_']) do
        Inc(i);
      WordBuf := Copy(Line, StartIdx, i - StartIdx);
      if IsPascalKeyword(WordBuf) then
        FGPen := Yellow
      else
        FGPen := White;
      DrawTokenClipped(y, XOffset, StartIdx, WordBuf);
      Continue;
    end;

    // 6. Einzelzeichen
    if (i - 1) >= XOffset then
    begin
      FGPen := LightGray;
      ConvertChar(c);
      SetChar((i - 1) - XOffset, y, c);
    end;
    Inc(i);
  end;
end;

procedure DrawCLine(y, XOffset: Integer; const Line: string);
var
  i, StartIdx, Len: Integer;
  WordBuf: string;
  c, QuoteChar: Char;
begin
  Len := Length(Line);
  i := 1;
  BGPen := GetColor(BackgroundColor);

  // Präprozessor-Zeile (#include, #define, #ifdef, ...)
  while (i <= Len) and (Line[i] in [' ', #9]) do
    Inc(i);
  if (i <= Len) and (Line[i] = '#') then
  begin
    FGPen := LightBlue;
    DrawTokenClipped(y, XOffset, 1, Line);
    Exit;
  end;

  i := 1;
  while i <= Len do
  begin
    if (i - 1) - XOffset >= ScreenWidth then
      Exit;

    c := Line[i];

    // 1. Einzeiliger Kommentar (// ...)
    if (c = '/') and (i < Len) and (Line[i + 1] = '/') then
    begin
      FGPen := Green;
      DrawTokenClipped(y, XOffset, i, Copy(Line, i, Len - i + 1));
      Exit;
    end;

    // 2. Einzeiliger Block-Kommentar (/* ... */)
    if (c = '/') and (i < Len) and (Line[i + 1] = '*') then
    begin
      StartIdx := i;
      FGPen := Green;
      Inc(i, 2);
      while (i < Len) and not ((Line[i] = '*') and (Line[i + 1] = '/')) do
        Inc(i);
      if i < Len then Inc(i, 2) else i := Len + 1;
      DrawTokenClipped(y, XOffset, StartIdx, Copy(Line, StartIdx, i - StartIdx));
      Continue;
    end;

    // 3. String- oder Char-Literal ("..." oder '...') mit Backslash-Escape
    if c in ['"', ''''] then
    begin
      QuoteChar := c;
      StartIdx := i;
      Inc(i);
      while i <= Len do
      begin
        if (Line[i] = '\') and (i < Len) then
          Inc(i, 2) // Escape-Zeichen wie \" oder \\ überspringen
        else if Line[i] = QuoteChar then
        begin
          Inc(i);
          Break;
        end
        else
          Inc(i);
      end;
      FGPen := Cyan;
      DrawTokenClipped(y, XOffset, StartIdx, Copy(Line, StartIdx, i - StartIdx));
      Continue;
    end;

    // 4. Zahlen (Dezimal, Hex 0x..., Floats)
    if c in ['0'..'9'] then
    begin
      StartIdx := i;
      Inc(i);
      while (i <= Len) and (Line[i] in ['0'..'9', 'a'..'f', 'A'..'F', 'x', 'X', '.', 'u', 'U', 'l', 'L']) do
        Inc(i);
      FGPen := LightMagenta;
      DrawTokenClipped(y, XOffset, StartIdx, Copy(Line, StartIdx, i - StartIdx));
      Continue;
    end;

    // 5. Bezeichner / Schlüsselwörter (Case-Sensitive)
    if c in ['a'..'z', 'A'..'Z', '_'] then
    begin
      StartIdx := i;
      while (i <= Len) and (Line[i] in ['a'..'z', 'A'..'Z', '0'..'9', '_']) do
        Inc(i);
      WordBuf := Copy(Line, StartIdx, i - StartIdx);
      if IsCKeyword(WordBuf) then
        FGPen := Yellow
      else
        FGPen := White;
      DrawTokenClipped(y, XOffset, StartIdx, WordBuf);
      Continue;
    end;

    // 6. Einzelzeichen (Klammern, Operatoren, Semikolon, Leerzeichen)
    if (i - 1) >= XOffset then
    begin
      FGPen := LightGray;
      ConvertChar(c);
      SetChar((i - 1) - XOffset, y, c);
    end;
    Inc(i);
  end;
end;

procedure DrawHighlightedLine(y, XOffset: Integer; const Line: string; Highlighter: THighlighter);
var
  VisibleLine: string;
begin
  BGPen := GetColor(BackgroundColor);
  FGPen := White;

  case Highlighter of
    hiPascal: begin
      DrawPascalLine(y, XOffset, Line);
      Exit;
    end;
    hiC: begin
      DrawCLine(y, XOffset, Line);
      Exit;
    end;
    hiDiff: begin
      if Length(Line) > 0 then
        case Line[1] of
          '<', '-': FGPen := Red;
          '>', '+': FGPen := Green;
          '0'..'9', '@': FGPen := Yellow;
        end;
    end;
    hiIni: begin
      if Length(Line) > 0 then
        case Line[1] of
          '[', '-', ';', '#': FGPen := Yellow;
        end;
    end;
  end;

  VisibleLine := Copy(Line, XOffset + 1, ScreenWidth);
  if VisibleLine <> '' then
    SetTextA(0, y, VisibleLine);
end;

end.

