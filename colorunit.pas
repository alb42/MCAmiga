unit colorunit;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Video;

type
  TColorIndexes = (BackgroundColor, FileColor, DirColor, AssignColor, SelNActiveColor, SelBackColor, SelFrontColor, BorderColor, SelectedColor, SelectedBGColor, TextColor);

procedure SetLowColormode(Enable: Boolean);
function IsLowColorMode: Boolean;
function GetColor(ColIdx: TColorIndexes): LongInt;

implementation


const
  MyColors: array[TColorIndexes] of array[Boolean] of Byte =
    ((Blue, LightGray),       // BackgroundColor
     (Cyan, Black),           // FileColor
     (White, Cyan),           // DirColor    // Parent
     (LightGray, White),      // AssignColor // Drive
     (LightGray, Black),      // SelNActiveColor
     (Brown,     Cyan),       // SelBackColor
     (LightGray, White),      // SelFrontColor
     (LightGray, Black),      //  BorderColor
     (Yellow, White),         // SelectedColor
     (Yellow, Black),         // SelectedBGColor
     (White, Black)           // TextColor
    );

var
  LowColorMode: Boolean = False;

procedure SetLowColormode(Enable: Boolean);
begin
  LowColorMode := Enable;
end;

function GetColor(ColIdx: TColorIndexes): LongInt;
begin
  Result := MyColors[ColIdx, LowColorMode];
end;

function IsLowColorMode: Boolean;
begin
  Result := LowColorMode
end;

end.

