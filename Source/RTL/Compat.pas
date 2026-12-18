namespace RemObjects.Elements.RTL.Delphi;

// Delphi RTL routines that prng-pascal (https://github.com/jimmckeeth/prng-pascal)
// needs when it is built with Oxygene on the Island back end, and that the rest of
// this library does not provide there. Island only: `Format` in SysUtils.Format.pas
// is compiled out for Island (compiler issue 84837), the rest do not exist yet.
// Semantics follow Delphi, not .NET. Within this namespace `String` is DelphiString
// (one-based); everything here that indexes or slices text takes the Elements string
// explicitly, which is zero-based, and DelphiString converts to it implicitly.

{$IF ISLAND}

interface

uses
  RemObjects.Elements.RTL;

const
  MaxInt = 2147483647;
  sLineBreak = #10;

type
  // Delphi's TInterfacedObject, over Island's InterfacedObject.
  TInterfacedObject = public class(InterfacedObject)
  end;

  TThread = public static class
  public
    class method GetTickCount64: UInt64;
  end;

  // Delphi's Exception has CreateFmt; the Elements one does not, so this shadows it.
  // Code that catches `Exception` therefore catches only these, as in the shim this
  // replaces.
  Exception = public class(RemObjects.Elements.System.Exception)
  public
    constructor Create(const aMessage: RemObjects.Elements.RTL.String);
    class method CreateFmt(const aFormat: RemObjects.Elements.RTL.String; const aArgs: TArgList): Exception;
  end;

  TArgList = public array of Object;

  ENotSupportedException = public class(Exception)
  end;

  TFloatFormat = public enum (ffGeneral, ffExponent, ffFixed, ffNumber, ffCurrency);

  // Delphi's text file variable, reduced to what Writeln needs: stdout versus the
  // value of ErrOutput (Island's Console has no stderr, so that goes to stdout too).
  TTextFile = public class
  end;

var
  ErrOutput: TTextFile := new TTextFile;
  ExitCode: Integer := 0;

// Island's String.ToUpper/ToLower(Locale) and ToUpperInvariant/ToLowerInvariant fail to
// link in Elements 14.0.0.3165 (undefined symbol in the Locale type), so Island uses
// these simple mappings: ASCII and Latin-1 letters only.
function IslandUpper(const aText: RemObjects.Elements.RTL.String): RemObjects.Elements.RTL.String;
function IslandLower(const aText: RemObjects.Elements.RTL.String): RemObjects.Elements.RTL.String;
procedure Halt(aCode: Integer := 0);
function StrToFloat(const aText: DelphiString; const aSettings: TFormatSettings): Double;
procedure Writeln; overload;
procedure Writeln(const aText: RemObjects.Elements.RTL.String); overload;
procedure Writeln(const aText: DelphiString); overload;
procedure Writeln(params aParts: TArgList); overload;
procedure Writeln(const aFile: TTextFile; const aParts: TArgList); overload;
procedure Write(params aParts: TArgList); overload;

function Format(const aFormat: RemObjects.Elements.RTL.String; const aArgs: TArgList): RemObjects.Elements.RTL.String;
function FloatToStrF(aValue: Double; aFormat: TFloatFormat; aPrecision, aDigits: Integer;
  const aSettings: TFormatSettings): RemObjects.Elements.RTL.String;
function Sqr(aValue: Double): Double;
function Odd(aValue: Int64): Boolean;
function ParamCount: Integer;
function ParamStr(aIndex: Integer): RemObjects.Elements.RTL.String;
function Random(aRange: Integer): Integer; overload;
function Random: Double; overload;
function GetRandSeed: Integer;
procedure SetRandSeed(aValue: Integer);
property RandSeed: Integer read GetRandSeed write SetRandSeed;
procedure Val(const aText: RemObjects.Elements.RTL.String; var aValue: UInt64; var aCode: Integer);
function StringReplace(const aText, aOld, aNew: RemObjects.Elements.RTL.String; aFlags: TReplaceFlags): RemObjects.Elements.RTL.String;

implementation

class method TThread.GetTickCount64: UInt64;
begin
  result := UInt64(DateTime.UtcNow.Ticks div 10000);
end;

constructor Exception.Create(const aMessage: RemObjects.Elements.RTL.String);
begin
  inherited constructor(aMessage);
end;

class method Exception.CreateFmt(const aFormat: RemObjects.Elements.RTL.String; const aArgs: TArgList): Exception;
begin
  result := new Exception(Format(aFormat, aArgs));
end;

function IslandUpper(const aText: RemObjects.Elements.RTL.String): RemObjects.Elements.RTL.String;
begin
  if aText = nil then exit nil;
  var lSb := new StringBuilder;
  for i: Integer := 0 to aText.Length - 1 do
  begin
    var lC := ord(aText[i]);
    if ((lC >= $61) and (lC <= $7A)) or ((lC >= $E0) and (lC <= $FE) and (lC <> $F7)) then
      lC := lC - 32;
    lSb.Append(Char(lC));
  end;
  result := lSb.ToString;
end;

function IslandLower(const aText: RemObjects.Elements.RTL.String): RemObjects.Elements.RTL.String;
begin
  if aText = nil then exit nil;
  var lSb := new StringBuilder;
  for i: Integer := 0 to aText.Length - 1 do
  begin
    var lC := ord(aText[i]);
    if ((lC >= $41) and (lC <= $5A)) or ((lC >= $C0) and (lC <= $DE) and (lC <> $D7)) then
      lC := lC + 32;
    lSb.Append(Char(lC));
  end;
  result := lSb.ToString;
end;

function StrToFloat(const aText: DelphiString; const aSettings: TFormatSettings): Double;
begin
  result := RemObjects.Elements.RTL.Convert.ToDoubleInvariant(RemObjects.Elements.RTL.String(aText));
end;

procedure Halt(aCode: Integer);
begin
  RemObjects.Elements.System.Environment.Exit(aCode);
end;

procedure Writeln;
begin
  Console.WriteLine('');
end;

// Text of one Writeln/Write argument. A boxed DelphiString has no ToString in its
// vtable so it is recognized by type.
function PartText(aPart: Object): RemObjects.Elements.RTL.String;
begin
  if aPart = nil then exit '';
  result := aPart.ToString;
end;

procedure Writeln(const aText: RemObjects.Elements.RTL.String);
begin
  Console.WriteLine(aText);
end;

procedure Writeln(const aText: DelphiString);
begin
  Console.WriteLine(RemObjects.Elements.RTL.String(aText));
end;

procedure Writeln(params aParts: TArgList);
begin
  var lSb := new StringBuilder;
  for each lPart in aParts do
    lSb.Append(PartText(lPart));
  Console.WriteLine(lSb.ToString);
end;

procedure Writeln(const aFile: TTextFile; const aParts: TArgList);
begin
  Writeln(aParts);
end;

procedure Write(params aParts: TArgList);
begin
  var lSb := new StringBuilder;
  for each lPart in aParts do
    lSb.Append(PartText(lPart));
  Console.Write(lSb.ToString);
end;

// Boxed argument of Format -> number, through its text. `is` / `as` / GetType.Name on the
// boxed primitives crash inside this library (Elements 14.0.0.3165), and a plain cast
// such as NativeInt(aValue) reinterprets the object reference instead of unboxing.
function BoxedToInt64(aValue: Object): Int64;
begin
  result := 0;
  if aValue = nil then exit;
  var lText: DelphiString := aValue.ToString;
  var lSigned: Int64;
  var lUnsigned: UInt64;
  if TryStrToInt64(lText, out lSigned) then
    result := lSigned
  else if TryStrToUInt64(lText, out lUnsigned) then
    result := Int64(lUnsigned);
end;

function BoxedToDouble(aValue: Object): Double;
begin
  result := 0;
  if aValue = nil then exit;
  var lText: DelphiString := aValue.ToString;
  var lSigned: Int64;
  if TryStrToInt64(lText, out lSigned) then
    result := lSigned
  else
    result := RemObjects.Elements.RTL.Convert.ToDoubleInvariant(lText);
end;

function HexText(aValue: Int64): RemObjects.Elements.RTL.String;
begin
  var lBits := UInt64(aValue);
  result := '';
  repeat
    var lNibble := Integer(lBits and $F);
    result := Char(iif(lNibble < 10, ord('0') + lNibble, ord('A') + lNibble - 10)) + result;
    lBits := lBits shr 4;
  until lBits = 0;
end;

// Fixed notation with aDecimals places, rounded half away from zero.
function FixedText(aValue: Double; aDecimals: Integer): RemObjects.Elements.RTL.String;
begin
  var lNeg := aValue < 0;
  if lNeg then aValue := -aValue;
  var lScale: Int64 := 1;
  for i: Integer := 1 to aDecimals do
    lScale := lScale * 10;
  var lScaled := Int64(aValue * lScale + 0.5);
  result := (lScaled div lScale).ToString;
  if aDecimals > 0 then
  begin
    var lFrac := (lScaled mod lScale).ToString;
    while lFrac.Length < aDecimals do
      lFrac := '0' + lFrac;
    result := result + '.' + lFrac;
  end;
  if lNeg then result := '-' + result;
end;

function Pad(const aText: RemObjects.Elements.RTL.String; aWidth: Integer; aLeft: Boolean): RemObjects.Elements.RTL.String;
begin
  result := aText;
  while result.Length < aWidth do
    if aLeft then result := result + ' ' else result := ' ' + result;
end;

// Delphi's Format for the specifiers this repo uses: %d %s %x %f (and %F), with an
// optional '-', a width (or '*', taken from the arguments) and a precision.
function Format(const aFormat: RemObjects.Elements.RTL.String; const aArgs: TArgList): RemObjects.Elements.RTL.String;
begin
  var lSb := new StringBuilder;
  var lArg := 0;
  var i := 0;
  var n := aFormat.Length;
  while i < n do
  begin
    if aFormat[i] <> '%' then
    begin
      lSb.Append(aFormat[i]);
      inc(i);
      continue;
    end;
    inc(i);
    if i >= n then break;
    if aFormat[i] = '%' then
    begin
      lSb.Append('%');
      inc(i);
      continue;
    end;
    var lLeft := False;
    var lWidth := 0;
    var lPrec := -1;
    if aFormat[i] = '-' then
    begin
      lLeft := True;
      inc(i);
    end;
    if aFormat[i] = '*' then
    begin
      lWidth := Integer(BoxedToInt64(aArgs[lArg]));
      inc(lArg);
      inc(i);
    end
    else
      while (i < n) and (aFormat[i] >= '0') and (aFormat[i] <= '9') do
      begin
        lWidth := lWidth * 10 + (ord(aFormat[i]) - ord('0'));
        inc(i);
      end;
    if (i < n) and (aFormat[i] = '.') then
    begin
      inc(i);
      lPrec := 0;
      while (i < n) and (aFormat[i] >= '0') and (aFormat[i] <= '9') do
      begin
        lPrec := lPrec * 10 + (ord(aFormat[i]) - ord('0'));
        inc(i);
      end;
    end;
    var lSpec := aFormat[i];
    inc(i);
    var lText: RemObjects.Elements.RTL.String;
    case lSpec of
      'd', 'D': lText := BoxedToInt64(aArgs[lArg]).ToString;
      'x', 'X': lText := HexText(BoxedToInt64(aArgs[lArg]));
      'f', 'F': lText := FixedText(BoxedToDouble(aArgs[lArg]), iif(lPrec < 0, 2, lPrec));
    else
      lText := aArgs[lArg].ToString;
    end;
    inc(lArg);
    lSb.Append(Pad(lText, lWidth, lLeft));
  end;
  result := lSb.ToString;
end;

function FloatToStrF(aValue: Double; aFormat: TFloatFormat; aPrecision, aDigits: Integer;
  const aSettings: TFormatSettings): RemObjects.Elements.RTL.String;
begin
  result := FixedText(aValue, aDigits);
end;

function Sqr(aValue: Double): Double;
begin
  result := aValue * aValue;
end;

function Odd(aValue: Int64): Boolean;
begin
  result := (aValue and 1) <> 0;
end;

function ParamCount: Integer;
begin
  result := length(RemObjects.Elements.System.Environment.GetCommandLineArgs);
end;

function ParamStr(aIndex: Integer): RemObjects.Elements.RTL.String;
begin
  // Island's argument list omits argv[0], and Environment.GetCommandLine crashes, so
  // index 0 is reported as <cwd>/out/program (callers use it to find a data folder).
  if aIndex = 0 then
    result := Environment.CurrentDirectory + '/out/program'
  else
  begin
    var lArgs := RemObjects.Elements.System.Environment.GetCommandLineArgs;
    if aIndex - 1 < length(lArgs) then
      result := lArgs[aIndex - 1]
    else
      result := '';
  end;
end;

var
  GRandom: RemObjects.Elements.RTL.Random;
  GRandSeed: Integer := 0;

function Random(aRange: Integer): Integer;
begin
  if GRandom = nil then
    GRandom := new RemObjects.Elements.RTL.Random;
  result := GRandom.NextInt(aRange);
end;

function Random: Double;
begin
  if GRandom = nil then
    GRandom := new RemObjects.Elements.RTL.Random;
  result := GRandom.NextDouble;
end;

function GetRandSeed: Integer;
begin
  result := GRandSeed;
end;

procedure SetRandSeed(aValue: Integer);
begin
  GRandSeed := aValue;
  GRandom := new RemObjects.Elements.RTL.Random(aValue);
end;

procedure Val(const aText: RemObjects.Elements.RTL.String; var aValue: UInt64; var aCode: Integer);
begin
  aCode := 0;
  if not TryStrToUInt64(aText, out aValue) then
    aCode := 1;
end;

// Replaces every occurrence unless rfReplaceAll is absent, in which case only the
// first, as in Delphi.
function StringReplace(const aText, aOld, aNew: RemObjects.Elements.RTL.String; aFlags: TReplaceFlags): RemObjects.Elements.RTL.String;
begin
  if TReplaceFlag.rfReplaceAll in aFlags then
    result := aText.Replace(aOld, aNew)
  else
  begin
    var lPos := aText.IndexOf(aOld);
    if lPos < 0 then
      result := aText
    else
      result := aText.Substring(0, lPos) + aNew + aText.Substring(lPos + aOld.Length);
  end;
end;

{$ENDIF}

end.
