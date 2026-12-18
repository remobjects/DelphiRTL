namespace RemObjects.Elements.RTL.Delphi;

interface

{$GLOBALS ON}

uses
  RemObjects.Elements.RTL;

const
  PathDelim  = {$IF WINDOWS} '\' {$ELSE} '/' {$ENDIF};
  DriveDelim = {$IF WINDOWS} ':' {$ELSE} ''  {$ENDIF};
  PathSep    = {$IF WINDOWS} ';' {$ELSE} ':' {$ENDIF};

function UpperCase(const S: DelphiString): DelphiString;
function UpperCase(const S: PlatformString): DelphiString; inline;
function UpperCase(const S: DelphiString; LocaleOptions: TLocaleOptions): DelphiString; inline;
function LowerCase(const S: DelphiString): DelphiString;
function LowerCase(const S: PlatformString): DelphiString; inline;
function LowerCase(const S: DelphiString; LocaleOptions: TLocaleOptions): DelphiString; inline;
function CompareStr(const S1, S2: DelphiString): Integer; inline;
function CompareStr(const S1, S2: PlatformString): Integer; inline;
function CompareStr(const S1, S2: DelphiString; LocaleOptions: TLocaleOptions): Integer;
function SameStr(const S1, S2: DelphiString): Boolean; inline;
function SameStr(const S1, S2: PlatformString): Boolean; inline;
function SameStr(const S1, S2: DelphiString; LocaleOptions: TLocaleOptions): Boolean;
function CompareText(const S1, S2: DelphiString): Integer;
function CompareText(const S1, S2: PlatformString): Integer; inline;
function CompareText(const S1, S2: DelphiString; LocaleOptions: TLocaleOptions): Integer;
function SameText(const S1, S2: DelphiString): Boolean; inline;
function SameText(const S1, S2: PlatformString): Boolean; inline;
function SameText(const S1, S2: DelphiString; LocaleOptions: TLocaleOptions): Boolean;
function AnsiUpperCase(const S: DelphiString): DelphiString; inline;
function AnsiLowerCase(const S: DelphiString): DelphiString; inline;
function AnsiCompareStr(const S1, S2: DelphiString): Integer; inline;
function AnsiSameStr(const S1, S2: DelphiString): Boolean; inline;
function AnsiCompareText(const S1, S2: DelphiString): Integer; inline;
function AnsiSameText(const S1, S2: DelphiString): Boolean; inline;
function AnsiStartsText(const ASubText, AText: DelphiString): Boolean; inline;
function Trim(const S: DelphiString): DelphiString;
function Trim(const S: PlatformString): DelphiString; inline;
function TrimLeft(const S: DelphiString): DelphiString;
function TrimLeft(const S: PlatformString): DelphiString; inline;
function TrimRight(const S: DelphiString): DelphiString;
function TrimRight(const S: PlatformString): DelphiString; inline;
function QuotedStr(const S: DelphiString): DelphiString;
function AnsiQuotedStr(const S: DelphiString; Quote: Char): DelphiString;
function AnsiDequotedStr(const S: DelphiString; aQuote: Char): DelphiString;
function IntToStr(Value: Integer): DelphiString;
function IntToStr(Value: Int64): DelphiString;
function UIntToStr(Value: Cardinal): DelphiString;
function UIntToStr(Value: UInt64): DelphiString;
function IntToHex(Value: Integer; Digits: Integer := sizeOf(Integer) * 2): DelphiString;
function IntToHex(Value: Int64; Digits: Integer := sizeOf(Int64) * 2): DelphiString;
{$IF NOT COOPER}
function IntToHex(Value: UInt64; Digits: Integer := sizeOf(UInt64) * 2): DelphiString;
{$ENDIF}
function StrToInt(const S: DelphiString): Integer;
function StrToIntDef(const S: DelphiString; aDefault: Integer): Integer;
function TryStrToInt(const S: DelphiString; out Value: Integer): Boolean;
function StrToInt64(const S: DelphiString): Int64;
function StrToInt64Def(const S: DelphiString; const aDefault: Int64): Int64;
function TryStrToInt64(const S: DelphiString; out Value: Int64): Boolean;
function StrToUInt64(const S: DelphiString): UInt64;
function StrToUInt64Def(const S: DelphiString; const aDefault: UInt64): UInt64;
function TryStrToUInt64(const S: DelphiString; out Value: UInt64): Boolean;
function StrToBool(const S: DelphiString): Boolean;
function StrToBoolDef(const S: DelphiString; const aDefault: Boolean): Boolean;
function TryStrToBool(const S: DelphiString; out Value: Boolean): Boolean;
function BoolToStr(B: Boolean; UseBoolStrs: Boolean := False): DelphiString;
function TryStrToFloat(const S: DelphiString; out Value: Double): Boolean;
function StrToFloat(const S: DelphiString): Double;
function StrToFloatDef(const S: DelphiString; const aDefault: Double): Double;

implementation

function UpperCase(const S: DelphiString): DelphiString;
begin
  var lTmp := new Char[S.Length];
  for i: Integer := 0 to S.Length - 1 do
  if S.Chars[i] in ['a'..'z'] then
    lTmp[i] := Char(Integer(S.Chars[i]) xor $0020)
  else
    lTmp[i] := S.Chars[i];
  result := DelphiString.&Create(lTmp);
end;

function UpperCase(const S: PlatformString): DelphiString;
begin
  result := UpperCase(DelphiString(S));
end;

function UpperCase(const S: DelphiString; LocaleOptions: TLocaleOptions): DelphiString;
begin
  if LocaleOptions = TLocaleOptions.loInvariantLocale then
    result := UpperCase(S)
  else
{$IF ISLAND}
    result := IslandUpper(S);
{$ELSE}
    result := S.ToUpper(TLanguages.UserDefaultLocale);
{$ENDIF}
end;

function LowerCase(const S: DelphiString): DelphiString;
begin
  var lTmp := new Char[S.Length];
  for i: Integer := 0 to S.Length - 1 do
  if S.Chars[i] in ['A'..'Z'] then
    lTmp[i] := Char(Integer(S.Chars[i]) or $0020)
  else
    lTmp[i] := S.Chars[i];
  result := DelphiString.&Create(lTmp);
end;

function LowerCase(const S: PlatformString): DelphiString;
begin
  result := LowerCase(DelphiString(S));
end;

function LowerCase(const S: DelphiString; LocaleOptions: TLocaleOptions): DelphiString;
begin
  if LocaleOptions = TLocaleOptions.loInvariantLocale then
    result := LowerCase(S)
  else
{$IF ISLAND}
    result := IslandLower(S);
{$ELSE}
    result := S.ToLower(TLanguages.UserDefaultLocale);
{$ENDIF}
end;

function CompareStr(const S1, S2: DelphiString): Integer;
begin
  result := DelphiString.CompareOrdinal(S1, S2);
end;

function CompareStr(const S1, S2: PlatformString): Integer;
begin
  result := DelphiString.CompareOrdinal(DelphiString(S1), DelphiString(S2));
end;

function CompareStr(const S1, S2: DelphiString; LocaleOptions: TLocaleOptions): Integer;
begin
  if LocaleOptions = TLocaleOptions.loInvariantLocale then
    result := CompareStr(S1, S2)
  else
    result := DelphiString.Compare(S1, S2, TLanguages.UserDefaultLocale);
end;

function SameStr(const S1, S2: DelphiString): Boolean;
begin
  result := DelphiString.Equals(S1, S2);
end;

function SameStr(const S1, S2: PlatformString): Boolean;
begin
  result := DelphiString.Equals(DelphiString(S1), DelphiString(S2));
end;

function SameStr(const S1, S2: DelphiString; LocaleOptions: TLocaleOptions): Boolean;
begin
  if LocaleOptions = TLocaleOptions.loInvariantLocale then
    result := SameStr(S1, S2)
  else
    result := DelphiString.Compare(S1, S2, TLanguages.UserDefaultLocale) = 0;
end;

function CompareText(const S1, S2: DelphiString): Integer;
begin
  result := DelphiString.CompareOrdinal(UpperCase(S1), UpperCase(S2));
end;

function CompareText(const S1, S2: PlatformString): Integer;
begin
  result := DelphiString.CompareOrdinal(UpperCase(DelphiString(S1)), UpperCase(DelphiString(S2)));
end;

function CompareText(const S1, S2: DelphiString; LocaleOptions: TLocaleOptions): Integer;
begin
  if LocaleOptions = TLocaleOptions.loInvariantLocale then
    result := CompareText(S1, S2)
  else
    result := DelphiString.Compare(S1, S2, true, TLanguages.UserDefaultLocale);
end;

function SameText(const S1, S2: DelphiString): Boolean;
begin
  result := CompareText(S1, S2) = 0;
end;

function SameText(const S1, S2: PlatformString): Boolean;
begin
  result := CompareText(DelphiString(S1), DelphiString(S2)) = 0;
end;

function SameText(const S1, S2: DelphiString; LocaleOptions: TLocaleOptions): Boolean;
begin
  if LocaleOptions = TLocaleOptions.loInvariantLocale then
    result := SameText(S1, S2)
  else
    result := DelphiString.Compare(S1, S2, true, TLanguages.UserDefaultLocale) = 0;
end;

function AnsiUpperCase(const S: DelphiString): DelphiString;
begin
{$IF ISLAND}
  result := IslandUpper(S);
{$ELSE}
  result := S.ToUpper;
{$ENDIF}
end;

function AnsiLowerCase(const S: DelphiString): DelphiString;
begin
{$IF ISLAND}
  result := IslandLower(S);
{$ELSE}
  result := S.ToLower;
{$ENDIF}
end;

function AnsiCompareStr(const S1, S2: DelphiString): Integer;
begin
  result := DelphiString.Compare(S1, S2, TLanguages.UserDefaultLocale);
end;

function AnsiSameStr(const S1, S2: DelphiString): Boolean;
begin
  result := DelphiString.Compare(S1, S2, TLanguages.UserDefaultLocale) = 0;
end;

function AnsiCompareText(const S1, S2: DelphiString): Integer;
begin
  result := DelphiString.Compare(S1, S2, true, TLanguages.UserDefaultLocale);
end;

function AnsiSameText(const S1, S2: DelphiString): Boolean;
begin
  result := DelphiString.Compare(S1, S2, true, TLanguages.UserDefaultLocale) = 0;
end;

function AnsiStartsText(const ASubText, AText: DelphiString): Boolean; inline;
begin
  result := AText.StartsWith(ASubText, true);
end;

function Trim(const S: DelphiString): DelphiString;
begin
  result := S.Trim;
end;

function Trim(const S: PlatformString): DelphiString;
begin
  result := DelphiString(S).Trim;
end;

function TrimLeft(const S: DelphiString): DelphiString;
begin
  result := S.TrimLeft;
end;

function TrimLeft(const S: PlatformString): DelphiString;
begin
  result := DelphiString(S).TrimLeft;
end;

function TrimRight(const S: DelphiString): DelphiString;
begin
  result := S.TrimRight;
end;

function TrimRight(const S: PlatformString): DelphiString;
begin
  result := DelphiString(S).TrimRight;
end;

function QuotedStr(const S: DelphiString): DelphiString;
begin
  result := S.QuotedString;
end;

function AnsiQuotedStr(const S: DelphiString; Quote: Char): DelphiString;
begin
  result := S.QuotedString(Quote);
end;

function AnsiDequotedStr(const S: DelphiString; aQuote: Char): DelphiString;
begin
  result := S.DeQuotedString(aQuote);
end;

function IntToStr(Value: Integer): DelphiString;
begin
  result := Convert.ToString(Value);
end;

function IntToStr(Value: Int64): DelphiString;
begin
  result := Convert.ToString(Value);
end;

function UIntToStr(Value: Cardinal): DelphiString;
begin
  result := Convert.ToString(Value);
end;

function UIntToStr(Value: UInt64): DelphiString;
begin
  result := Value.ToString;
end;

function IntToHex(Value: Integer; Digits: Integer): DelphiString;
begin
  result := Convert.ToHexString(Value, Digits);
end;

function IntToHex(Value: Int64; Digits: Integer): DelphiString;
begin
  result := Convert.ToHexString(Value, Digits);
end;

{$IF NOT COOPER}
function IntToHex(Value: UInt64; Digits: Integer := sizeOf(UInt64) * 2): DelphiString;
begin
  result := Convert.ToHexString(Value, Digits);
end;
{$ENDIF}

// Delphi's integer parsing: optional sign, then decimal digits, or `$` / `0x` followed by
// hex digits. Convert.ToInt64 does neither hex nor values above Int64.MaxValue, and the
// seeds, parameters and fixtures of prng-pascal use both. False when S is empty, has a
// stray character, or does not fit in 64 bits.
function ParseDelphiInteger(const S: DelphiString; out Magnitude: UInt64; out Negative: Boolean): Boolean;
begin
  Magnitude := 0;
  Negative := false;
  result := false;
  var lText: RemObjects.Elements.RTL.String := S;
  if lText = nil then exit;
  lText := lText.Trim;
  var i := 0;
  var n := lText.Length;
  if n = 0 then exit;
  if (lText[0] = '-') or (lText[0] = '+') then
  begin
    Negative := lText[0] = '-';
    inc(i);
  end;
  var lBase: UInt64 := 10;
  if (i < n) and (lText[i] = '$') then
  begin
    lBase := 16;
    inc(i);
  end
  else if (i + 1 < n) and (lText[i] = '0') and ((lText[i + 1] = 'x') or (lText[i + 1] = 'X')) then
  begin
    lBase := 16;
    inc(i, 2);
  end;
  if i >= n then exit;
  while i < n do
  begin
    var lC := ord(lText[i]);
    var lDigit: UInt64;
    if (lC >= ord('0')) and (lC <= ord('9')) then
      lDigit := lC - ord('0')
    else if (lBase = 16) and (lC >= ord('a')) and (lC <= ord('f')) then
      lDigit := lC - ord('a') + 10
    else if (lBase = 16) and (lC >= ord('A')) and (lC <= ord('F')) then
      lDigit := lC - ord('A') + 10
    else
      exit;
    if Magnitude > (High(UInt64) - lDigit) div lBase then exit;
    Magnitude := Magnitude * lBase + lDigit;
    inc(i);
  end;
  result := true;
end;

function TryDelphiInt64(const S: DelphiString; out Value: Int64): Boolean;
begin
  var lMagnitude: UInt64;
  var lNegative: Boolean;
  Value := 0;
  result := false;
  if not ParseDelphiInteger(S, out lMagnitude, out lNegative) then exit;
  if lNegative then
  begin
    if lMagnitude > UInt64($8000000000000000) then exit;
    Value := -Int64(lMagnitude);
  end
  else
  begin
    if lMagnitude > UInt64(High(Int64)) then exit;
    Value := Int64(lMagnitude);
  end;
  result := true;
end;

function BadInteger(const S: DelphiString): Exception;
begin
  result := new EConvertError('"' + String(S) + '" is not a valid integer value');
end;

function StrToInt(const S: DelphiString): Integer;
begin
  var lValue: Int64;
  if not TryDelphiInt64(S, out lValue) or (lValue < Low(Integer)) or (lValue > High(Integer)) then
    raise BadInteger(S);
  result := Integer(lValue);
end;

function StrToIntDef(const S: DelphiString; aDefault: Integer): Integer;
begin
  var lValue: Int64;
  if TryDelphiInt64(S, out lValue) and (lValue >= Low(Integer)) and (lValue <= High(Integer)) then
    result := Integer(lValue)
  else
    result := aDefault;
end;

function TryStrToInt(const S: DelphiString; out Value: Integer): Boolean;
begin
  var lValue: Int64;
  result := TryDelphiInt64(S, out lValue) and (lValue >= Low(Integer)) and (lValue <= High(Integer));
  if result then Value := Integer(lValue) else Value := 0;
end;

function StrToInt64(const S: DelphiString): Int64;
begin
  if not TryDelphiInt64(S, out result) then
    raise BadInteger(S);
end;

function StrToInt64Def(const S: DelphiString; const aDefault: Int64): Int64;
begin
  if not TryDelphiInt64(S, out result) then
    result := aDefault;
end;

function TryStrToInt64(const S: DelphiString; out Value: Int64): Boolean;
begin
  result := TryDelphiInt64(S, out Value);
end;

function TryStrToUInt64(const S: DelphiString; out Value: UInt64): Boolean;
begin
  var lNegative: Boolean;
  result := ParseDelphiInteger(S, out Value, out lNegative) and not lNegative;
  if not result then Value := 0;
end;

function StrToUInt64(const S: DelphiString): UInt64;
begin
  if not TryStrToUInt64(S, out result) then
    raise BadInteger(S);
end;

function StrToUInt64Def(const S: DelphiString; const aDefault: UInt64): UInt64;
begin
  if not TryStrToUInt64(S, out result) then
    result := aDefault;
end;

function StrToBool(const S: DelphiString): Boolean;
begin
  result := S.ToBoolean;
end;

function StrToBoolDef(const S: DelphiString; const aDefault: Boolean): Boolean;
begin
  try
    result := S.ToBoolean;

  except
    result := aDefault;
  end;
end;

function TryStrToBool(const S: DelphiString; out Value: Boolean): Boolean;
begin
  try
    Value := S.ToBoolean;
    result := true;

  except
    result := false;
  end;
end;

function BoolToStr(B: Boolean; UseBoolStrs: Boolean := False): DelphiString;
begin
  result := Convert.ToString(B);
end;

function TryStrToFloat(const S: DelphiString; out Value: Double): Boolean;
begin
  try
    Value := S.ToDouble;
    result := true;

  except
    result := false;
  end;
end;

function StrToFloat(const S: DelphiString): Double;
begin
  result := S.ToDouble;
end;

function StrToFloatDef(const S: DelphiString; const aDefault: Double): Double;
begin
  try
    result := S.ToDouble;
  except
    result := aDefault;
  end;
end;

end.