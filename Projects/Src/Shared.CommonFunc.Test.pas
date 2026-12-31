unit Shared.CommonFunc.Test;

{
  Inno Setup
  Copyright (C) 1997-2026 Jordan Russell
  Portions by Martijn Laan
  For conditions of distribution and use, see LICENSE.TXT.

  Test unit for Shared.CommonFunc

  Runs a self-test if DEBUG is defined
}

interface

procedure SharedCommonFuncRunTests;

implementation

uses
  Winapi.Windows, System.SysUtils, System.UITypes, Shared.CommonFunc;

{$C+}

procedure SharedCommonFuncRunTests;

  procedure TestRemoveEmbeddedColorProfileFromBitmap(const FileType: Word;
    const HeaderSize, ColorSpaceType: DWORD; const SizeDecrease: Integer;
    const ExpectChange: Boolean);
  begin
    var BitmapFile: TBytes;
    SetLength(BitmapFile, SizeOf(TBitmapFileHeader) + SizeOf(TBitmapV5Header));
    PBitmapFileHeader(@BitmapFile[0]).bfType := FileType;
    const Header = PBitmapV5Header(@BitmapFile[SizeOf(TBitmapFileHeader)]);
    Header.bV5Size := HeaderSize;
    Header.bV5CSType := ColorSpaceType;
    Header.bV5ProfileData := $25BF4;
    Header.bV5ProfileSize := 596;
    RemoveEmbeddedColorProfileFromBitmap(@BitmapFile[0], Length(BitmapFile) - SizeDecrease);
    if ExpectChange then begin
      Assert(Header.bV5CSType = $73524742); { LCS_sRGB }
      Assert(Header.bV5ProfileData = 0);
      Assert(Header.bV5ProfileSize = 0);
    end else begin
      Assert(Header.bV5CSType = ColorSpaceType);
      Assert(Header.bV5ProfileData = $25BF4);
      Assert(Header.bV5ProfileSize = 596);
    end;
  end;

begin
  { AddQuotes: only adds quotes when there is a space and the string is not
    already quoted }
  Assert(AddQuotes('') = '');
  Assert(AddQuotes('foo') = 'foo');
  Assert(AddQuotes('foo bar') = '"foo bar"');
  Assert(AddQuotes('"foo bar"') = '"foo bar"');
  Assert(AddQuotes('  foo bar  ') = '"foo bar"');
  { Mismatched quotes (only one side) still get wrapped }
  Assert(AddQuotes('"foo bar') = '"' + '"foo bar' + '"');
  Assert(AddQuotes('foo bar"') = '"' + 'foo bar"' + '"');
  { Embedded quote isn't escaped or treated as a boundary quote }
  Assert(AddQuotes('a"b c') = '"a"b c"');

  { RemoveQuotes: strips matching/unmatched leading and trailing quotes }
  Assert(RemoveQuotes('') = '');
  Assert(RemoveQuotes('foo') = 'foo');
  Assert(RemoveQuotes('"foo"') = 'foo');
  Assert(RemoveQuotes('""foo""') = 'foo');
  Assert(RemoveQuotes('"foo') = 'foo');
  Assert(RemoveQuotes('foo"') = 'foo');
  Assert(RemoveQuotes('"') = '');
  Assert(RemoveQuotes('""') = '');
  { Only boundary quote runs are stripped; embedded quotes survive }
  Assert(RemoveQuotes('"foo"bar"') = 'foo"bar');

  { StringChange / StringChangeEx: returns count and rewrites in place;
    advances past the replacement (no overlap with ToStr); a zero-length
    FromStr is a no-op }
  var S: String;
  S := 'aaa';
  Assert(StringChange(S, 'a', 'b') = 3);
  Assert(S = 'bbb');
  S := 'foofoofoo';
  Assert(StringChange(S, 'foo', 'bar') = 3);
  Assert(S = 'barbarbar');

  { Overlap: with FromStr='aa' and ToStr='b', 'aaa' becomes 'ba' }
  S := 'aaa';
  Assert(StringChange(S, 'aa', 'b') = 1);
  Assert(S = 'ba');

  { Empty FromStr is a no-op, same if no matches }
  S := 'foo';
  Assert(StringChange(S, '', 'X') = 0);
  Assert(S = 'foo');
  Assert(StringChange(S, 'xyz', 'abc') = 0);
  Assert(S = 'foo');

  { ToStr longer than FromStr (string grows) }
  S := 'a.b.c';
  Assert(StringChange(S, '.', '...') = 2);
  Assert(S = 'a...b...c');

  { Binary-safe: an embedded #0 in S, FromStr, or ToStr is handled like any
    other character }
  S := 'a'#0'b'#0'c';
  Assert(StringChange(S, #0, '-') = 2);
  Assert(S = 'a-b-c');
  S := 'x'#0'y'#0'z';
  Assert(StringChange(S, #0'y', 'Q') = 1);
  Assert(S = 'xQ'#0'z');
  S := 'ab';
  Assert(StringChange(S, 'a', 'p'#0'q') = 1);
  Assert(S = 'p'#0'qb');

  { ExtractStr: returns the first non-empty element, trimmed, and removes it
    from S along with the separator; '' when nothing is left }
  S := 'a.bmp,b.bmp';
  Assert(ExtractStr(S, ',') = 'a.bmp');
  Assert(S = 'b.bmp');
  Assert(ExtractStr(S, ',') = 'b.bmp');
  Assert(S = '');
  Assert(ExtractStr(S, ',') = '');
  Assert(S = '');

  { Elements are trimmed and empty elements are skipped }
  S := ' a , ,, b ';
  Assert(ExtractStr(S, ',') = 'a');
  Assert(S = ',, b');
  Assert(ExtractStr(S, ',') = 'b');
  Assert(S = '');

  { ConvertPercentStr: each '%hh' decodes to the matching byte }
  S := 'a%20b%41%42%43';
  Assert(ConvertPercentStr(S));
  Assert(S = 'a bABC');

  S := 'no percents here';
  Assert(ConvertPercentStr(S));
  Assert(S = 'no percents here');

  { Truncated escape (less than 2 hex digits after '%') fails }
  S := 'a%2';
  Assert(not ConvertPercentStr(S));
  S := 'a%';
  Assert(not ConvertPercentStr(S));

  { Non-hex digits after '%' fail }
  S := 'a%XYb';
  Assert(not ConvertPercentStr(S));

  { ConvertConstPercentStr: '%' inside braces is left alone, but '%' outside
    is decoded as usual }
  S := '{const%20}%20x';
  Assert(ConvertConstPercentStr(S));
  Assert(S = '{const%20} x');

  { '{{' at the start of an embedded constant is consumed by SkipPastConst }
  S := '{{not-a-const}%20';
  Assert(ConvertConstPercentStr(S));
  Assert(S = '{{not-a-const} ');

  { Nested constants are skipped as a unit, so a percent escape inside remains
    literal while one after the constant is decoded }
  S := '{outer{%21}}%21';
  Assert(ConvertConstPercentStr(S));
  Assert(S = '{outer{%21}}!');

  { Unclosed brace fails }
  S := '{open';
  Assert(not ConvertConstPercentStr(S));

  { Bad percent escape outside braces still fails }
  S := '{good}%X';
  Assert(not ConvertConstPercentStr(S));

  { ConstPos: skips chars inside Inno Setup constants }
  Assert(ConstPos(',', '') = 0);
  Assert(ConstPos(',', 'no comma here') = 0);
  Assert(ConstPos(',', 'a,b') = 2);
  Assert(ConstPos(',', '{a,b}') = 0);   { the only ',' is inside braces }
  Assert(ConstPos(',', 'a{b,c}d,e') = 8);
  { An unclosed brace only hides following characters; a match before it is
    still found }
  Assert(ConstPos(';', 'a;{open') = 2);
  Assert(ConstPos(';', 'a{open;') = 0);

  (* SkipPastConst: returns the index past the matching '}' *)
  Assert(SkipPastConst('a{b}c', 2) = 5);
  Assert(SkipPastConst('a{}b', 2) = 4);
  Assert(SkipPastConst('a{b{c}d}e', 2) = 9);
  { Unclosed brace returns 0 }
  Assert(SkipPastConst('a{bc', 2) = 0);
  Assert(SkipPastConst('a{{b', 2) = 4);
  { A '{{' inside an already-open constant is skipped }
  Assert(SkipPastConst('{a{{b}', 1) = 7);
  { Start at end-of-string returns 0 }
  Assert(SkipPastConst('a{', 2) = 0);

  { RemoveAccelChar: '&' is stripped, '&&' collapses to a single '&', a
    trailing '&' is stripped }
  Assert(RemoveAccelChar('') = '');
  Assert(RemoveAccelChar('File') = 'File');
  Assert(RemoveAccelChar('F&ile') = 'File');
  Assert(RemoveAccelChar('File&') = 'File');
  Assert(RemoveAccelChar('a&&b') = 'a&b');
  Assert(RemoveAccelChar('&&') = '&');
  Assert(RemoveAccelChar('&a&b&c') = 'abc');

  { RemoveAccelChar Far East: real far east captions append the access key as
    "(&X)"; the whole group is removed }
  Assert(RemoveAccelChar('ファイル(&F)') = 'ファイル');
  Assert(RemoveAccelChar('新規(&N)...') = '新規...');
  Assert(RemoveAccelChar('ファイル(&F):') = 'ファイル:');
  { The "(&A)" access key is removed but the genuine "(ANSI または UTF-8)"
    parenthetical is kept }
  Assert(RemoveAccelChar('自動(&A) (ANSI または UTF-8)') = '自動 (ANSI または UTF-8)');
  { A space in front of the group (used by for example older Chinese Traditional
    translations) is removed too }
  Assert(RemoveAccelChar('瀏覽 (&R)...') = '瀏覽...');
  Assert(RemoveAccelChar('是 (&Y)') = '是');
  { When RemoveParenthesizedAccessKeys=False is passed, only '&' is removed }
  Assert(RemoveAccelChar('新規(&N)...', False) = '新規(N)...');
  { Parenthesized access key removal must not disturb adjacent access keys }
  Assert(RemoveAccelChar('&(&A)') = '(A)');
  Assert(RemoveAccelChar('& (&A)') = ' ');
  Assert(RemoveAccelChar('& (&A)(&B)') = ' ');
  Assert(RemoveAccelChar('Test(&A)&&') = 'Test&');
  Assert(RemoveAccelChar('Test(&A)&B') = 'TestB');
  Assert(RemoveAccelChar('(&&)') = '(&)');

  { AddPeriod: adds '.' only when the last character isn't sentence-terminating
    or a control character; idempotent on already-terminated strings }
  Assert(AddPeriod('') = '');
  Assert(AddPeriod('Hello') = 'Hello.');
  Assert(AddPeriod('Hello.') = 'Hello.');
  Assert(AddPeriod('Hello!') = 'Hello!');
  Assert(AddPeriod('Hello?') = 'Hello?');
  Assert(AddPeriod('Hello'#$3002) = 'Hello'#$3002);
  Assert(AddPeriod('ลองอีกครั้ง') = 'ลองอีกครั้ง');
  Assert(AddPeriod('Hello ') = 'Hello .');
  Assert(AddPeriod('"Hello"') = '"Hello".');
  Assert(AddPeriod('(Hello)') = '(Hello).');
  Assert(AddPeriod('Hello'#13#10) = 'Hello'#13#10);

  { IsWildcard: only the last path component is checked, so '?' or '*' in a
    drive prefix like '\\?\' must not register }
  Assert(not IsWildcard(''));
  Assert(not IsWildcard('foo'));
  Assert(IsWildcard('*.txt'));
  Assert(IsWildcard('foo?'));
  Assert(IsWildcard('foo*'));
  Assert(not IsWildcard('\\?\C:\Windows'));
  Assert(IsWildcard('\\?\C:\Win*'));

  { WildcardMatch: '?' matches exactly one character, '*' matches any run
    (including empty); a literal must match exactly }
  Assert(WildcardMatch('', ''));
  Assert(not WildcardMatch('a', ''));
  Assert(WildcardMatch('foo', 'foo'));
  Assert(not WildcardMatch('foo', 'bar'));
  Assert(not WildcardMatch('foo', 'fo'));
  Assert(not WildcardMatch('fo', 'foo'));
  Assert(WildcardMatch('foo', '*'));
  Assert(WildcardMatch('', '*'));
  Assert(WildcardMatch('foo', 'f*'));
  Assert(WildcardMatch('foo', '*o'));
  Assert(WildcardMatch('foo', 'f*o'));
  Assert(not WildcardMatch('foo', 'f*p')); { recursive '*' search exhausts }
  Assert(WildcardMatch('abcdef', 'a*d*f'));
  Assert(WildcardMatch('fo', 'f*o')); { '*' can match empty }
  Assert(WildcardMatch('foo', '**')); { consecutive '*' act as one }
  Assert(WildcardMatch('foo', '?oo'));
  Assert(WildcardMatch('foo', 'f?o'));
  Assert(not WildcardMatch('fo', '?oo'));
  Assert(not WildcardMatch('foo', '????'));
  { '*.*' requires a literal dot to be present }
  Assert(WildcardMatch('file.txt', '*.*'));
  Assert(not WildcardMatch('file', '*.*'));

  { Non-consecutive '*': recursive backtracking on longer text }
  const LongA = StringOfChar('a', 100);
  Assert(WildcardMatch(PChar(LongA + 'b'), '*b'));
  Assert(not WildcardMatch(PChar(LongA), '*b'));
  Assert(WildcardMatch('the quick brown fox jumps over', '*brown*over'));
  Assert(not WildcardMatch('the quick brown fox jumps over', '*brown*under'));
  Assert(WildcardMatch('abcdefghij', '*c*f*j'));
  Assert(not WildcardMatch('abcdefghij', '*c*f*k'));

  { TryStrToBoolean: case-insensitive yes/no/true/false plus '0'/'1';
    BoolResult must be left untouched on failure }
  var BoolResult: Boolean;
  BoolResult := False;
  Assert(TryStrToBoolean('1', BoolResult) and BoolResult);
  BoolResult := False;
  Assert(TryStrToBoolean('yes', BoolResult) and BoolResult);
  BoolResult := False;
  Assert(TryStrToBoolean('YES', BoolResult) and BoolResult);
  BoolResult := False;
  Assert(TryStrToBoolean('true', BoolResult) and BoolResult);
  BoolResult := True;
  Assert(TryStrToBoolean('0', BoolResult) and not BoolResult);
  BoolResult := True;
  Assert(TryStrToBoolean('no', BoolResult) and not BoolResult);
  BoolResult := True;
  Assert(TryStrToBoolean('false', BoolResult) and not BoolResult);

  { Unrecognised values: function returns False and BoolResult is preserved }
  BoolResult := True;
  Assert(not TryStrToBoolean('', BoolResult));
  Assert(BoolResult);
  Assert(not TryStrToBoolean('2', BoolResult));
  Assert(BoolResult);
  BoolResult := False;
  Assert(not TryStrToBoolean('', BoolResult));
  Assert(not BoolResult);

  { TryStrToDWord: accepts both the signed and the unsigned range; a negative
    value wraps around }
  var DW: DWORD;
  Assert(TryStrToDWord('2147483647', DW) and (DW = $7FFFFFFF));
  Assert(TryStrToDWord('2147483648', DW) and (DW = $80000000));
  Assert(TryStrToDWord('4294967295', DW) and (DW = $FFFFFFFF));
  Assert(TryStrToDWord('$FFFFFFFF', DW) and (DW = $FFFFFFFF));
  Assert(TryStrToDWord('-1', DW) and (DW = $FFFFFFFF));
  Assert(TryStrToDWord('-2147483648', DW) and (DW = $80000000));
  Assert(not TryStrToDWord('4294967296', DW));
  Assert(not TryStrToDWord('-2147483649', DW));
  Assert(not TryStrToDWord('1x', DW));
  { Like StrToInt, a negative hexadecimal value wraps around at 32 bits, but
    not at 64 bits }
  Assert(TryStrToDWord('-$FFFFFFFF', DW) and (DW = 1));
  Assert(not TryStrToDWord('-$FFFFFFFFFFFFFFFF', DW));

  { TryStrToQWord: same as TryStrToDWord, but 64-bit }
  var QW: UInt64;
  Assert(TryStrToQWord('9223372036854775807', QW) and (QW = UInt64(High(Int64))));
  Assert(TryStrToQWord('9223372036854775808', QW) and (QW = UInt64(1) shl 63));
  Assert(TryStrToQWord('18446744073709551615', QW) and (QW = High(UInt64)));
  Assert(TryStrToQWord('$FFFFFFFFFFFFFFFF', QW) and (QW = High(UInt64)));
  Assert(TryStrToQWord('-1', QW) and (QW = High(UInt64)));
  Assert(TryStrToQWord('-9223372036854775808', QW) and (QW = UInt64(1) shl 63));
  Assert(not TryStrToQWord('18446744073709551616', QW));
  Assert(not TryStrToQWord('-9223372036854775809', QW));
  Assert(not TryStrToQWord('1x', QW));
  Assert(TryStrToQWord('-$FFFFFFFFFFFFFFFF', QW) and (QW = 1));

  { CompareUInt64: ordering across the full UInt64 range, including values
    with the high bit set }
  Assert(CompareUInt64(0, 0) = 0);
  Assert(CompareUInt64(5, 5) = 0);
  Assert(CompareUInt64(5, 4) = 1);
  Assert(CompareUInt64(4, 5) = -1);
  Assert(CompareUInt64(UInt64(1) shl 63, 1) = 1);
  Assert(CompareUInt64(1, UInt64(1) shl 63) = -1);
  Assert(CompareUInt64(High(UInt64), 0) = 1);
  Assert(CompareUInt64(0, High(UInt64)) = -1);
  Assert(CompareUInt64(High(UInt64), High(UInt64)) = 0);

  { HighLowToInt64 / HighLowToUInt64: pack two UInt32s into a 64-bit value;
    Int64 reinterprets the same bit pattern as signed }
  Assert(HighLowToInt64(0, 0) = 0);
  Assert(HighLowToInt64(0, 1) = 1);
  Assert(HighLowToInt64(0, $FFFFFFFF) = $FFFFFFFF);
  Assert(HighLowToInt64(1, 0) = Int64($100000000));
  { Both halves all-ones: as Int64 this is -1, as UInt64 it is the maximum }
  Assert(HighLowToInt64($FFFFFFFF, $FFFFFFFF) = -1);
  Assert(HighLowToUInt64(0, 0) = 0);
  Assert(HighLowToUInt64(0, $FFFFFFFF) = $FFFFFFFF);
  Assert(HighLowToUInt64(1, 0) = UInt64($100000000));
  Assert(HighLowToUInt64($FFFFFFFF, $FFFFFFFF) = High(UInt64));

  { FileTimeToUInt64: same packing as HighLowToUInt64 }
  var FileTime: TFileTime;
  FileTime.dwLowDateTime := 0;
  FileTime.dwHighDateTime := 0;
  Assert(FileTimeToUInt64(FileTime) = 0);
  FileTime.dwLowDateTime := $00000002;
  FileTime.dwHighDateTime := $00000001;
  Assert(FileTimeToUInt64(FileTime) = UInt64($100000002));
  FileTime.dwLowDateTime := $FFFFFFFF;
  FileTime.dwHighDateTime := $FFFFFFFF;
  Assert(FileTimeToUInt64(FileTime) = High(UInt64));

  { Small conversion helpers used in logging, registry view selection, and
    buffer sizing. These tests pin exact mapping and boundary semantics. }
  Assert(BitsFrom64BitBoolean(False) = 32);
  Assert(BitsFrom64BitBoolean(True) = 64);

  Assert(RegViewFrom64BitBoolean(False) = rv32Bit);
  Assert(RegViewFrom64BitBoolean(True) = rv64Bit);

  Assert(IntMax(5, 3) = 5);
  Assert(IntMax(3, 5) = 5);
  Assert(IntMax(-5, -3) = -3);
  Assert(IntMax(MaxInt, -MaxInt) = MaxInt);

  { AdjustLength: True if the original buffer was strictly larger than Res
    (i.e. the API filled less than the buffer); False if it was equal or
    smaller. Either way, S is resized to Res. }
  S := 'abcdef';
  Assert(AdjustLength(S, 3));
  Assert(S = 'abc');

  S := 'abc';
  Assert(not AdjustLength(S, 3));    { Res = Length: not strictly larger }
  Assert(Length(S) = 3);

  S := 'abc';
  Assert(not AdjustLength(S, 10));   { Res > Length: buffer was too small }
  Assert(Length(S) = 10);

  { TFileTimeHelper: HasTime returns True if at least one half is non-zero;
    Clear zeroes both halves }
  FileTime.dwLowDateTime := 0;
  FileTime.dwHighDateTime := 0;
  Assert(not FileTime.HasTime);
  FileTime.dwLowDateTime := 1;
  Assert(FileTime.HasTime);
  FileTime.Clear;
  Assert(not FileTime.HasTime);
  Assert(FileTime.dwLowDateTime = 0);
  Assert(FileTime.dwHighDateTime = 0);
  FileTime.dwHighDateTime := 1;
  Assert(FileTime.HasTime);
  FileTime.Clear;
  Assert(not FileTime.HasTime);

  { PerformFileOperationWithRetries: Op succeeds immediately }
  var OpCount := 0;
  var FailingCount := 0;
  var FailedCount := 0;
  var TestOp: TFileOperationFunc :=
    function(out LastError: Cardinal): Boolean
    begin
      Inc(OpCount);
      LastError := 0;
      Exit(True);
    end;
  var TestFailing: TFileOperationFailingProc :=
    procedure(const LastError: Cardinal)
    begin
      Inc(FailingCount);
    end;
  var TestFailed: TFileOperationFailedProc :=
    procedure(const LastError: Cardinal; var TryOnceMore: Boolean)
    begin
      Inc(FailedCount);
    end;
  Assert(PerformFileOperationWithRetries(2, False, TestOp, TestFailing, TestFailed));
  Assert(OpCount = 1);
  Assert(FailingCount = 0);
  Assert(FailedCount = 0);

  { PerformFileOperationWithRetries: retryable error, succeeds on retry }
  OpCount := 0;
  FailingCount := 0;
  FailedCount := 0;
  TestOp :=
    function(out LastError: Cardinal): Boolean
    begin
      Inc(OpCount);
      if OpCount < 2 then begin
        LastError := ERROR_SHARING_VIOLATION;
        Exit(False);
      end;
      LastError := 0;
      Exit(True);
    end;
  Assert(PerformFileOperationWithRetries(2, False, TestOp, TestFailing, TestFailed));
  Assert(OpCount = 2);
  Assert(FailingCount = 1);
  Assert(FailedCount = 0);

  { PerformFileOperationWithRetries: retryable error, exhausts all retries }
  OpCount := 0;
  FailingCount := 0;
  FailedCount := 0;
  TestOp :=
    function(out LastError: Cardinal): Boolean
    begin
      Inc(OpCount);
      LastError := ERROR_SHARING_VIOLATION;
      Exit(False);
    end;
  Assert(not PerformFileOperationWithRetries(2, False, TestOp, TestFailing, TestFailed));
  Assert(OpCount = 3);
  Assert(FailingCount = 2);
  Assert(FailedCount = 1);

  { PerformFileOperationWithRetries: non-retryable error goes to Failed }
  OpCount := 0;
  FailingCount := 0;
  FailedCount := 0;
  TestOp :=
    function(out LastError: Cardinal): Boolean
    begin
      Inc(OpCount);
      LastError := ERROR_FILE_NOT_FOUND;
      Exit(False);
    end;
  Assert(not PerformFileOperationWithRetries(2, False, TestOp, TestFailing, TestFailed));
  Assert(OpCount = 1);
  Assert(FailingCount = 0);
  Assert(FailedCount = 1);

  { PerformFileOperationWithRetries Ex: naStopAndSucceed path }
  OpCount := 0;
  var FailingExCount := 0;
  FailedCount := 0;
  TestOp :=
    function(out LastError: Cardinal): Boolean
    begin
      Inc(OpCount);
      LastError := ERROR_SHARING_VIOLATION;
      Exit(False);
    end;
  var TestFailingEx: TFileOperationFailingExProc :=
    procedure(const LastError: Cardinal; var RetriesLeft: Integer; var NextAction: TFileOperationFailingNextAction)
    begin
      Inc(FailingExCount);
      NextAction := naStopAndSucceed;
    end;
  Assert(PerformFileOperationWithRetries(2, False, TestOp, TestFailingEx, TestFailed));
  Assert(OpCount = 1);
  Assert(FailingExCount = 1);
  Assert(FailedCount = 0);

  { PerformFileOperationWithRetries: TryOnceMore path }
  OpCount := 0;
  FailingCount := 0;
  FailedCount := 0;
  TestOp :=
    function(out LastError: Cardinal): Boolean
    begin
      Inc(OpCount);
      if OpCount < 3 then begin
        LastError := ERROR_FILE_NOT_FOUND;
        Exit(False);
      end;
      LastError := 0;
      Exit(True);
    end;
  TestFailed :=
    procedure(const LastError: Cardinal; var TryOnceMore: Boolean)
    begin
      Inc(FailedCount);
      if FailedCount < 3 then
        TryOnceMore := True;
    end;
  Assert(PerformFileOperationWithRetries(0, False, TestOp, TestFailing, TestFailed));
  Assert(OpCount = 3);
  Assert(FailingCount = 0);
  Assert(FailedCount = 2);

  { PerformFileOperationWithRetries: AlsoRetryOnAlreadyExists makes
    ERROR_ALREADY_EXISTS retryable }
  OpCount := 0;
  FailingCount := 0;
  FailedCount := 0;
  TestOp :=
    function(out LastError: Cardinal): Boolean
    begin
      Inc(OpCount);
      if OpCount < 2 then begin
        LastError := ERROR_ALREADY_EXISTS;
        Exit(False);
      end;
      LastError := 0;
      Exit(True);
    end;
  TestFailed :=
    procedure(const LastError: Cardinal; var TryOnceMore: Boolean)
    begin
      Inc(FailedCount);
    end;
  Assert(PerformFileOperationWithRetries(2, True, TestOp, TestFailing, TestFailed));
  Assert(OpCount = 2);
  Assert(FailingCount = 1);
  Assert(FailedCount = 0);

  { NewTryStringToColor: accepts color names with and without the 'cl' prefix,
    ignoring case, and hexadecimal values in the '$' notation }
  var Color: TColor;
  Assert(NewTryStringToColor('clWhite', Color) and (Color = TColors.White));
  Assert(NewTryStringToColor('WHITE', Color) and (Color = TColors.White));
  Assert(NewTryStringToColor('none', Color) and (Color = TColors.SysNone));
  Assert(NewTryStringToColor('$0080ff', Color) and (Color = $0080ff));

  { NewTryStringToColor: knows the CSS colors the RTL gets wrong or misses }
  Assert(NewTryStringToColor('skyblue', Color) and (Color = TColors.Skyblue));
  Assert(NewTryStringToColor('rebeccapurple', Color) and (Color = $993366));

  {$IF RtlVersion >= 36.0}
  { NewTryStringToColor: accepts the web color names and the '#' notations,
    which need the Delphi 12 RTL }
  Assert(NewTryStringToColor('orange', Color) and (Color = TColors.Orange));
  Assert(NewTryStringToColor('#ff8000', Color) and (Color = $0080ff));
  Assert(NewTryStringToColor('#f80', Color) and (Color = $0088ff));
  {$ENDIF}

  {$IFDEF ISTESTTOOLPROJ}
  { NewTryStringToColor: rejects instead of raising on a value which isn't a
    color }
  Assert(not NewTryStringToColor('clNotAColor', Color));

  { NewTryStringToColor: rejects clDefault, by name and by value }
  Assert(not NewTryStringToColor('clDefault', Color));
  Assert(not NewTryStringToColor('$20000000', Color));
  {$ENDIF}

  { RemoveEmbeddedColorProfileFromBitmap: only changes a BMP file with a V5
    header and an embedded color profile }
  const BM: Word = $4D42;
  const PROFILE_EMBEDDED = $4D424544; { 'MBED' }
  TestRemoveEmbeddedColorProfileFromBitmap(BM, SizeOf(TBitmapV5Header), PROFILE_EMBEDDED, 0, True);
  TestRemoveEmbeddedColorProfileFromBitmap(BM, SizeOf(TBitmapV5Header), $4C494E4B { PROFILE_LINKED }, 0, False);
  TestRemoveEmbeddedColorProfileFromBitmap(BM, SizeOf(TBitmapV5Header), $73524742 { LCS_sRGB }, 0, False);
  TestRemoveEmbeddedColorProfileFromBitmap(BM, SizeOf(TBitmapV4Header), PROFILE_EMBEDDED, 0, False);
  TestRemoveEmbeddedColorProfileFromBitmap($4142 { 'BA' }, SizeOf(TBitmapV5Header), PROFILE_EMBEDDED, 0, False);
  { Too small for a V5 header }
  TestRemoveEmbeddedColorProfileFromBitmap(BM, SizeOf(TBitmapV5Header), PROFILE_EMBEDDED, 1, False);
end;

{$IFDEF DEBUG}
{$IFNDEF ISTESTTOOLPROJ}
initialization
  try
    SharedCommonFuncRunTests;
  except on E: Exception do
    begin
      MessageBox(0, PChar(E.Message), '', MB_OK);
      raise;
    end;
  end;
{$ENDIF}
{$ENDIF}

end.
