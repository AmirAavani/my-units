unit SortKVUnit;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, DelimitedReaderUnit, DelimitedWriterUnit, ProtoHelperUnit;

type
  { Function type for comparing two keys }
  TCompareKeyFunc = function(const KeyA, ValueA, KeyB, ValueB: rawbytestring): integer;

  { TSortingParams }

  TSortingParams = record
    Reader: TDelimitedByteReader;
    Writer: TDelimitedByteWriter;
    CompareKey: TCompareKeyFunc;
    ShardIndex: integer;
    RunPath: string;
    MaxRunBytes: int64;
    DeleteTempFiles: Boolean;
    RunStamp: string;
  end;

  {
    Sorter that handles raw bytes to avoid decoding/encoding overhead.
    Designed to be portable and agnostic of the threading model.
  }

  { TDelimitedSorter }

  TDelimitedSorter = class(TObject)
  private
  public
    { 
      Sorts all data provided by the Reader and writes it to the Writer.
      Expects the Writer to be configured for the target output.
    }
    class procedure Sort(Params: TSortingParams); static;
  end;

function CompareRawBytes(const KeyA, KeyB: rawbytestring): integer;

function KVRecordCompare(const KeyA, ValueA, KeyB, ValueB: rawbytestring): integer;

implementation

uses
  FileSystemUnit, PathHelperUnit, PatternUnit;

const
  DefaultMaxRunBytes = 256 * 1024 * 1024;
  LogEveryRecords = 1000000;

function SortNowStamp: string;
begin
  Result := FormatDateTime('yyyy-mm-dd hh:nn:ss', Now);
end;

function CompareRawBytes(const KeyA, KeyB: rawbytestring): integer;
var
  i, MinLen: integer;
begin
  MinLen := Length(KeyA);
  if Length(KeyB) < MinLen then
    MinLen := Length(KeyB);

  for i := 1 to MinLen do
  begin
    if KeyA[i] < KeyB[i] then Exit(-1);
    if KeyA[i] > KeyB[i] then Exit(1);
  end;
  Result := Length(KeyA) - Length(KeyB);
end;

function KVRecordCompare(const KeyA, ValueA, KeyB, ValueB: rawbytestring): integer;
var
  Res: integer;
begin
  Res := CompareRawBytes(KeyA, KeyB);
  if Res <> 0 then
    Exit(Res);
  Result := CompareRawBytes(ValueA, ValueB);
end;


type
  { Internal record to hold a key and the raw value bytes for sorting }
  TKVSorter = record
    Key: rawbytestring;
    Value: rawbytestring;
  end;

procedure QuickSortKV(var Arr: array of TKVSorter; L, R: integer;
  CmpKey: TCompareKeyFunc);
var
  LeftIt, RightIt, Cur, CmpRes: integer;
  Pivot: TKVSorter;
  Temp: TKVSorter;
begin
  if L >= R then Exit;

  LeftIt := L;
  Cur := L;
  RightIt := R;
  Pivot := Arr[L + (R - L) div 2];

  while Cur <= RightIt do
  begin
    CmpRes := CmpKey(Arr[Cur].Key, Arr[Cur].Value, Pivot.Key, Pivot.Value);
    if CmpRes < 0 then
    begin
      Temp := Arr[LeftIt];
      Arr[LeftIt] := Arr[Cur];
      Arr[Cur] := Temp;
      Inc(LeftIt);
      Inc(Cur);
    end
    else if CmpRes > 0 then
    begin
      Temp := Arr[Cur];
      Arr[Cur] := Arr[RightIt];
      Arr[RightIt] := Temp;
      Dec(RightIt);
    end
    else
      Inc(Cur);
  end;

  QuickSortKV(Arr, L, LeftIt - 1, CmpKey);
  QuickSortKV(Arr, RightIt + 1, R, CmpKey);
end;

procedure FlushRun(const RunDir: string; RunIndex: integer;
  Arr: array of TKVSorter; Count: integer; CmpKey: TCompareKeyFunc;
  AStamp: string);
var
  i: integer;
  W: TDelimitedByteWriter;
begin
  if Count <= 0 then
    Exit;

  QuickSortKV(Arr, 0, Count - 1, CmpKey);

  W := TDelimitedByteWriter.Create(
    JoinPath(RunDir, Format('run-%.6d@1', [RunIndex])), nil, AStamp);
  try
    for i := 0 to Count - 1 do
      W.WriteRawMessage(0, Arr[i].Key, Arr[i].Value);
  finally
    W.Free;
  end;
end;

procedure SortOneShard(Params: TSortingParams);
var
  RunDir: string;
  Key, Value: rawbytestring;
  Arr: array of TKVSorter;
  Cap, Idx, r, RunCount, Best: integer;
  RunBytes, MaxBytes, TotalRead, TotalMerged: int64;
  Readers: array of TDelimitedByteReader;
  Active: array of boolean;
  CurKey, CurVal: array of rawbytestring;
begin
  WriteLn(Format('%s Sorting %s shard %d', [SortNowStamp,
    Params.Reader.Pattern.BasePath, Params.ShardIndex]));
  Flush(Output);

  MaxBytes := Params.MaxRunBytes;
  if MaxBytes <= 0 then
    MaxBytes := DefaultMaxRunBytes;

  RunDir := JoinPath(Params.RunPath, IntToStr(Params.ShardIndex));
  FileSystemUnit.DeleteDirectoryTree(RunDir);
  MustCreateDir(RunDir);

  RunCount := 0;
  SetLength(Arr, 65536);
  Cap := 65536;
  Idx := 0;
  RunBytes := 0;
  TotalRead := 0;
  TotalMerged := 0;

  while Params.Reader.ReadRawMessageFromShard(Params.ShardIndex, Key, Value) do
  begin
    if Idx >= Cap then
    begin
      Cap := Cap * 2;
      SetLength(Arr, Cap);
    end;

    Arr[Idx].Key := Key;
    Arr[Idx].Value := Value;
    Inc(Idx);
    Inc(TotalRead);
    Inc(RunBytes, Length(Key) + Length(Value) + SizeOf(TKVSorter));

    if RunBytes >= MaxBytes then
    begin
      FlushRun(RunDir, RunCount, Arr, Idx, Params.CompareKey, Params.RunStamp);
      Inc(RunCount);
      Idx := 0;
      RunBytes := 0;
    end;

    if (TotalRead mod LogEveryRecords) = 0 then
    begin
      WriteLn(Format('%s %s:%d  -> read: %d record runs: %d',
        [SortNowStamp, Params.Reader.Pattern.BasePath, Params.ShardIndex,
        TotalRead, RunCount]));
      Flush(Output);
    end;
  end;

  FlushRun(RunDir, RunCount, Arr, Idx, Params.CompareKey, Params.RunStamp);
  if Idx > 0 then
    Inc(RunCount);

  if RunCount > 0 then
  begin
    SetLength(Readers, RunCount);
    SetLength(Active, RunCount);
    SetLength(CurKey, RunCount);
    SetLength(CurVal, RunCount);

    for r := 0 to RunCount - 1 do
    begin
      Readers[r] := TDelimitedByteReader.Create(TPattern.Create(
        JoinPath(RunDir, Format('run-%.6d@1', [r]))));
      Active[r] := Readers[r].ReadRawMessageFromShard(0, CurKey[r], CurVal[r]);
    end;

    while True do
    begin
      Best := -1;
      for r := 0 to RunCount - 1 do
        if Active[r] then
        begin
          if (Best < 0) or (Params.CompareKey(CurKey[r], CurVal[r],
          CurKey[Best], CurVal[Best]) < 0) then
            Best := r;
        end;

      if Best < 0 then
        Break;

      Params.Writer.WriteRawMessage(Params.ShardIndex,
        CurKey[Best], CurVal[Best]);

      Inc(TotalMerged);
      if (TotalMerged mod LogEveryRecords) = 0 then
      begin
        WriteLn(Format('%s   %s:%d -> merged: %d record',
          [SortNowStamp, Params.Reader.Pattern.BasePath, Params.ShardIndex,
          TotalMerged]));
        Flush(Output);
      end;

      Active[Best] :=
        Readers[Best].ReadRawMessageFromShard(0, CurKey[Best], CurVal[Best]);

      if (not Active[Best]) and Params.DeleteTempFiles then
      begin
        Readers[Best].Free;
        Readers[Best] := nil;
        FileSystemUnit.DeleteDirectoryTree(
          JoinPath(RunDir, Format('run-%.6d@1', [Best])));
      end;
    end;

    for r := 0 to RunCount - 1 do
      if Readers[r] <> nil then
        Readers[r].Free;
  end;

  FileSystemUnit.DeleteDirectoryTree(RunDir);
  SetLength(Arr, 0);
  WriteLn(Format('%s Sorting %s shard %d completed', [SortNowStamp,
    Params.Reader.Pattern.BasePath, Params.ShardIndex]));
  Flush(Output);
end;


class procedure TDelimitedSorter.Sort(Params: TSortingParams);
var
  ShardIndex: integer;
begin
  if Params.RunStamp = '' then
    Params.RunStamp := FormatDateTime('yyyymmddhhnnss', Now);

  if Params.ShardIndex <> -1 then
  begin
    SortOneShard(Params);
    Exit;

  end;

  for ShardIndex := 0 to Params.Reader.Shards.Count - 1 do
  begin
    Params.ShardIndex := ShardIndex;
    SortOneShard(Params);
  end;

end;

end.
