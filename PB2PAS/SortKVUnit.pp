unit SortKVUnit;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, DelimitedReaderUnit, DelimitedWriterUnit, ProtoHelperUnit;

type
  { Function type for comparing two keys }
  TCompareKeyFunc = function(const KeyA, KeyB: rawbytestring): integer;

  { TSortingParams }

  TSortingParams = record
    Reader: TDelimitedByteReader;
    Writer: TDelimitedByteWriter;
    CompareKey: TCompareKeyFunc;
    ShardIndex: integer;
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
implementation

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
    CmpRes := CmpKey(Arr[Cur].Key, Pivot.Key);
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

procedure SortOneShard(Params: TSortingParams);
var
  Sorters: array of array of TKVSorter;
  Counts: array[0..255] of integer;
  Caps: array[0..255] of integer;
  Key, Value: rawbytestring;
  i, j, bucketIdx: integer;
begin
  WriteLn('Sorting shard... Reader shards count: ', Params.Reader.Shards.Count);
  { Initialize buckets }
  FillChar(Counts, SizeOf(Counts), 0);
  SetLength(Sorters, 256);
  for i := 0 to 255 do
  begin
    Caps[i] := 1024;
    SetLength(Sorters[i], 1024);
  end;

  { Reset bucket counts for the new physical shard, but keep capacities }
  FillChar(Counts, SizeOf(Counts), 0);

  while Params.Reader.ReadRawMessageFromShard(Params.ShardIndex, Key, Value) do
  begin
    { Determine bucket based on the first byte of the key }
    if Length(Key) > 0 then
      bucketIdx := Ord(Key[1])
    else
      bucketIdx := 0;

    { Exponential growth for the specific bucket }
    if Counts[bucketIdx] >= Caps[bucketIdx] then
    begin
      Caps[bucketIdx] := Caps[bucketIdx] * 2;
      SetLength(Sorters[bucketIdx], Caps[bucketIdx]);
    end;

    Sorters[bucketIdx][Counts[bucketIdx]].Key := Key;
    Sorters[bucketIdx][Counts[bucketIdx]].Value := Value;
    Inc(Counts[bucketIdx]);
  end;

  { Sort and write each bucket in order }
  for i := 0 to 255 do
  begin
    if Counts[i] > 0 then
    begin
      SetLength(Sorters[i], Counts[i]);
      QuickSortKV(Sorters[i], 0, Counts[i] - 1, Params.CompareKey);
      for j := 0 to Counts[i] - 1 do
      begin
        { Since Writer is configured for this specific part, ShardIndex is 0 }
        Params.Writer.WriteRawMessage(Params.ShardIndex, Sorters[i][j].Key,
          Sorters[i][j].Value);
      end;
    end;
  end;

  WriteLn('Sorting shard completed.');
end;


class procedure TDelimitedSorter.Sort(Params: TSortingParams);
var
  ShardIndex: integer;
begin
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
