unit SortKVUnit;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, DelimitedReaderUnit, DelimitedWriterUnit, ProtoHelperUnit;

type
  { Function type for comparing two keys }
  TCompareKeyFunc = function(const KeyA, KeyB: rawbytestring): integer;

  { 
    Generic Sorter that handles any TBaseMessage type.
    Implemented as a class to maintain compatibility with objfpc mode.
  }

  { TDelimitedSorter }

  generic TDelimitedSorter<T: TBaseMessage> = class(TObject)
  private
  type
    TReader = specialize TDelimitedReader<T>;
    TWriter = specialize TDelimitedWriter<T>;
    { Internal record to hold a key and a pointer to the value }
    TKVSorter = record
      Key: rawbytestring;
      Value: T;
    end;

  public
    { 
      Sorts and writes data from a reader to a writer.
      Uses a pointer-based approach to remain generic across different TBaseMessage types.
    }
    class procedure Sort(Reader: TReader; Writer: TWriter;
      CompareKey: TCompareKeyFunc); static;
  end;

implementation

class procedure TDelimitedSorter.Sort(Reader: TReader; Writer: TWriter;
  CompareKey: TCompareKeyFunc);

  procedure QuickSortKV(var Arr: array of TKVSorter; L, R: integer;
    CompareKey: TCompareKeyFunc);
  var
    LeftIt, RightIt, Cur, CmpRes: integer;
    Pivot: TKVSorter;
    Temp: TKVSorter;
  begin
    while L < R do
    begin
      if R - L = 1 then
      begin
        if CompareKey(Arr[R].Key, Arr[L].Key) < 0 then
        begin
          Temp := Arr[L];
          Arr[L] := Arr[R];
          Arr[R] := Temp;
        end;
        Exit;
      end;

      Cur := L + (R - L) div 2;
      Pivot := Arr[Cur];

      LeftIt := L;
      Cur := L;
      RightIt := R;

      while Cur <= RightIt do
      begin
        CmpRes := CompareKey(Arr[Cur].Key, Pivot.Key);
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

      if (LeftIt - L) < (R - RightIt) then
      begin
        if L < LeftIt - 1 then
          QuickSortKV(Arr, L, LeftIt - 1, CompareKey);
        L := RightIt + 1;
      end
      else
      begin
        if RightIt + 1 < R then
          QuickSortKV(Arr, RightIt + 1, R, CompareKey);
        R := LeftIt - 1;
      end;
    end;
  end;

var
  Sorters: array of TKVSorter;
  Key: rawbytestring;
  Value: T;
  ShardIndex, Count, Capacity: integer;
  Ptr: ^TKVSorter;
  i: integer;
begin
  Count := 0;
  Capacity := 0;

  for ShardIndex := 0 to Reader.Shards.Count - 1 do
  begin
    Value := T.Create;
    while Reader.ReadMessageFromShard(ShardIndex, Key, Value) do
    begin
      if Count >= Capacity then
      begin
        if Capacity = 0 then Capacity := 1024
        else
          Capacity := Capacity * 2;
        SetLength(Sorters, Capacity);
      end;

      Sorters[Count].Key := Key;
      Sorters[Count].Value := Value;
      Inc(Count);
      Value := T.Create;
    end;
    Value.Free;

    if Count = 0 then
      Continue;

    SetLength(Sorters, Count);
    QuickSortKV(Sorters, 0, Count - 1, CompareKey);

    Ptr := Pointer(Sorters);
    for i := 0 to Count - 1 do
    begin
      Writer.WriteMessage(Ptr^.Key, Ptr^.Value);
      Ptr^.Value.Free;
      Inc(Ptr);

    end;

    SetLength(Sorters, 0);
  end;
end;

end.
