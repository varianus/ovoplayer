{
This file is part of OvoTag
Copyright (C) 2011 Marco Caselli

OvoTag is free software; you can redistribute it and/or
modify it under the terms of the GNU General Public License
as published by the Free Software Foundation; either version 2
of the License, or (at your option) any later version.

This program is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
GNU General Public License for more details.

You should have received a copy of the GNU General Public License
along with this program; if not, write to the Free Software
Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA  02110-1301, USA.

}
{$I ovotag.inc}
unit file_wma;

interface

uses
  Classes,  SysUtils, AudioTag, basetag, tag_wma, LazLoggerBase;

const
  WMAFileMask: string = '*.wma;';

type
  TObjectHeader = packed record
    ObjectID: TGuid;
    ObjectSize: QWord;
  end;

  TWMAHeader = packed record
    ObjectHeader: TObjectHeader;
    ObjectCount: DWord;
    Reserved: word;
  end;

  TWMAFileProperty = packed record
    FileHeader: TObjectHeader;
    CreationDate: Qword;
    DataPacketsCount: QWORD;
    PlayDuration: QWORD;
    SendDuration: QWORD;
    Preroll: QWORD;
    Flags: DWORD;
    MinDataPacketSize: DWORD;
    MaxDataPacketSize: DWORD;
    MaxBitrate: DWORD;
  end;

  TWMAAudioProperty = packed record
    CodecID: word;
    Channels: word;
    Samples: DWORD;
    BytePerSecond: DWORD;
    BlockAlignment: word;
    BitsPerSamples: word;
    CodecDataSize: word;
  end;

  TWMAStreamProperty = packed record
    //  StreamHeader : TObjectHeader;
    StreamType: TGuid;
    ErrorCorrectionType: TGuid;
    TimeOffset: QWORD;
    DataLength: DWORD;
    ErrorCorrectionLength: DWORD;
    Flags: word;
    Reserved: DWORD;
    AudioProperty: TWMAAudioProperty;
  end;

  TWMAContentDescription = packed record
    //   StreamHeader : TObjectHeader;
    TitleLength: word;
    AuthorLength: word;
    CopyrightLength: word;
    DescriptionLength: word;
    RatingLength: word;
  end;
  { TWMAReader }

  TWMAReader = class(TTagReader)
  private
    fTags: TWmaTags;
    fDuration: int64;
    fBitRate: integer;
//    fBPM: integer;
    fChannels: integer;
    fSampling: integer;
    fChannelMode: string;
    fObjectCount: integer;
    fHaveContentDescription: boolean;
    fHaveExtendedDescription: boolean;
    procedure ImportContentDescription(AStream: TStream;
      ContentDescription: TWMAContentDescription);
  protected
    function GetTags: TTags; override;
    function GetDuration: int64; override;
    function DumpInfo: TMediaProperty; override;
  public
    function isUpdateable: boolean; override;
    function LoadFromFile(AFileName: Tfilename): boolean; override;
    function SaveToFile(AFileName: Tfilename): boolean; override;
  end;

implementation
uses CommonFunctions;
const

  WMA_HEADER_ID: TGUID = '{75B22630-668E-11CF-A6D9-00AA0062CE6C}';
  WMA_CONTENT_DESCRIPTION: TGUID = '{75B22633-668E-11CF-A6D9-00AA0062CE6C}';
  WMA_EXTENDED_CONTENT_DESCRIPTION: TGUID = '{D2D0A440-E307-11D2-97F0-00A0C95EA850}';
  WMA_FILE_PROPERTIES: TGUID = '{8CABDCA1-A947-11CF-8EE4-00C00C205365}';
  WMA_STREAM_PROPERTIES: TGUID = '{B7DC0791-A9B7-11CF-8EE6-00C00C205365}';

{ TWMAReader }

function TWMAReader.GetTags: TTags;
begin
  Result := fTags;
end;

function TWMAReader.GetDuration: int64;
begin
  Result := fDuration;
end;

function TWMAReader.DumpInfo: TMediaProperty;
begin
  Result := inherited DumpInfo;
  Result.BitRate:= fBitRate;
  Result.Sampling:= fSampling;
  Result.ChannelMode:= fChannelMode;
end;

function TWMAReader.isUpdateable: boolean;
begin
  Result := Assigned(fTags);
end;

procedure TWMAReader.ImportContentDescription(AStream: TStream;
  ContentDescription: TWMAContentDescription);
var
  tmpValue: array of char;
  Frame: TWMAFrame;
begin

  if ContentDescription.TitleLength > 0 then
  begin
    if fTags.FramesByID['Title'] = nil then
    begin
      SetLength(tmpValue, ContentDescription.TitleLength);
      Frame := TWMAFrame.Create('Title');
      Frame.DataType := 0;
      AStream.Read(tmpValue[0], ContentDescription.TitleLength);
      Frame.CopyBuffer(tmpValue[0], ContentDescription.TitleLength);
      fTags.Add(Frame);
    end
    else
      AStream.Seek(ContentDescription.TitleLength, soFromCurrent);
  end;

  if ContentDescription.AuthorLength > 0 then
  begin
    if fTags.FramesByID['Author'] = nil then
    begin
      SetLength(tmpValue, ContentDescription.AuthorLength);
      Frame := TWMAFrame.Create('Author');
      Frame.DataType := 0;
      AStream.Read(tmpValue[0], ContentDescription.AuthorLength);
      Frame.CopyBuffer(tmpValue[0], ContentDescription.AuthorLength);
      fTags.Add(Frame);
    end
    else
      AStream.Seek(ContentDescription.AuthorLength, soFromCurrent);
  end;

  if ContentDescription.CopyrightLength > 0 then
    AStream.Seek(ContentDescription.CopyrightLength, soFromCurrent);

  if ContentDescription.DescriptionLength > 0 then
  begin
    if fTags.FramesByID['WM/DESCRIPTION'] = nil then
      begin
        SetLength(tmpValue, ContentDescription.DescriptionLength);
        Frame := TWMAFrame.Create('WM/DESCRIPTION');
        Frame.DataType := 0;
        AStream.Read(tmpValue[0], ContentDescription.DescriptionLength);
        Frame.CopyBuffer(tmpValue[0], ContentDescription.DescriptionLength);
        fTags.Add(Frame);
      end
    else
      AStream.Seek(ContentDescription.DescriptionLength, soFromCurrent);
  end;

  if ContentDescription.RatingLength > 0 then
    AStream.Seek(ContentDescription.RatingLength, soFromCurrent);

  SetLength(tmpValue, 0);
end;

function TWMAReader.LoadFromFile(AFileName: Tfilename): boolean;
var
  fStream: TBaseStreamReader;
  Header: TWMaHeader;
  SubObjHeader: TObjectHeader;
  FileProperty: TWMAFileProperty;
  StreamProperty: TWMAStreamProperty;
  ContentDescription: TWMAContentDescription;
  HeaderSize: QWord;
  BodySize, NextSubPos: Int64;
  HeaderBuf: array of byte;
  MemStream: TReadOnlyMemoryStream;
  ObjCount: DWord;
  i: integer;
begin
  Result := inherited LoadFromFile(AFileName);

  fStream := nil;
  MemStream := nil;
  try
    fStream := TBaseStreamReader.Create(fileName, fmOpenRead or fmShareDenyNone);
    if fStream.Size < SizeOf(Header) then
      Exit;

    fStream.ReadBuffer(Header, SizeOf(Header));
    if not IsEqualGUID(Header.ObjectHeader.ObjectID, WMA_HEADER_ID) then
      Exit;

    HeaderSize := LEtoN(Header.ObjectHeader.ObjectSize);
    if (HeaderSize < SizeOf(Header)) or (HeaderSize > QWord(fStream.Size)) then
      Exit;

    ObjCount := LEtoN(Header.ObjectCount);
    fTags := TWMATags.Create;
    fObjectCount := ObjCount;
    fHaveContentDescription := False;
    fHaveExtendedDescription := False;

    BodySize := Int64(HeaderSize) - SizeOf(Header);
    if BodySize <= 0 then
      Exit;

    SetLength(HeaderBuf, BodySize);
    fStream.ReadBuffer(HeaderBuf[0], BodySize);
    MemStream := TReadOnlyMemoryStream.Create(@HeaderBuf[0], BodySize);

    for i := 0 to integer(ObjCount) - 1 do
    begin
      if MemStream.Position + SizeOf(SubObjHeader) > MemStream.Size then
        Break;
      MemStream.ReadBuffer(SubObjHeader, SizeOf(SubObjHeader));
      SubObjHeader.ObjectSize := LEtoN(SubObjHeader.ObjectSize);
      if (SubObjHeader.ObjectSize < SizeOf(SubObjHeader)) or
         (SubObjHeader.ObjectSize - SizeOf(SubObjHeader) > QWord(MemStream.Size - MemStream.Position)) then
        Break;
      NextSubPos := MemStream.Position + Int64(SubObjHeader.ObjectSize - SizeOf(SubObjHeader));

      if IsEqualGUID(SubObjHeader.ObjectID, WMA_CONTENT_DESCRIPTION) then
      begin
        if MemStream.Position + SizeOf(TWMAContentDescription) <= NextSubPos then
        begin
          MemStream.ReadBuffer(ContentDescription, SizeOf(TWMAContentDescription));
          ImportContentDescription(MemStream, ContentDescription);
          fHaveContentDescription := True;
        end;
      end
      else if IsEqualGUID(SubObjHeader.ObjectID, WMA_FILE_PROPERTIES) then
      begin
        if MemStream.Position + SizeOf(TWMAFileProperty) <= NextSubPos then
        begin
          MemStream.ReadBuffer(FileProperty, SizeOf(TWMAFileProperty));
          fDuration := (FileProperty.PlayDuration div 10000) - FileProperty.Preroll;
        end;
      end
      else if IsEqualGUID(SubObjHeader.ObjectID, WMA_STREAM_PROPERTIES) then
      begin
        if MemStream.Position + SizeOf(TWMAStreamProperty) <= NextSubPos then
        begin
          MemStream.ReadBuffer(StreamProperty, SizeOf(TWMAStreamProperty));
          fChannels := StreamProperty.AudioProperty.Channels;
          fChannelMode := DecodeChannelNumber(fChannels);
          fSampling := StreamProperty.AudioProperty.Samples;
          fBitRate := (StreamProperty.AudioProperty.BytePerSecond * 8) div 1000;
        end;
      end
      else if IsEqualGUID(SubObjHeader.ObjectID, WMA_EXTENDED_CONTENT_DESCRIPTION) then
      begin
        fHaveExtendedDescription := True;
        fTags.ReadFromStream(MemStream);
      end;

      MemStream.Seek(NextSubPos, soFromBeginning);
    end;

  finally
    MemStream.Free;
    SetLength(HeaderBuf, 0);
    fStream.Free;
  end;
  Result := (Tags <> nil) and (tags.Count > 0);

end;

function TWMAReader.SaveToFile(AFileName: Tfilename): boolean;
var
  SourceStream: TBaseStreamReader;
  DestStream: TBaseStreamReader;
  MemoryStream: TMemoryStream;
  Header: TWMaHeader;
  SubObjHeader: TObjectHeader;
  NewSize, DestFileSize, DestFileSizeLE: QWord;
  fOrigCount, WrittenObjectCount: DWord;
  FilePropFileSizeOffset: int64;
  WroteExtended: boolean;
  SameFile: boolean;
  TargetWriteName, BackupFile: Tfilename;
  i: integer;
begin
  Result := False;
  if (not Assigned(fTags)) or (FileName = '') or (not FileExists(FileName)) then
    Exit;

  inherited SaveToFile(AFileName);
  SameFile := ExpandFileName(AFileName) = ExpandFileName(FileName);
  if SameFile then
    TargetWriteName := ChangeFileExt(AFileName, '.~.' + ExtractFileExt(AFileName))
  else
    TargetWriteName := AFileName;

  SourceStream := nil;
  DestStream := nil;
  MemoryStream := nil;
  try
    try
      SourceStream := TBaseStreamReader.Create(FileName, fmOpenRead or fmShareDenyNone);
      if SourceStream.Size < SizeOf(Header) then
        Exit;

      SourceStream.ReadBuffer(Header, SizeOf(Header));
      if not IsEqualGUID(Header.ObjectHeader.ObjectID, WMA_HEADER_ID) then
        Exit;

      fOrigCount := LEtoN(Header.ObjectCount);
      NewSize := LEtoN(Header.ObjectHeader.ObjectSize);
      WrittenObjectCount := 0;
      WroteExtended := False;
      FilePropFileSizeOffset := -1;

      DestStream := TBaseStreamReader.Create(TargetWriteName, fmCreate or fmOpenReadWrite or fmShareDenyNone);
      DestStream.WriteBuffer(Header, SizeOf(Header));

      i := 0;
      while i < integer(fOrigCount) do
      begin
        if SourceStream.Position + SizeOf(SubObjHeader) > SourceStream.Size then
          Exit;
        SourceStream.ReadBuffer(SubObjHeader, SizeOf(SubObjHeader));
        SubObjHeader.ObjectSize := LEtoN(SubObjHeader.ObjectSize);
        if (SubObjHeader.ObjectSize < SizeOf(SubObjHeader)) or
           (SubObjHeader.ObjectSize - SizeOf(SubObjHeader) > QWord(SourceStream.Size - SourceStream.Position)) then
          Exit;

        if IsEqualGUID(SubObjHeader.ObjectID, WMA_CONTENT_DESCRIPTION) then
        begin
          SourceStream.Seek(SubObjHeader.ObjectSize - SizeOf(SubObjHeader), soFromCurrent);
          NewSize := NewSize - SubObjHeader.ObjectSize;
        end
        else if IsEqualGUID(SubObjHeader.ObjectID, WMA_EXTENDED_CONTENT_DESCRIPTION) then
        begin
          MemoryStream := TMemoryStream.Create;
          try
            SourceStream.Seek(SubObjHeader.ObjectSize - SizeOf(SubObjHeader), soFromCurrent);
            fTags.WriteToStream(MemoryStream);
            MemoryStream.Position := 0;
            NewSize := NewSize - SubObjHeader.ObjectSize + QWord(MemoryStream.Size) + SizeOf(SubObjHeader);
            SubObjHeader.ObjectSize := NtoLE(QWord(MemoryStream.Size) + SizeOf(SubObjHeader));
            DestStream.WriteBuffer(SubObjHeader, SizeOf(SubObjHeader));
            if MemoryStream.Size > 0 then
              DestStream.CopyFrom(MemoryStream, MemoryStream.Size);
          finally
            FreeAndNil(MemoryStream);
          end;
          WroteExtended := True;
          Inc(WrittenObjectCount);
        end
        else
        begin
          DestStream.WriteBuffer(SubObjHeader, SizeOf(SubObjHeader));
          if IsEqualGUID(SubObjHeader.ObjectID, WMA_FILE_PROPERTIES) and
             (SubObjHeader.ObjectSize >= SizeOf(SubObjHeader) + 24) then
            FilePropFileSizeOffset := DestStream.Position + 16;
          if SubObjHeader.ObjectSize > SizeOf(SubObjHeader) then
            DestStream.CopyFrom(SourceStream, SubObjHeader.ObjectSize - SizeOf(SubObjHeader));
          Inc(WrittenObjectCount);
        end;
        Inc(i);
      end;

      if not WroteExtended then
      begin
        MemoryStream := TMemoryStream.Create;
        try
          fTags.WriteToStream(MemoryStream);
          MemoryStream.Position := 0;
          SubObjHeader.ObjectID := WMA_EXTENDED_CONTENT_DESCRIPTION;
          NewSize := NewSize + QWord(MemoryStream.Size) + SizeOf(SubObjHeader);
          SubObjHeader.ObjectSize := NtoLE(QWord(MemoryStream.Size) + SizeOf(SubObjHeader));
          DestStream.WriteBuffer(SubObjHeader, SizeOf(SubObjHeader));
          if MemoryStream.Size > 0 then
            DestStream.CopyFrom(MemoryStream, MemoryStream.Size);
        finally
          FreeAndNil(MemoryStream);
        end;
        Inc(WrittenObjectCount);
      end;

      if SourceStream.Size > SourceStream.Position then
        DestStream.CopyFrom(SourceStream, SourceStream.Size - SourceStream.Position);

      DestFileSize := QWord(DestStream.Size);
      if FilePropFileSizeOffset > 0 then
      begin
        DestStream.Seek(FilePropFileSizeOffset, soFromBeginning);
        DestFileSizeLE := NtoLE(DestFileSize);
        DestStream.WriteBuffer(DestFileSizeLE, SizeOf(DestFileSizeLE));
      end;

      DestStream.Seek(0, soFromBeginning);
      Header.ObjectHeader.ObjectSize := NtoLE(NewSize);
      Header.ObjectCount := NtoLE(WrittenObjectCount);
      DestStream.WriteBuffer(Header, SizeOf(Header));
      Result := True;
    except
      Result := False;
    end;
  finally
    MemoryStream.Free;
    SourceStream.Free;
    DestStream.Free;
  end;

  if not Result then
  begin
    if SameFile and FileExists(TargetWriteName) then
      DeleteFile(TargetWriteName);
    Exit;
  end;

  if SameFile then
  begin
    BackupFile := AFileName + '.~bak';
    if FileExists(BackupFile) then
      DeleteFile(BackupFile);
    if not RenameFile(AFileName, BackupFile) then
    begin
      DeleteFile(TargetWriteName);
      Result := False;
      Exit;
    end;
    if RenameFile(TargetWriteName, AFileName) then
      DeleteFile(BackupFile)
    else
    begin
      RenameFile(BackupFile, AFileName);
      DeleteFile(TargetWriteName);
      Result := False;
    end;
  end;
end;

initialization
  RegisterTagReader(WMAFileMask, TWMAReader);
end.
