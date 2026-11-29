(*
  JSONデータをTIniFilesと同様に気軽に扱うための非ビジュアルコンポーネント
  Lazarus 3.6/FPC3.2.2以降

  1.20 2026/11/29 Iniフォルダー初期化の不具合を修正した
  1.10 2026/11/28 ユーザーアカウント名に日本語が含まれていると設定フォルダの
                  取得に失敗する不具合を修正した
  1.00 2025/07/13 初版

*)
unit jsonini;

{$mode delphi}
{$codepage utf8}

interface

uses
  Classes, SysUtils, Forms, dialogs, Windows, ShlObj, ActiveX, fpJSON, lazUTF8;

type
  TJDataPair = record
    Item,
    Value: string;
  end;
  TJDataPairs = array of TJDataPair;

  TJSONIni = class(TComponent)
  private
    FIniFolder, FFileName, FJText: string;
    FJData: TJSONData;
    FJObj: TJSONObject;
    procedure JSONInit;
    procedure SetIniFolder(Value: string);
    procedure SetFileName(Value: string);
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure Update;
    // TIniFiles準拠
    function ReadBool(const Section, Item: string; Default: boolean): boolean;
    procedure WriteBool(const Section, Item: string; Value: boolean);
    function ReadInt(const Section, Item: string; Default: integer): integer;
    procedure WriteInt(const Section, Item: string; Value: integer);
    function ReadStr(const Section, Item, Default: string): string;
    procedure WriteStr(const Section, Item, Value: string);
    function ReadFloat(const Section, Item: string; Default: extended): extended;
    procedure WriteFloat(const Section, Item: string; Value: extended);
    // JSONデータペア読み込み・書き込み
    procedure ReadJSONPair(const section: string; var DataPair: TJDataPairs);
    procedure WriteJSONPair(const section: string; const DataPair: TJDataPairs);
    // ウィンドウ位置・サイズ保存・復元関連
    procedure ReadWinPos(const Section, Item: string; var Value: TForm);
    procedure WriteWinPos(const Section, Item: string; Value: TForm);
    procedure ReadWinSize(const Section, Item: string; var Value: TForm);
    procedure WriteWinSize(const Section, Item: string; Value: TForm);
    procedure ReadWin(const Section, Item: string; var Value: TForm);
    procedure WriteWin(const Section, Item: string; Value: TForm);
  published
    property IniFolder: string read FIniFolder write SetIniFolder;
    property FileName: string read FFileName write SetFileName;
  end;

procedure Register;

implementation

{$R jsonini.res}

procedure Register;
begin
  RegisterComponents('MyCompo',[TJSONIni]);
end;


// Windowsの特殊フォルダを取得する
function GetSpecialFolder(const iFolder: DWORD): String;
var
  IDL: PItemIDList;
  r2: bool;
  sf: string;
begin
  sf := '';
  SHGetSpecialFolderLocation(Application.Handle, iFolder, IDL);
  try
    sf := StringOfChar(#0, MAX_PATH);
    r2 := SHGetPathFromIDListA(IDL, PChar(sf));
    if (IDL <> nil) and r2 then
    sf := Trim(sf);
  finally
    CoTaskMemFree(IDL);
  end;
  Result := WinCPToUTF8(sf);
end;

// JSONObjectを準備する
procedure TJSONIni.JSONInit;
var
  js: TStringList;
  fld, fnm, fpath: string;
  attr: integer;
begin
  // JSONファイル名を指定せずにCreateした場合はファイル名を準備する
  // 実行ファイルがあるフォルダが書き込み可能であればそのフォルダを
  // 書き込み不可(C:\Program Files等)であればAppData\Roamingフォルダ
  // を使用する
  if FFileName = '' then
  begin
    fld := ExtractFileDir(Application.ExeName);
    FIniFolder := fld;
    fnm := ChangeFileExt(ExtractFileName(Application.ExeName), '.json');
    attr := GetFileAttributes(PChar(fld));
    if (attr and 1) = 1 then  // フォルダがReadOnlyであればAPPDATAフォルダを取得する
    begin
      fld := GetSpecialFolder(CSIDL_APPDATA);
      if fld[UTF8Length(fld)] <> '\' then
        fld := fld + '\';
      fpath := fld + ChangeFileExt(ExtractFileName(Application.ExeName), '');
      if not DirectoryExists(fpath) then
        ForceDirectories(fpath);
		end else
      fpath := fld;
    FIniFolder := fpath;
		fpath := fpath + '\' + fnm;
  // JSONファイルを指定してCreateした
  end else
    fpath := FFileName;
  FFileName := fpath;
  // JSONファイルが存在していれば読み込む
  if FileExists(fpath) then
  begin
    js := TStringList.Create;
    try
      js.LoadFromFile(fpath, TEncoding.UTF8);
      FJText := js.Text;
    finally
      js.Free;
    end;
  // JSONファイルがなければルートデータを準備する
  end else begin
    FJText := '{'#13#10
           +  '    "JSONIni" : "' + fnm + '"'#13#10
           +  '}'#13#10;
  end;
  // JSONObject/JSONDataを準備する
  FJObj := TJSONObject(GetJSON(FJText));//TJSONObject.Create;
  FJData := FJObj;
end;

// JSONファイルの指定がない場合は実行ファイル名でJSONファイルを準備する
constructor TJSONIni.Create(AOwner:TComponent);
begin
  inherited Create(AOwner);

  SetFileName('');
end;

// 終了処理
destructor TJSONIni.Destroy;
begin
  Update;

  // FJObjはFJDataに紐づけられているのでFJDataを開放すれば
  // 動的生成したFJObj.Objectsと共に自動的に開放される模様
  if Assigned(FJData) then
    FJData.Free;

  inherited Destroy;
end;

procedure TJSONIni.SetIniFolder(Value: string);
begin
  FIniFolder := Value;
end;

procedure TJSONIni.SetFileName(Value: string);
begin
  FFileName := Value;

  JSONInit;
end;

// 現在のFJDataをファイルに書き出す
procedure TJSONIni.Update;
var
  js: TStringList;
begin
  if not FIleExists(FFileName) then
    Exit;

  js := TStringList.Create;
  try
    // FormatJSONでインデント整形されたテキストを取得する
    js.Text := FJData.FormatJSON;
    js.SaveToFile(FFileName, TEncoding.UTF8);
  finally
    js.Free;
  end;
end;

function TJSONIni.ReadBool(const Section, Item: string; Default: boolean): boolean;
var
  v, r: string;
begin
  // True/Falseを文字列で扱う
  if Default then v := 'TRUE' else v := 'FALSE';
  // SectonがなければSection名のノードを追加する
  if FJObj.Find(Section) = nil then
    FJObj.Add(Section, TJSONObject.Create);
  try
    // Itemが存在していればその値を取得する
    r := FJObj.Objects[Section].Strings[Item];
    if r = 'TRUE' then Result := True else Result := False;
  except
    // Itemがない場合はエラーとなるため新たにItemと値を追加しておく
    FJObj.Objects[Section].Add(Item, v);
    Result := Default;
  end;
end;

procedure TJSONIni.WriteBool(const Section, Item: string; Value: boolean);
var
  v: string;
begin
  // True/Falseを文字列で扱う
  if Value then v := 'TRUE' else v := 'FALSE';
  // SectonがなければSection名のノードを追加する
  if FJObj.Find(Section) = nil then
    FJObj.Add(Section, TJSONObject.Create);
  // ItemがなければSectionに追加する
  if FJObj.Objects[Section].Find(Item) = nil then
    FJObj.Objects[Section].Add(Item, v)
  // すでに存在している場合は値を書き換える
  else
    FJObj.Objects[Section].Strings[Item] := v;
end;

function TJSONIni.ReadInt(const Section, Item: string; Default: integer): integer;
begin
  if FJObj.Find(Section) = nil then
    FJObj.Add(Section, TJSONObject.Create);
  try
    Result := FJObj.Objects[Section].Integers[Item];
  except
    FJObj.Objects[Section].Add(Item, Default);
    Result := Default;
  end;
end;

procedure TJSONIni.WriteInt(const Section, Item: string; Value: integer);
begin
  if FJObj.Find(Section) = nil then
    FJObj.Add(Section, TJSONObject.Create);
  if FJObj.Objects[Section].Find(Item) = nil then
    FJObj.Objects[Section].Add(Item, Value)
  else
    FJObj.Objects[Section].Integers[Item] := Value;
end;

function TJSONIni.ReadStr(const Section, Item, Default: string): string;
begin
  if FJObj.Find(Section) = nil then
    FJObj.Add(Section, TJSONObject.Create);
  try
    Result := FJObj.Objects[Section].Strings[Item];
  except
    FJObj.Objects[Section].Add(Item, Default);
    Result := Default;
  end;
end;

procedure TJSONIni.WriteStr(const Section, Item, Value: string);
begin
  if FJObj.Find(Section) = nil then
    FJObj.Add(Section, TJSONObject.Create);
  if FJObj.Objects[Section].Find(Item) = nil then
    FJObj.Objects[Section].Add(Item, Value)
  else
    FJObj.Objects[Section].Strings[Item] := Value;
end;

function TJSONIni.ReadFloat(const Section, Item: string; Default: Extended): Extended;
begin
  if FJObj.Find(Section) = nil then
    FJObj.Add(Section, TJSONObject.Create);
  try
    Result := FJObj.Objects[Section].Floats[Item];
  except
    FJObj.Objects[Section].Add(Item, Default);
    Result := Default;
  end;
end;

procedure TJSONIni.WriteFloat(const Section, Item: string; Value: Extended);
begin
  if FJObj.Find(Section) = nil then
    FJObj.Add(Section, TJSONObject.Create);
  if FJObj.Objects[Section].Find(Item) = nil then
    FJObj.Objects[Section].Add(Item, Value)
  else
    FJObj.Objects[Section].Floats[Item] := Value;
end;

procedure TJSONIni.ReadJSONPair(const section: string; var DataPair: TJDataPairs);
var
  i, n: integer;
  item, value: string;
begin
  if FJObj.Find(section) = nil then
    SetLength(DataPair, 0)
  else begin
    n := FJObj.Objects[section].Count;
    SetLength(DataPair, n);
    for i := 0 to n - 1 do
    begin
      try
        item  := FJObj.Objects[section].Names[i];       // item名を取得
        value := FJObj.Objects[section].Strings[item];  // itemの値を取得
      except
        SetLength(DataPair, i);
        Exit;
      end;
      DataPair[i].Item  := item;
      DataPair[i].Value := value;
    end;
  end;
end;

procedure TJSONIni.WriteJSONPair(const section: string; const DataPair: TJDataPairs);
var
  i, n: integer;
  item, value: string;
begin
  // sectionがなければ作成、存在すれば一旦削除して作り直す
  if FJObj.Find(section) = nil then
    FJObj.Add(section, TJSONObject.Create)
  else begin
    FJObj.Delete(section);
    FJObj.Add(section, TJSONObject.Create)
  end;
  n := Length(DataPair);
  for i := 0 to n - 1 do
  begin
    item  := DataPair[i].Item;
    value := DataPair[i].Value;
    FJObj.Objects[section].Add(item, value);
  end;
end;

procedure TJSONIni.ReadWinPos(const Section, Item: string; var Value: TForm);
begin
  if FJObj.Find(Section) = nil then
    FJObj.Add(Section, TJSONObject.Create);
  try
    Value.Left := FJObj.Objects[Section].Integers[Item + '.Left'];
    Value.Top  := FJObj.Objects[Section].Integers[Item + '.Top'];
  except
    FJObj.Objects[Section].Add(Item + '.Left', Value.Left);
    FJObj.Objects[Section].Add(Item + '.Top',  Value.Top);
  end;
end;

procedure TJSONIni.WriteWinPos(const Section, Item: string; Value: TForm);
begin
  if FJObj.Find(Section) = nil then
    FJObj.Add(Section, TJSONObject.Create);
  if FJObj.Objects[Section].Find(Item + '.Left') = nil then
  begin
    FJObj.Objects[Section].Add(Item + '.Left', Value.Left);
    FJObj.Objects[Section].Add(Item + '.Top',  Value.Top);
  end else begin
    FJObj.Objects[Section].Integers[Item + '.Left'] := Value.Left;
    FJObj.Objects[Section].Integers[Item + '.Top']  := Value.Top;
  end;
end;

procedure TJSONIni.ReadWinSize(const Section, Item: string; var Value: TForm);
begin
  if FJObj.Find(Section) = nil then
    FJObj.Add(Section, TJSONObject.Create);
  try
    Value.Width  := FJObj.Objects[Section].Integers[Item + '.Width'];
    Value.Height := FJObj.Objects[Section].Integers[Item + '.Height'];
  except
    FJObj.Objects[Section].Add(Item + '.Width',  Value.Width);
    FJObj.Objects[Section].Add(Item + '.Height', Value.Height);
  end;
end;

procedure TJSONIni.WriteWinSize(const Section, Item: string; Value: TForm);
begin
  if FJObj.Find(Section) = nil then
    FJObj.Add(Section, TJSONObject.Create);
  if FJObj.Objects[Section].Find(Item + '.Width') = nil then
  begin
    FJObj.Objects[Section].Add(Item + '.Width',  Value.Width);
    FJObj.Objects[Section].Add(Item + '.Height', Value.Height);
  end else begin
    FJObj.Objects[Section].Integers[Item + '.Width']  := Value.Width;
    FJObj.Objects[Section].Integers[Item + '.Height'] := Value.Height;
  end;
end;

procedure TJSONIni.ReadWin(const Section, Item: string; var Value: TForm);
begin
  ReadWinPos(Section, Item, TForm(Value));
  ReadWinSize(Section, Item, TForm(Value));
end;

procedure TJSONIni.WriteWin(const Section, Item: string; Value: TForm);
begin
  WriteWinPos(Section, Item, Value);
  WriteWinSize(Section, Item, Value);
end;

end.
