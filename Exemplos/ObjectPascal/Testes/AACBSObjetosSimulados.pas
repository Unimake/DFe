unit AACBSObjetosSimulados;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Variants, Windows, ActiveX, AACBSComum;

const
  BaseSintetica = '00000001';
  NIRetorno8 = BaseSintetica;
  NIRetorno14 = '00000001000001';
  TiqueteSintetico = 'TIQUETE-SINTETICO';
  ReciboPagamentos = '<retConsultarPagamentos><tiqueteSolicitacao>' + TiqueteSintetico +
    '</tiqueteSolicitacao><tEASegundos>-1</tEASegundos></retConsultarPagamentos>';
  ReciboRecolhimentos = '<retConsultarRecolhimentos><tiqueteSolicitacao>' + TiqueteSintetico +
    '</tiqueteSolicitacao><tEASegundos>7</tEASegundos></retConsultarRecolhimentos>';
  ChaveUm = '41261100000001000100550010000000011000000010';
  ChaveDois = '41261100000001000100550010000000021000000025';
  ReciboAdquirente = '<retGerarDarfAdquirente><tiqueteSolicitacao>TIQUETE-SINTETICO</tiqueteSolicitacao>' +
    '<tEASegundos>-1</tEASegundos></retGerarDarfAdquirente>';
  ReciboContribuinte = '<retGerarDarfContribuinte><tiqueteSolicitacao>TIQUETE-SINTETICO</tiqueteSolicitacao>' +
    '<tEASegundos>7</tEASegundos></retGerarDarfContribuinte>';
  ErroDarf = '<codigoErro>NEGADO-SINTETICO</codigoErro>' +
    '<dadosInvalidos><item><campo>cnpj</campo><mensagem>BASE-SINTETICA</mensagem></item></dadosInvalidos>';
  ArquivoDebitos = '<retBaixarArquivoRetorno><retArquivoDebitos><apuracao /></retArquivoDebitos></retBaixarArquivoRetorno>';
  ArquivoCreditos = '<retBaixarArquivoRetorno><retArquivoCreditos><apuracao /></retArquivoCreditos></retBaixarArquivoRetorno>';
  ArquivoAdquirente = '<retBaixarArquivoRetorno><retArquivoDarfAdquirente>' +
    '<tiqueteSolicitacao>TIQUETE-ORIGINAL</tiqueteSolicitacao><cdRetorno>0</cdRetorno>' +
    '<mensagem>DARF-ADQ-SINTETICO</mensagem></retArquivoDarfAdquirente></retBaixarArquivoRetorno>';
  ArquivoContribuinte = '<retBaixarArquivoRetorno><retArquivoDarfContribuinte>' +
    '<tiqueteSolicitacao>TIQUETE-ORIGINAL</tiqueteSolicitacao><cdRetorno>0</cdRetorno>' +
    '<mensagem>DARF-PCONT-SINTETICO</mensagem></retArquivoDarfContribuinte></retBaixarArquivoRetorno>';

type
  TChamada = record
    ProgID: WideString;
    Envio, Configuracao: OleVariant;
  end;
  TAdicao = record
    ProgID, Metodo, Valor: WideString;
    TipoValor: TVarType;
  end;

var
  Chamadas: array of TChamada;
  Adicoes: array of TAdicao;
  Cenario: string;
  CodigoOAuthRetornado: WideString = 'invalid_client';
  HttpOAuthRetornado: Integer = 400;
  Criacoes, Verificacoes, Falhas, LeiturasApuracao: Integer;

procedure Conferir(Condicao: Boolean; const Descricao: string);
function Texto(const Valor: OleVariant): WideString;
function Objeto(const ProgID: WideString): OleVariant;
function FabricaSimulada(const ProgID: WideString): OleVariant;
procedure Reiniciar(const NovoCenario: string = '');
function ContextoTeste: TContextoAACBS;
function ArquivoConsulta(const Familia, NIRetornado, Tiquete: WideString): WideString;

implementation

const
  Nomes: array[1..29] of string = ('ProgID', 'TipoDFe', 'TipoAmbiente',
    'HasProxy', 'ClientID', 'ClientSecret', 'Versao', 'Cnpj', 'TipoConsulta',
    'TiqueteSolicitacao', 'UrlRetorno', 'UrlAssinada', 'UrlAssinadaExpiraEmField',
    'HttpStatusCode', 'RetornoWSString', 'Result', 'Situacao', 'Error',
    'AccessToken', 'TokenType', 'ErrorDescription', 'ErrorUri', 'Executar',
    'GetApuracaoCount', 'OpcaoPagamento', 'Pa', 'ValorDarfParcialField',
    'AddChaveDFE', 'AddValorDarfParcial');

type
  TListaNomes = array[0..255] of PWideChar;
  PListaNomes = ^TListaNomes;
  TListaIDs = array[0..255] of Integer;
  PListaIDs = ^TListaIDs;
  TObjetoSimulado = class(TInterfacedObject, IDispatch)
  private
    FProgID: WideString;
    FValores: array[1..27] of OleVariant;
    function Responder(const Params: TDispParams; ExcepInfo: Pointer): HResult;
  public
    constructor Create(const ProgID: WideString);
    function GetTypeInfoCount(out Count: Integer): HResult; stdcall;
    function GetTypeInfo(Index, LocaleID: Integer; out TypeInfo): HResult; stdcall;
    function GetIDsOfNames(const IID: TGUID; Names: Pointer;
      NameCount, LocaleID: Integer; DispIDs: Pointer): HResult; stdcall;
    function Invoke(DispID: Integer; const IID: TGUID; LocaleID: Integer;
      Flags: Word; var Params; VarResult, ExcepInfo, ArgErr: Pointer): HResult; stdcall;
  end;

procedure Conferir(Condicao: Boolean; const Descricao: string);
begin
  Inc(Verificacoes);
  if not Condicao then
  begin
    Inc(Falhas);
    WriteLn('FALHOU: ', Descricao);
  end;
end;

function Texto(const Valor: OleVariant): WideString;
begin
  if VarIsEmpty(Valor) or VarIsNull(Valor) then Result := ''
  else Result := WideString(Valor);
end;

function Objeto(const ProgID: WideString): OleVariant;
begin
  Result := IDispatch(TObjetoSimulado.Create(ProgID));
end;

function FabricaSimulada(const ProgID: WideString): OleVariant;
begin
  Inc(Criacoes);
  if (Pos('Unimake.Business.DFe.', ProgID) <> 1) then
    raise Exception.Create('Objeto externo bloqueado no teste offline.');
  Result := Objeto(ProgID);
end;

function ComoDispatch(const Valor: OleVariant): OleVariant;
begin
  if VarType(Valor) = varUnknown then Result := IDispatch(IUnknown(Valor))
  else Result := Valor;
end;

constructor TObjetoSimulado.Create(const ProgID: WideString);
begin
  inherited Create;
  FProgID := ProgID;
  FValores[1] := ProgID;
end;

function TObjetoSimulado.GetTypeInfoCount(out Count: Integer): HResult; stdcall;
begin
  Count := 0;
  Result := S_OK;
end;

function TObjetoSimulado.GetTypeInfo(Index, LocaleID: Integer; out TypeInfo): HResult; stdcall;
begin
  Pointer(TypeInfo) := nil;
  Result := E_NOTIMPL;
end;

function TObjetoSimulado.GetIDsOfNames(const IID: TGUID; Names: Pointer;
  NameCount, LocaleID: Integer; DispIDs: Pointer): HResult; stdcall;
var
  I, J: Integer;
begin
  Result := S_OK;
  for I := 0 to NameCount - 1 do
  begin
    PListaIDs(DispIDs)^[I] := DISPID_UNKNOWN;
    for J := Low(Nomes) to High(Nomes) do
      if SameText(UTF8Encode(WideString(PListaNomes(Names)^[I])), Nomes[J]) then
        PListaIDs(DispIDs)^[I] := J;
    if PListaIDs(DispIDs)^[I] = DISPID_UNKNOWN then Result := DISP_E_UNKNOWNNAME;
  end;
end;

function ExcecaoSimulada(ExcepInfo: Pointer): HResult;
begin
  if ExcepInfo <> nil then
  begin
    PExcepInfo(ExcepInfo)^.Description := 'SENTINELA-EXCECAO-SINTETICA';
    PExcepInfo(ExcepInfo)^.scode := E_FAIL;
  end;
  Result := DISP_E_EXCEPTION;
end;

function ArquivoConsulta(const Familia, NIRetornado, Tiquete: WideString): WideString;
var
  Adquirente, Fornecedor: WideString;
begin
  if Familia = 'Pagamentos' then
    Adquirente := '<niAdquirente>' + NIRetorno14 + '</niAdquirente>'
  else
    Fornecedor := '<niFornecedor>' + NIRetorno14 + '</niFornecedor>';

  Result := '<retBaixarArquivoRetorno xmlns="http://www.unimake.com.br/dfe/aacbs" versao="1.00">' +
    '<retArquivo' + Familia + ' versao="1.00"><tiqueteSolicitacao>' + Tiquete +
    '</tiqueteSolicitacao><ni>' + NIRetornado + '</ni><niConsumidor>' + NIRetorno14 +
    '</niConsumidor><geradoEm>2028-02-29T23:59:59.123456799-03:00</geradoEm>' +
    '<apuracao><item><dataArrecadacao>2028-02-29</dataArrecadacao><pagamentos><item>' +
    '<numeroDARF>00000000000000001</numeroDARF><tipo>1</tipo>' + Adquirente +
    '<composicao><item><sequencial>1</sequencial><pa>02/2028</pa>' +
    '<vencimento>2028-03-20</vencimento>' + Fornecedor +
    '<principal>9.99</principal><multa>0</multa><juros>0.01</juros><total>10.00</total>' +
    '</item></composicao></item></pagamentos></item></apuracao>' +
    '</retArquivo' + Familia + '></retBaixarArquivoRetorno>';
end;

function TObjetoSimulado.Responder(const Params: TDispParams; ExcepInfo: Pointer): HResult;
var
  N: Integer;
  Retorno: OleVariant;
  NIRetornado, Tiquete, Operacao: WideString;
begin
  if Params.cArgs <> 2 then Exit(DISP_E_BADPARAMCOUNT);
  N := Length(Chamadas);
  SetLength(Chamadas, N + 1);
  Chamadas[N].ProgID := FProgID;
  Chamadas[N].Envio := ComoDispatch(POleVariant(@Params.rgvarg^[1])^);
  Chamadas[N].Configuracao := ComoDispatch(POleVariant(@Params.rgvarg^[0])^);
  Conferir(Texto(Chamadas[N].Envio.ProgID) =
    UTF8Decode(StringReplace(UTF8Encode(FProgID), '.Servicos.', '.Xml.', [])),
    'Modelo corresponde ao servico COM');
  Conferir(Texto(Chamadas[N].Envio.Versao) = '1.00', 'Contrato XML 1.00');
  if Cenario = 'falha' then Exit(ExcecaoSimulada(ExcepInfo));

  Retorno := Objeto('RETORNO-SINTETICO');
  Retorno.TiqueteSolicitacao := TiqueteSintetico;
  if (Cenario = 'ni8') or (Cenario = 'ni14') then
    Retorno.Situacao := 3
  else
    Retorno.Situacao := 2;
  Retorno.UrlAssinada := 'https://storage.example.test/a%2Fb?sig=TESTE%2F%3D&z=%2B&z=%20';
  Retorno.UrlAssinadaExpiraEmField := '2099-12-01T10:11:12.123456789-03:00';
  Retorno.Error := '';
  Retorno.AccessToken := 'SENTINELA-TOKEN';
  Retorno.TokenType := 'Bearer';
  FValores[14] := 200;
  FValores[15] := ArquivoCreditos;
  if FProgID = 'Unimake.Business.DFe.Servicos.AACBS.ConsultarSituacaoSolicitacao' then
  begin
    if Integer(Retorno.Situacao) = 3 then
      FValores[15] := '<retConsultarSituacaoSolicitacao><situacao>CONCLUIDA</situacao></retConsultarSituacaoSolicitacao>'
    else
      FValores[15] := '<retConsultarSituacaoSolicitacao><situacao>EM_PROCESSAMENTO</situacao></retConsultarSituacaoSolicitacao>';
  end;
  if FProgID = 'Unimake.Business.DFe.Servicos.AACBS.ConsultarLinkDownload' then
    FValores[15] := '<retConsultarLinkDownload><urlAssinada>https://storage.example.test/a%2Fb?sig=TESTE%2F%3D&amp;z=%2B&amp;z=%20</urlAssinada>' +
      '<urlAssinadaExpiraEm>2099-12-01T10:11:12.123456789-03:00</urlAssinadaExpiraEm></retConsultarLinkDownload>';
  if FProgID = 'Unimake.Business.DFe.Servicos.AACBS.ConsultarPagamentos' then
  begin
    FValores[14] := 201;
    FValores[15] := ReciboPagamentos;
  end;
  if FProgID = 'Unimake.Business.DFe.Servicos.AACBS.ConsultarRecolhimentos' then
  begin
    FValores[14] := 201;
    FValores[15] := ReciboRecolhimentos;
  end;
  if Pos('.GerarDarfAdquirente', FProgID) > 0 then
  begin
    FValores[14] := 201;
    FValores[15] := ReciboAdquirente;
  end;
  if Pos('.GerarDarfContribuinte', FProgID) > 0 then
  begin
    FValores[14] := 201;
    FValores[15] := ReciboContribuinte;
  end;
  if Pos('.BaixarArquivoRetorno', FProgID) > 0 then
  begin
    NIRetornado := NIRetorno8;
    if Cenario = 'ni14' then NIRetornado := NIRetorno14;
    Tiquete := Texto(Chamadas[N].Envio.TiqueteSolicitacao);
    case Integer(Chamadas[N].Envio.TipoConsulta) of
      1: FValores[15] := ArquivoDebitos;
      2: FValores[15] := ArquivoCreditos;
      3: FValores[15] := ArquivoConsulta('Pagamentos', NIRetornado, Tiquete);
      4: FValores[15] := ArquivoConsulta('Recolhimentos', NIRetornado, Tiquete);
      5: FValores[15] := ArquivoAdquirente;
      6: FValores[15] := ArquivoContribuinte;
    else
      Exit(E_INVALIDARG);
    end;
  end;
  if Cenario = 'fiscal' then
  begin
    FValores[14] := 403;
    Operacao := Copy(FProgID, LastDelimiter('.', UTF8Encode(FProgID)) + 1, MaxInt);
    FValores[15] := '<ret' + Operacao + '><codigoErro>NEGADO-SINTETICO</codigoErro></ret' + Operacao + '>';
    Retorno.TiqueteSolicitacao := '';
  end;
  if Cenario = 'fiscal-darf' then
  begin
    FValores[14] := 400;
    if Pos('.GerarDarfAdquirente', FProgID) > 0 then
      FValores[15] := '<retGerarDarfAdquirente>' + ErroDarf + '</retGerarDarfAdquirente>'
    else
      FValores[15] := '<retGerarDarfContribuinte>' + ErroDarf + '</retGerarDarfContribuinte>';
    Retorno.TiqueteSolicitacao := '';
  end;
  if Pos('.Autenticar', FProgID) > 0 then
  begin
    FValores[15] := 'SENTINELA-XML-OAUTH';
    if Cenario = 'cache' then FValores[14] := 0;
    if (Cenario = 'oauth') or (Cenario = 'oauth-desconhecido') then
    begin
      FValores[14] := HttpOAuthRetornado;
      if Cenario = 'oauth' then Retorno.Error := CodigoOAuthRetornado
      else Retorno.Error := 'SENTINELA-CODIGO-REMOTO';
    end;
  end;
  FValores[16] := Retorno;
  Result := S_OK;
end;

function TObjetoSimulado.Invoke(DispID: Integer; const IID: TGUID; LocaleID: Integer;
  Flags: Word; var Params; VarResult, ExcepInfo, ArgErr: Pointer): HResult; stdcall;
var
  P: TDispParams absolute Params;
  N: Integer;
begin
  if DispID = 23 then Exit(Responder(P, ExcepInfo));
  if DispID = 24 then
  begin
    if P.cArgs <> 0 then Exit(DISP_E_BADPARAMCOUNT);
    Inc(LeiturasApuracao);
    if VarResult <> nil then POleVariant(VarResult)^ := 0;
    Exit(S_OK);
  end;
  if DispID in [28, 29] then
  begin
    if (P.cArgs <> 1) or ((Flags and DISPATCH_METHOD) = 0) then
      Exit(DISP_E_BADPARAMCOUNT);
    if FProgID <> 'Unimake.Business.DFe.Xml.AACBS.GerarDarfAdquirente' then
      Exit(DISP_E_MEMBERNOTFOUND);
    N := Length(Adicoes);
    SetLength(Adicoes, N + 1);
    Adicoes[N].ProgID := FProgID;
    Adicoes[N].Metodo := WideString(Nomes[DispID]);
    Adicoes[N].Valor := Texto(POleVariant(@P.rgvarg^[0])^);
    // O DispatchInvoke do FPC pode passar WideString como VT_BSTR | VT_BYREF.
    // Desreferenciar o argumento COM verifica o tipo real sem converter o valor.
    Adicoes[N].TipoValor := VarTypeDeRef(POleVariant(@P.rgvarg^[0])^);
    Exit(S_OK);
  end;
  if (DispID < 1) or (DispID > 27) then Exit(DISP_E_MEMBERNOTFOUND);
  if (Flags and (DISPATCH_PROPERTYPUT or DISPATCH_PROPERTYPUTREF)) <> 0 then
  begin
    if P.cArgs <> 1 then Exit(DISP_E_BADPARAMCOUNT);
    FValores[DispID] := POleVariant(@P.rgvarg^[0])^;
  end
  else if (Flags and DISPATCH_PROPERTYGET) <> 0 then
  begin
    // Falhar se o exemplo tentar ler descricoes remotas ou XML OAuth para exibir.
    if (DispID in [21, 22]) or ((DispID = 15) and (Pos('.Autenticar', FProgID) > 0)) then
      Exit(ExcecaoSimulada(ExcepInfo));
    if VarResult <> nil then POleVariant(VarResult)^ := FValores[DispID];
  end
  else Exit(DISP_E_MEMBERNOTFOUND);
  Result := S_OK;
end;

procedure Reiniciar(const NovoCenario: string);
begin
  Chamadas := nil;
  Adicoes := nil;
  Criacoes := 0;
  Cenario := NovoCenario;
end;

function ContextoTeste: TContextoAACBS;
begin
  Result := Default(TContextoAACBS);
  Result.TipoAmbiente := 1;
  Result.ClientID := ' CLIENTE-SINTETICO ';
  Result.ClientSecret := ' SEGREDO-SINTETICO ';
  Result.Cnpj := BaseSintetica;
  Result.TipoConsulta := 2;
  Result.Tiquete := 'TIQUETE-ORIGINAL';
  Result.UrlAssinada := 'https://storage.example.test/a%2Fb?sig=TESTE%2F%3D&z=%2B&z=%20';
  Result.UrlAssinadaExpiraEm := '2099-12-01T10:11:12.123456789-03:00';
end;

end.
