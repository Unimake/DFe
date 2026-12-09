program AACBSOffline;

{$mode objfpc}{$H+}

uses
  SysUtils, Variants, Windows, ActiveX, ComObj,
  AACBSComum, AACBSAutenticar, AACBSConsultarDebitos, AACBSConsultarCreditos,
  AACBSConsultarSituacao, AACBSConsultarLink, AACBSBaixarArquivo,
  AACBSGerarDarfAdquirente, AACBSGerarDarfContribuinte;

const
  Nomes: array[1..29] of string = ('ProgID', 'TipoDFe', 'TipoAmbiente',
    'HasProxy', 'ClientID', 'ClientSecret', 'Versao', 'Cnpj', 'TipoConsulta',
    'TiqueteSolicitacao', 'UrlRetorno', 'UrlAssinada', 'UrlAssinadaExpiraEmField',
    'HttpStatusCode', 'RetornoWSString', 'Result', 'Situacao', 'Error',
    'AccessToken', 'TokenType', 'ErrorDescription', 'ErrorUri', 'Executar',
    'GetApuracaoCount', 'OpcaoPagamento', 'Pa', 'ValorDarfParcialField',
    'AddChaveDFE', 'AddValorDarfParcial');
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
  TListaNomes = array[0..255] of PWideChar;
  PListaNomes = ^TListaNomes;
  TListaIDs = array[0..255] of Integer;
  PListaIDs = ^TListaIDs;
  TChamada = record
    ProgID: WideString;
    Envio, Configuracao: OleVariant;
  end;
  TAdicao = record
    ProgID, Metodo, Valor: WideString;
    TipoValor: TVarType;
  end;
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

var
  Chamadas: array of TChamada;
  Adicoes: array of TAdicao;
  Cenario: string;
  CodigoOAuthRetornado: WideString = 'invalid_client';
  HttpOAuthRetornado: Integer = 400;
  Criacoes, Verificacoes, Falhas, LeiturasApuracao: Integer;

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

function TObjetoSimulado.Responder(const Params: TDispParams; ExcepInfo: Pointer): HResult;
var
  N: Integer;
  Retorno: OleVariant;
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
  Retorno.TiqueteSolicitacao := 'TIQUETE-SINTETICO';
  Retorno.Situacao := 2;
  Retorno.UrlAssinada := 'https://storage.example.test/a%2Fb?sig=TESTE%2F%3D&z=%2B&z=%20';
  Retorno.UrlAssinadaExpiraEmField := '2099-12-01T10:11:12.123456789-03:00';
  Retorno.Error := '';
  Retorno.AccessToken := 'SENTINELA-TOKEN';
  Retorno.TokenType := 'Bearer';
  FValores[14] := 200;
  FValores[15] := ArquivoCreditos;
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
    case Integer(Chamadas[N].Envio.TipoConsulta) of
      1: FValores[15] := ArquivoDebitos;
      2: FValores[15] := ArquivoCreditos;
      5: FValores[15] := ArquivoAdquirente;
      6: FValores[15] := ArquivoContribuinte;
    else
      Exit(E_INVALIDARG);
    end;
  if Cenario = 'fiscal' then
  begin
    FValores[14] := 403;
    FValores[15] := '<retConsultarCreditos><codigoErro>NEGADO-SINTETICO</codigoErro></retConsultarCreditos>';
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

procedure Reiniciar(const NovoCenario: string = '');
begin
  Chamadas := nil;
  Adicoes := nil;
  Criacoes := 0;
  Cenario := NovoCenario;
end;

function ContextoTeste: TContextoAACBS;
begin
  Result := Default(TContextoAACBS);
  Result.ClientID := ' CLIENTE-SINTETICO ';
  Result.ClientSecret := ' SEGREDO-SINTETICO ';
  Result.Cnpj := '00000001';
  Result.TipoConsulta := 2;
  Result.Tiquete := 'TIQUETE-ORIGINAL';
  Result.UrlAssinada := 'https://storage.example.test/a%2Fb?sig=TESTE%2F%3D&z=%2B&z=%20';
  Result.UrlAssinadaExpiraEm := '2099-12-01T10:11:12.123456789-03:00';
end;

function Executar(Servico: TAACBSExemploBase; const Contexto: TContextoAACBS): TResultadoAACBS;
begin
  try
    Result := Servico.Executar(Contexto);
  finally
    Servico.Free;
  end;
end;

procedure TestarConsultas;
var
  C: TContextoAACBS;
  R: TResultadoAACBS;
begin
  C := ContextoTeste;
  Reiniciar;
  R := Executar(TAACBSConsultarDebitos.Create(@FabricaSimulada), C);
  Conferir(Length(Chamadas) = 1, 'Debitos executa uma vez');
  Conferir(Texto(Chamadas[0].Envio.Cnpj) = C.Cnpj, 'Base com zeros preservada');
  Conferir(Texto(Chamadas[0].Envio.UrlRetorno) = '', 'Sem webhook inventado');
  Conferir(R.Tiquete = 'TIQUETE-SINTETICO', 'Tiquete de abertura preservado');
  Conferir(Chamadas[0].Configuracao.TipoDFe = 24, 'Tipo DFe AACBS');
  Conferir(Chamadas[0].Configuracao.TipoAmbiente = 1, 'Producao Beta');
  Conferir(not Boolean(Chamadas[0].Configuracao.HasProxy), 'Conexao direta explicita');
  Conferir(Texto(Chamadas[0].Configuracao.ClientID) = C.ClientID, 'Client ID nao e aparado');
  Conferir(Texto(Chamadas[0].Configuracao.ClientSecret) = C.ClientSecret, 'Client Secret nao e aparado');

  Reiniciar;
  R := Executar(TAACBSConsultarCreditos.Create(@FabricaSimulada), C);
  Conferir(Length(Chamadas) = 1, 'Creditos executa uma vez');
  Conferir(R.Tiquete = 'TIQUETE-SINTETICO', 'Creditos devolve tiquete');

  Reiniciar;
  R := Executar(TAACBSConsultarSituacao.Create(@FabricaSimulada), C);
  Conferir(Length(Chamadas) = 1, 'Situacao sem polling');
  Conferir(R.Situacao = 2, 'Situacao preservada');
  Conferir(Texto(Chamadas[0].Envio.TiqueteSolicitacao) = C.Tiquete, 'Situacao usa tiquete original');
  Conferir(VarIsEmpty(Chamadas[0].Envio.Cnpj), 'Situacao nao inventa CNPJ');

  Reiniciar;
  R := Executar(TAACBSConsultarLink.Create(@FabricaSimulada), C);
  Conferir(Length(Chamadas) = 1, 'Link executa uma vez');
  Conferir(R.UrlAssinada = C.UrlAssinada, 'Link preserva query integral');
  Conferir(R.UrlAssinadaExpiraEm = C.UrlAssinadaExpiraEm, 'Link preserva fracao e fuso');

  Reiniciar('fiscal');
  R := Executar(TAACBSConsultarCreditos.Create(@FabricaSimulada), C);
  Conferir(R.HttpStatusCode = 403, 'Erro fiscal preserva HTTP fiscal');
  Conferir(Pos('NEGADO-SINTETICO', R.Xml) > 0, 'Erro fiscal permanece XML');
  Conferir(Length(Chamadas) = 1, 'Erro fiscal nao e repetido');
end;

function ContextoDarf: TContextoAACBS;
begin
  Result := ContextoTeste;
  Result.OpcaoPagamento := 'PAGAMENTO_TOTAL';
  Result.Pa := '11/2026';
  SetLength(Result.ChavesDFE, 2);
  Result.ChavesDFE[0] := ChaveUm;
  Result.ChavesDFE[1] := ChaveDois;
end;

procedure ConferirAdicoes(const Metodo: WideString; const Esperados: TVetorTextoAACBS);
var
  I, Encontrados: Integer;
begin
  Encontrados := 0;
  for I := 0 to Length(Adicoes) - 1 do
    if Adicoes[I].Metodo = Metodo then
    begin
      Conferir(Encontrados < Length(Esperados), 'Lista COM nao recebe itens excedentes');
      if Encontrados < Length(Esperados) then
        Conferir(Adicoes[I].Valor = Esperados[Encontrados], 'Lista COM preserva texto e ordem');
      Conferir(Adicoes[I].TipoValor = varOleStr,
        'Lista COM recebe BSTR sem conversao numerica (tipo ' + IntToStr(Adicoes[I].TipoValor) + ')');
      Inc(Encontrados);
    end;
  Conferir(Encontrados = Length(Esperados), 'Lista COM preserva quantidade de itens');
end;

procedure ConferirRecibo(const R: TResultadoAACBS; const XmlEsperado: WideString);
begin
  Conferir((Length(Chamadas) = 1) and (Criacoes = 3), 'DARF abre uma solicitacao sem autenticar ou consultar em cadeia');
  Conferir(R.Tiquete = 'TIQUETE-SINTETICO', 'DARF retorna tiquete do recibo de abertura');
  Conferir(R.HttpStatusCode = 201, 'DARF preserva HTTP 201 de abertura');
  Conferir(R.Xml = XmlEsperado, 'Recibo DARF e TEA permanecem integrais no XML');
  Conferir((R.UrlAssinada = '') and (R.UrlAssinadaExpiraEm = ''), 'Recibo nao se transforma em link de download');
  Conferir(Texto(Chamadas[0].Envio.Cnpj) = '00000001', 'DARF preserva CNPJ base com zeros');
  Conferir(Texto(Chamadas[0].Envio.UrlRetorno) = '', 'DARF nao inventa webhook');
  Conferir(Chamadas[0].Configuracao.TipoDFe = 24, 'DARF usa configuracao AACBS');
  Conferir(Chamadas[0].Configuracao.TipoAmbiente = 1, 'DARF usa Producao Beta');
  Conferir(not Boolean(Chamadas[0].Configuracao.HasProxy), 'DARF usa conexao direta explicita');
  Conferir(Texto(Chamadas[0].Configuracao.ClientID) = ' CLIENTE-SINTETICO ', 'DARF preserva Client ID original');
  Conferir(Texto(Chamadas[0].Configuracao.ClientSecret) = ' SEGREDO-SINTETICO ', 'DARF preserva Client Secret original');
end;

procedure TestarDarfAdquirente;
var
  C: TContextoAACBS;
  R: TResultadoAACBS;
begin
  C := ContextoDarf;
  SetLength(C.ValoresParciais, 1);
  C.ValoresParciais[0] := 'VALOR-REMANESCENTE-IGNORADO';
  Reiniciar;
  R := Executar(TAACBSGerarDarfAdquirente.Create(@FabricaSimulada), C);
  ConferirRecibo(R, ReciboAdquirente);
  Conferir(Chamadas[0].ProgID = 'Unimake.Business.DFe.Servicos.AACBS.GerarDarfAdquirente', 'DARF ADQ usa seu servico COM');
  Conferir(Texto(Chamadas[0].Envio.OpcaoPagamento) = 'PAGAMENTO_TOTAL', 'ADQ total preserva token de pagamento');
  ConferirAdicoes('AddChaveDFE', C.ChavesDFE);
  ConferirAdicoes('AddValorDarfParcial', nil);
  Conferir(VarIsEmpty(Chamadas[0].Envio.ValorDarfParcialField), 'ADQ nao usa valor singular do contribuinte');
  Conferir(VarIsEmpty(Chamadas[0].Envio.Pa), 'ADQ nao usa periodo do contribuinte');

  C.OpcaoPagamento := 'PAGAMENTO_PARCIAL';
  SetLength(C.ValoresParciais, 2);
  C.ValoresParciais[0] := '9999999999999999.99';
  C.ValoresParciais[1] := '0.00';
  Reiniciar;
  R := Executar(TAACBSGerarDarfAdquirente.Create(@FabricaSimulada), C);
  ConferirRecibo(R, ReciboAdquirente);
  Conferir(Texto(Chamadas[0].Envio.OpcaoPagamento) = C.OpcaoPagamento, 'ADQ parcial preserva token de pagamento');
  ConferirAdicoes('AddChaveDFE', C.ChavesDFE);
  ConferirAdicoes('AddValorDarfParcial', C.ValoresParciais);
  Conferir(Length(Adicoes) = 4, 'ADQ parcial envia somente duas chaves e dois valores');

  Reiniciar('fiscal-darf');
  R := Executar(TAACBSGerarDarfAdquirente.Create(@FabricaSimulada), C);
  Conferir((R.HttpStatusCode = 400) and (R.Tiquete = ''), 'Erro ADQ nao produz tiquete');
  Conferir(R.Xml = '<retGerarDarfAdquirente>' + ErroDarf + '</retGerarDarfAdquirente>', 'Erro ADQ preserva codigo e dadosInvalidos no XML');
  Conferir(Length(Chamadas) = 1, 'Erro ADQ nao dispara retentativa ou consulta');
end;

procedure TestarDarfContribuinte;
const
  Valores: array[0..1] of string = ('9999999999999999.99', '0.00');
var
  C: TContextoAACBS;
  R: TResultadoAACBS;
  I: Integer;
begin
  C := ContextoDarf;
  C.ValorParcial := 'VALOR-REMANESCENTE-IGNORADO';
  Reiniciar;
  R := Executar(TAACBSGerarDarfContribuinte.Create(@FabricaSimulada), C);
  ConferirRecibo(R, ReciboContribuinte);
  Conferir(Chamadas[0].ProgID = 'Unimake.Business.DFe.Servicos.AACBS.GerarDarfContribuinte', 'DARF PCONT usa seu servico COM');
  Conferir(Texto(Chamadas[0].Envio.OpcaoPagamento) = 'PAGAMENTO_TOTAL', 'PCONT total preserva token de pagamento');
  Conferir(Texto(Chamadas[0].Envio.Pa) = '11/2026', 'PCONT preserva periodo de apuracao textual');
  Conferir(VarIsEmpty(Chamadas[0].Envio.ValorDarfParcialField), 'PCONT total omite valor parcial remanescente');
  Conferir(Length(Adicoes) = 0, 'PCONT nao envia listas do adquirente');

  C.OpcaoPagamento := 'PAGAMENTO_PARCIAL';
  for I := Low(Valores) to High(Valores) do
  begin
    C.ValorParcial := WideString(Valores[I]);
    Reiniciar;
    R := Executar(TAACBSGerarDarfContribuinte.Create(@FabricaSimulada), C);
    ConferirRecibo(R, ReciboContribuinte);
    Conferir(Texto(Chamadas[0].Envio.Pa) = C.Pa, 'PCONT parcial preserva PA');
    Conferir(Texto(Chamadas[0].Envio.OpcaoPagamento) = C.OpcaoPagamento, 'PCONT parcial preserva token de pagamento');
    Conferir(Texto(Chamadas[0].Envio.ValorDarfParcialField) = C.ValorParcial, 'PCONT preserva 18,2 e zero sem ponto flutuante');
    Conferir(VarType(Chamadas[0].Envio.ValorDarfParcialField) = varOleStr, 'PCONT usa propriedade monetaria textual BSTR');
    Conferir(Length(Adicoes) = 0, 'PCONT parcial nao envia listas do adquirente');
  end;

  Reiniciar('fiscal-darf');
  R := Executar(TAACBSGerarDarfContribuinte.Create(@FabricaSimulada), C);
  Conferir((R.HttpStatusCode = 400) and (R.Tiquete = ''), 'Erro PCONT nao produz tiquete');
  Conferir(R.Xml = '<retGerarDarfContribuinte>' + ErroDarf + '</retGerarDarfContribuinte>', 'Erro PCONT preserva codigo e dadosInvalidos no XML');
  Conferir(Length(Chamadas) = 1, 'Erro PCONT nao dispara retentativa ou consulta');
end;

procedure TestarDownload;
const
  Familias: array[0..3] of Integer = (1, 2, 5, 6);
  Arquivos: array[0..3] of string = (ArquivoDebitos, ArquivoCreditos,
    ArquivoAdquirente, ArquivoContribuinte);
var
  C: TContextoAACBS;
  R: TResultadoAACBS;
  I: Integer;
begin
  C := ContextoTeste;
  C.ClientID := '';
  C.ClientSecret := '';
  C.UrlAssinada := 'https://storage.example.test/a%2Fb?sig=' +
    WideString(StringOfChar('a', 600)) + '&z=%2B&z=%20&raw=+&tail=%3D';
  Conferir(Length(C.UrlAssinada) > 255, 'Regressao usa URL longa');
  for I := Low(Familias) to High(Familias) do
  begin
    C.TipoConsulta := Familias[I];
    Reiniciar;
    R := Executar(TAACBSBaixarArquivo.Create(@FabricaSimulada), C);
    Conferir((Length(Chamadas) = 1) and (Criacoes = 3), 'Download faz somente sua chamada');
    Conferir(Texto(Chamadas[0].Configuracao.ClientID) = '', 'Download sem Client ID');
    Conferir(Texto(Chamadas[0].Configuracao.ClientSecret) = '', 'Download sem Client Secret');
    Conferir(Texto(Chamadas[0].Envio.UrlAssinada) = C.UrlAssinada, 'Download preserva URL longa integral');
    Conferir(Texto(Chamadas[0].Envio.UrlAssinadaExpiraEmField) = C.UrlAssinadaExpiraEm, 'Download copia expiracao exata');
    Conferir(Chamadas[0].Envio.TipoConsulta = Familias[I], 'Download preserva familia COM sem compactar enum');
    Conferir(Texto(Chamadas[0].Envio.Cnpj) = C.Cnpj, 'Download preserva base');
    Conferir(Texto(Chamadas[0].Envio.TiqueteSolicitacao) = C.Tiquete, 'Download preserva tiquete original');
    Conferir(R.Xml = WideString(Arquivos[I]), 'Download preserva o XML integral da familia');
    Conferir(Length(Adicoes) = 0, 'Download nao cria listas de abertura de DARF');
  end;

  // Mesmo com credenciais ainda no formulario, elas nao seguem para o armazenamento.
  C.ClientID := ' CLIENTE-SINTETICO ';
  C.ClientSecret := ' SEGREDO-SINTETICO ';
  Reiniciar;
  R := Executar(TAACBSBaixarArquivo.Create(@FabricaSimulada), C);
  Conferir((Texto(Chamadas[0].Configuracao.ClientID) = '') and
    (Texto(Chamadas[0].Configuracao.ClientSecret) = ''),
    'Download nao repassa credenciais retidas ao armazenamento');
  Conferir((Length(Chamadas) = 1) and (Criacoes = 3),
    'Download com credenciais retidas nao autentica em cadeia');

  C.ClientID := '';
  C.ClientSecret := '';
  C.TipoConsulta := 2;
  C.UrlAssinadaExpiraEm := '';
  Reiniciar;
  R := Executar(TAACBSBaixarArquivo.Create(@FabricaSimulada), C);
  Conferir(VarIsEmpty(Chamadas[0].Envio.UrlAssinadaExpiraEmField), 'Expiracao ausente e omitida');
end;

procedure TestarAutenticacao;
const
  Codigos: array[0..5] of string = ('invalid_request', 'invalid_client',
    'invalid_grant', 'unauthorized_client', 'unsupported_grant_type', 'invalid_scope');
var
  C: TContextoAACBS;
  R: TResultadoAACBS;
  I: Integer;
begin
  C := ContextoTeste;
  Reiniciar;
  R := Executar(TAACBSAutenticar.Create(@FabricaSimulada), C);
  Conferir(R.TokenDisponivel, 'Autenticar indica token disponivel');
  Conferir(R.Xml = '', 'XML OAuth nunca e exposto');
  Conferir(R.HttpStatusCode = 200, 'HTTP OAuth de sucesso');
  Conferir(Length(Chamadas) = 1, 'Autenticar sem segunda chamada');

  Reiniciar('oauth');
  R := Executar(TAACBSAutenticar.Create(@FabricaSimulada), C);
  Conferir(R.HttpStatusCode = 400, 'HTTP OAuth de erro');
  Conferir(R.CodigoOAuth = 'invalid_client', 'Codigo OAuth reconhecido');
  Conferir(not R.TokenDisponivel, 'Erro OAuth nao indica token utilizavel');
  Conferir(R.Xml = '', 'Erro OAuth nao expoe corpo');

  Reiniciar('oauth-desconhecido');
  R := Executar(TAACBSAutenticar.Create(@FabricaSimulada), C);
  Conferir(R.CodigoOAuth = '', 'Codigo desconhecido nao e exposto');
  Conferir(R.HttpStatusCode = 400, 'Codigo desconhecido preserva HTTP');

  Reiniciar('cache');
  R := Executar(TAACBSAutenticar.Create(@FabricaSimulada), C);
  Conferir(R.HttpStatusCode = 0, 'Cache nao inventa HTTP remoto');
  Conferir(R.TokenDisponivel, 'Cache preserva indicacao de token');

  HttpOAuthRetornado := 401;
  for I := Low(Codigos) to High(Codigos) do
  begin
    CodigoOAuthRetornado := WideString(Codigos[I]);
    Reiniciar('oauth');
    R := Executar(TAACBSAutenticar.Create(@FabricaSimulada), C);
    Conferir(R.CodigoOAuth = CodigoOAuthRetornado, 'Whitelist preserva codigo OAuth padronizado');
    Conferir(R.HttpStatusCode = 401, 'OAuth reconhecido preserva HTTP 401');
    Conferir((R.Xml = '') and not R.TokenDisponivel, 'Erro OAuth nao expoe corpo ou indica token utilizavel');
  end;
  CodigoOAuthRetornado := 'invalid_client';
  HttpOAuthRetornado := 400;
end;

procedure PercorrerArquivoComoNoREADME(const oArquivo: OleVariant);
var
  I: Integer;
begin
  // Mesma guarda do exemplo documentado; o arquivo simulado valido esta vazio.
  if not VarIsClear(oArquivo) and not VarIsNull(oArquivo) then
    for I := 0 to Integer(oArquivo.GetApuracaoCount) - 1 do
    begin
      // Nao ha periodos no arquivo vazio usado nesta regressao.
    end;
end;

procedure TestarReferenciaCOMNula;
var
  oArquivo: OleVariant;
begin
  // A conversao direta de IDispatch(nil) pelo FPC pode normalizar para Empty.
  // Preservar o VARTYPE do retorno COM real: varDispatch com ponteiro nulo.
  oArquivo := Unassigned;
  TVarData(oArquivo).VType := varDispatch;
  TVarData(oArquivo).VDispatch := nil;
  Conferir(VarType(oArquivo) = varDispatch, 'Grupo ausente preserva o tipo varDispatch');
  Conferir(not VarIsNull(oArquivo) and not VarIsEmpty(oArquivo),
    'Guarda anterior permitiria acessar uma referencia COM nula');
  Conferir(VarIsClear(oArquivo), 'VarIsClear reconhece IDispatch nil');
  LeiturasApuracao := 0;
  PercorrerArquivoComoNoREADME(oArquivo);
  Conferir(LeiturasApuracao = 0, 'IDispatch nil nao e acessado pelo exemplo corrigido');

  oArquivo := Unassigned;
  TVarData(oArquivo).VType := varUnknown;
  TVarData(oArquivo).VUnknown := nil;
  Conferir(VarType(oArquivo) = varUnknown, 'IUnknown nil preserva o tipo da interface');
  PercorrerArquivoComoNoREADME(oArquivo);
  Conferir(LeiturasApuracao = 0, 'IUnknown nil nao e acessado pelo exemplo corrigido');

  oArquivo := Unassigned;
  PercorrerArquivoComoNoREADME(oArquivo);
  Conferir(LeiturasApuracao = 0, 'Grupo nao informado nao e acessado');

  oArquivo := Null;
  PercorrerArquivoComoNoREADME(oArquivo);
  Conferir(LeiturasApuracao = 0, 'Valor Null nao e acessado');

  oArquivo := Objeto('ARQUIVO-CREDITOS-SINTETICO');
  Conferir(not VarIsClear(oArquivo), 'Arquivo COM valido e reconhecido');
  PercorrerArquivoComoNoREADME(oArquivo);
  Conferir(LeiturasApuracao = 1, 'Arquivo COM valido permite consultar a colecao vazia');
end;

procedure RejeitarAntesCOM(Servico: TAACBSExemploBase;
  const C: TContextoAACBS; const Descricao: string);
var
  R: TResultadoAACBS;
  Capturada, Segura: Boolean;
begin
  Reiniciar;
  Capturada := False;
  Segura := False;
  try
    R := Executar(Servico, C);
  except
    on E: Exception do
    begin
      Capturada := E is EAACBSEntrada;
      Segura := (Pos('CLIENTE-SINTETICO', E.Message) = 0) and
        (Pos('SEGREDO-SINTETICO', E.Message) = 0) and
        (Pos('SENTINELA-', E.Message) = 0) and
        (Pos('storage.example.test', E.Message) = 0) and
        (Pos('TESTE%2F', E.Message) = 0);
    end;
  end;
  Conferir(Capturada and (Criacoes = 0) and (Length(Chamadas) = 0), Descricao);
  Conferir(Segura, 'Validacao local nao inclui entradas sensiveis na mensagem');
end;

procedure TestarValidacaoDarf;
const
  ValoresInvalidos: array[0..12] of string = ('', '-0.01', '1,23',
    '1.234', '1.2.3', '1e2', '1 000.00', ' 1.00', '1.00 ', '.50',
    '1.', '10000000000000000.00', 'SENTINELA-TOKEN');
var
  C: TContextoAACBS;
  I: Integer;
begin
  C := ContextoDarf;
  C.ChavesDFE := nil;
  RejeitarAntesCOM(TAACBSGerarDarfAdquirente.Create(@FabricaSimulada), C, 'ADQ sem chaves nao inicia COM');

  SetLength(C.ChavesDFE, 100);
  for I := 0 to High(C.ChavesDFE) do C.ChavesDFE[I] := ChaveUm;
  RejeitarAntesCOM(TAACBSGerarDarfAdquirente.Create(@FabricaSimulada), C, 'ADQ com cem chaves nao inicia COM');

  C := ContextoDarf;
  C.OpcaoPagamento := 'PAGAMENTO_PARCIAL';
  SetLength(C.ValoresParciais, 1);
  C.ValoresParciais[0] := '1.00';
  RejeitarAntesCOM(TAACBSGerarDarfAdquirente.Create(@FabricaSimulada), C, 'ADQ rejeita quantidades diferentes sem criar COM');
  SetLength(C.ValoresParciais, 3);
  C.ValoresParciais[1] := '2.00';
  C.ValoresParciais[2] := '3.00';
  RejeitarAntesCOM(TAACBSGerarDarfAdquirente.Create(@FabricaSimulada), C, 'ADQ rejeita valores excedentes sem criar COM');

  SetLength(C.ValoresParciais, 2);
  C.ValoresParciais[0] := '1.00';
  for I := Low(ValoresInvalidos) to High(ValoresInvalidos) do
  begin
    C.ValoresParciais[1] := WideString(ValoresInvalidos[I]);
    RejeitarAntesCOM(TAACBSGerarDarfAdquirente.Create(@FabricaSimulada), C, 'ADQ rejeita valor parcial invalido antes de adicionar qualquer chave');
    C.ValorParcial := WideString(ValoresInvalidos[I]);
    RejeitarAntesCOM(TAACBSGerarDarfContribuinte.Create(@FabricaSimulada), C, 'PCONT rejeita valor parcial invalido antes de COM');
  end;

  C := ContextoDarf;
  C.OpcaoPagamento := 'SENTINELA-TOKEN';
  RejeitarAntesCOM(TAACBSGerarDarfAdquirente.Create(@FabricaSimulada), C, 'ADQ rejeita opcao desconhecida antes de COM');
  RejeitarAntesCOM(TAACBSGerarDarfContribuinte.Create(@FabricaSimulada), C, 'PCONT rejeita opcao desconhecida antes de COM');

  C := ContextoDarf;
  C.Cnpj := '00000001000100';
  RejeitarAntesCOM(TAACBSGerarDarfAdquirente.Create(@FabricaSimulada), C, 'ADQ rejeita CNPJ completo antes de COM');
  RejeitarAntesCOM(TAACBSGerarDarfContribuinte.Create(@FabricaSimulada), C, 'PCONT rejeita CNPJ completo antes de COM');

  C := ContextoDarf;
  C.ClientSecret := '';
  RejeitarAntesCOM(TAACBSGerarDarfAdquirente.Create(@FabricaSimulada), C, 'ADQ exige credenciais antes de COM');
  RejeitarAntesCOM(TAACBSGerarDarfContribuinte.Create(@FabricaSimulada), C, 'PCONT exige credenciais antes de COM');
end;

procedure TestarValidacaoEFalha;
var
  C: TContextoAACBS;
  R: TResultadoAACBS;
  Capturada: Boolean;
  Familia: Integer;
begin
  C := ContextoTeste;
  C.Cnpj := '00000001000100';
  Reiniciar;
  Capturada := False;
  try R := Executar(TAACBSConsultarCreditos.Create(@FabricaSimulada), C);
  except on E: Exception do Capturada := True; end;
  Conferir(Capturada and (Criacoes = 0), 'Base de 14 digitos rejeitada antes de COM');

  C := ContextoTeste;
  for Familia := 0 to 7 do
  begin
    if Familia in [1, 2, 5, 6] then Continue;
    C.TipoConsulta := Familia;
    Reiniciar;
    Capturada := False;
    try R := Executar(TAACBSBaixarArquivo.Create(@FabricaSimulada), C);
    except on E: Exception do Capturada := True; end;
    Conferir(Capturada and (Criacoes = 0), 'Familia fora de 1, 2, 5 e 6 rejeitada antes de COM');
  end;

  C := ContextoTeste;
  C.ClientSecret := '';
  Reiniciar;
  Capturada := False;
  try R := Executar(TAACBSConsultarCreditos.Create(@FabricaSimulada), C);
  except on E: Exception do Capturada := True; end;
  Conferir(Capturada and (Criacoes = 0), 'Credenciais ausentes nao iniciam COM');

  C := ContextoTeste;
  Reiniciar('falha');
  Capturada := False;
  try R := Executar(TAACBSConsultarCreditos.Create(@FabricaSimulada), C);
  except
    on E: Exception do
    begin
      Capturada := Pos('SENTINELA-EXCECAO-SINTETICA', E.Message) > 0;
    end;
  end;
  Conferir(Capturada, 'Falha COM e propagada sem substituir a excecao');
  Conferir(Length(Chamadas) = 1, 'Falha COM nao gera retentativa');
end;

begin
  try
    TestarConsultas;
    TestarDarfAdquirente;
    TestarDarfContribuinte;
    TestarDownload;
    TestarAutenticacao;
    TestarReferenciaCOMNula;
    TestarValidacaoDarf;
    TestarValidacaoEFalha;
  except
    on E: Exception do
    begin
      Inc(Falhas);
      WriteLn('FALHOU: excecao inesperada no harness offline (', E.ClassName, ').');
    end;
  end;
  WriteLn('AACBS Lazarus offline: ', Verificacoes, ' verificacoes; ', Falhas, ' falhas.');
  Chamadas := nil;
  Adicoes := nil;
  if Falhas <> 0 then Halt(1);
end.
