program AACBSOffline;

{$mode objfpc}{$H+}

uses
  SysUtils, Variants, Windows, ActiveX, ComObj,
  AACBSComum, AACBSAutenticar, AACBSConsultarDebitos, AACBSConsultarCreditos,
  AACBSConsultarSituacao, AACBSConsultarLink, AACBSBaixarArquivo;

const
  Nomes: array[1..24] of string = ('ProgID', 'TipoDFe', 'TipoAmbiente',
    'HasProxy', 'ClientID', 'ClientSecret', 'Versao', 'Cnpj', 'TipoConsulta',
    'TiqueteSolicitacao', 'UrlRetorno', 'UrlAssinada', 'UrlAssinadaExpiraEmField',
    'HttpStatusCode', 'RetornoWSString', 'Result', 'Situacao', 'Error',
    'AccessToken', 'TokenType', 'ErrorDescription', 'ErrorUri', 'Executar',
    'GetApuracaoCount');

type
  TListaNomes = array[0..255] of PWideChar;
  PListaNomes = ^TListaNomes;
  TListaIDs = array[0..255] of Integer;
  PListaIDs = ^TListaIDs;
  TChamada = record
    ProgID: WideString;
    Envio, Configuracao: OleVariant;
  end;
  TObjetoSimulado = class(TInterfacedObject, IDispatch)
  private
    FProgID: WideString;
    FValores: array[1..22] of OleVariant;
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
  FValores[15] := '<retBaixarArquivoRetorno><retArquivoCreditos><apuracao /></retArquivoCreditos></retBaixarArquivoRetorno>';
  if Cenario = 'fiscal' then
  begin
    FValores[14] := 403;
    FValores[15] := '<retConsultarCreditos><codigoErro>NEGADO-SINTETICO</codigoErro></retConsultarCreditos>';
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
begin
  if DispID = 23 then Exit(Responder(P, ExcepInfo));
  if DispID = 24 then
  begin
    if P.cArgs <> 0 then Exit(DISP_E_BADPARAMCOUNT);
    Inc(LeiturasApuracao);
    if VarResult <> nil then POleVariant(VarResult)^ := 0;
    Exit(S_OK);
  end;
  if (DispID < 1) or (DispID > 22) then Exit(DISP_E_MEMBERNOTFOUND);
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

procedure TestarDownload;
var
  C: TContextoAACBS;
  R: TResultadoAACBS;
begin
  C := ContextoTeste;
  C.ClientID := '';
  C.ClientSecret := '';
  C.UrlAssinada := 'https://storage.example.test/a%2Fb?sig=' +
    WideString(StringOfChar('a', 600)) + '&z=%2B&z=%20&raw=+&tail=%3D';
  Reiniciar;
  R := Executar(TAACBSBaixarArquivo.Create(@FabricaSimulada), C);
  Conferir(Length(C.UrlAssinada) > 255, 'Regressao usa URL longa');
  Conferir(Length(Chamadas) = 1, 'Download faz somente sua chamada');
  Conferir(Texto(Chamadas[0].Configuracao.ClientID) = '', 'Download sem Client ID');
  Conferir(Texto(Chamadas[0].Configuracao.ClientSecret) = '', 'Download sem Client Secret');
  Conferir(Texto(Chamadas[0].Envio.UrlAssinada) = C.UrlAssinada, 'Download preserva URL longa integral');
  Conferir(Texto(Chamadas[0].Envio.UrlAssinadaExpiraEmField) = C.UrlAssinadaExpiraEm, 'Download copia expiracao exata');
  Conferir(Chamadas[0].Envio.TipoConsulta = C.TipoConsulta, 'Download preserva familia');
  Conferir(Texto(Chamadas[0].Envio.Cnpj) = C.Cnpj, 'Download preserva base');
  Conferir(Pos('<apuracao />', R.Xml) > 0, 'Arquivo vazio permanece XML valido');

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
  for Familia := 3 to 4 do
  begin
    C.TipoConsulta := Familia;
    Reiniciar;
    Capturada := False;
    try R := Executar(TAACBSBaixarArquivo.Create(@FabricaSimulada), C);
    except on E: Exception do Capturada := True; end;
    Conferir(Capturada and (Criacoes = 0), 'Familia pendente rejeitada antes de COM');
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
    TestarDownload;
    TestarAutenticacao;
    TestarReferenciaCOMNula;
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
  if Falhas <> 0 then Halt(1);
end.
