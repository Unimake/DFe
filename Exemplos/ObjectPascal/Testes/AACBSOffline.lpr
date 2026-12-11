program AACBSOffline;

{$mode objfpc}{$H+}

uses
  SysUtils, Variants, AACBSObjetosSimulados,
  AACBSComum, AACBSAutenticar, AACBSConsultarDebitos, AACBSConsultarCreditos,
  AACBSConsultarPagamentos, AACBSConsultarRecolhimentos,
  AACBSConsultarSituacao, AACBSConsultarLink, AACBSBaixarArquivo,
  AACBSGerarDarfAdquirente, AACBSGerarDarfContribuinte;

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

type
  TClasseConsultaAACBS = class of TAACBSExemploBase;

procedure TestarPagamentosRecolhimentos;
const
  Consultas: array[0..1] of TClasseConsultaAACBS =
    (TAACBSConsultarPagamentos, TAACBSConsultarRecolhimentos);
  Familias: array[0..1] of WideString = ('Pagamentos', 'Recolhimentos');
  Tipos: array[0..1] of Integer = (AACBSTipoPagamentos, AACBSTipoRecolhimentos);
  Recibos: array[0..1] of WideString = (ReciboPagamentos, ReciboRecolhimentos);
  Cenarios: array[0..1] of string = ('ni8', 'ni14');
  NIs: array[0..1] of WideString = (NIRetorno8, NIRetorno14);
  PrefixoServico = 'Unimake.Business.DFe.Servicos.AACBS.';
var
  C: TContextoAACBS;
  R: TResultadoAACBS;
  Familia, CenarioNI: Integer;
begin
  for Familia := Low(Consultas) to High(Consultas) do
  begin
    for CenarioNI := Low(Cenarios) to High(Cenarios) do
    begin
      C := ContextoTeste;
      C.Tiquete := '';
      C.TipoConsulta := Tipos[Familia];
      Reiniciar(Cenarios[CenarioNI]);

      R := Executar(Consultas[Familia].Create(@FabricaSimulada), C);
      Conferir((Length(Chamadas) = 1) and (Criacoes = 3),
        'Abertura fiscal executa uma vez e aguarda a continuacao manual');
      Conferir(Chamadas[0].ProgID = PrefixoServico + 'Consultar' + Familias[Familia],
        'Abertura usa o ProgID da sua familia');
      Conferir((VarType(Chamadas[0].Envio.Cnpj) = varOleStr) and
        (Texto(Chamadas[0].Envio.Cnpj) = BaseSintetica), 'Abertura preserva CNPJ base como BSTR');
      Conferir(Texto(Chamadas[0].Envio.UrlRetorno) = '', 'Abertura sem webhook');
      Conferir((R.HttpStatusCode = 201) and (R.Xml = Recibos[Familia]) and
        (R.Tiquete = TiqueteSintetico), 'Abertura preserva HTTP, recibo e tiquete');
      Conferir((R.UrlAssinada = '') and (R.UrlAssinadaExpiraEm = ''),
        'Abertura deixa link e expiracao para etapa explicita');
      C.Tiquete := R.Tiquete;

      R := Executar(TAACBSConsultarSituacao.Create(@FabricaSimulada), C);
      Conferir((Length(Chamadas) = 2) and (Criacoes = 6) and (R.Situacao = 3),
        'Situacao concluida nao obtem link automaticamente');
      Conferir((Pos('<retConsultarSituacaoSolicitacao>', R.Xml) = 1) and
        (Pos('<situacao>CONCLUIDA</situacao>', R.Xml) > 0),
        'Situacao preserva seu proprio XML de retorno');
      Conferir((Chamadas[1].ProgID = PrefixoServico + 'ConsultarSituacaoSolicitacao') and
        (Texto(Chamadas[1].Envio.TiqueteSolicitacao) = C.Tiquete),
        'Situacao usa o tiquete da abertura');

      R := Executar(TAACBSConsultarLink.Create(@FabricaSimulada), C);
      Conferir((Length(Chamadas) = 3) and (Criacoes = 9),
        'Consulta de link nao inicia download automaticamente');
      Conferir((Pos('<retConsultarLinkDownload>', R.Xml) = 1) and
        (Pos('&amp;z=%2B&amp;z=%20', R.Xml) > 0),
        'Link preserva seu proprio XML com query escapada');
      Conferir((Chamadas[2].ProgID = PrefixoServico + 'ConsultarLinkDownload') and
        (Texto(Chamadas[2].Envio.TiqueteSolicitacao) = C.Tiquete),
        'Link usa o tiquete da abertura');
      Conferir((R.UrlAssinada = C.UrlAssinada) and (R.UrlAssinadaExpiraEm = C.UrlAssinadaExpiraEm),
        'Link preserva URL assinada e expiracao');
      C.UrlAssinada := R.UrlAssinada;
      C.UrlAssinadaExpiraEm := R.UrlAssinadaExpiraEm;

      R := Executar(TAACBSBaixarArquivo.Create(@FabricaSimulada), C);
      Conferir((Length(Chamadas) = 4) and (Criacoes = 12),
        'Fluxo completo executa somente as quatro chamadas manuais');
      Conferir(Chamadas[3].ProgID = PrefixoServico + 'BaixarArquivoRetorno',
        'Download usa o servico comum');
      Conferir((Integer(Chamadas[3].Envio.TipoConsulta) = C.TipoConsulta) and
        (Texto(Chamadas[3].Envio.TiqueteSolicitacao) = C.Tiquete) and
        (VarType(Chamadas[3].Envio.Cnpj) = varOleStr) and
        (Texto(Chamadas[3].Envio.Cnpj) = BaseSintetica),
        'Download preserva familia, tiquete e base textual da abertura');
      Conferir((Texto(Chamadas[3].Envio.UrlAssinada) = C.UrlAssinada) and
        (Texto(Chamadas[3].Envio.UrlAssinadaExpiraEmField) = C.UrlAssinadaExpiraEm),
        'Download preserva URL e expiracao recebidas');
      Conferir(VarIsEmpty(Chamadas[3].Configuracao.ClientID) and
        VarIsEmpty(Chamadas[3].Configuracao.ClientSecret),
        'Download nao repassa credenciais da abertura');
      Conferir((R.HttpStatusCode = 200) and
        (R.Xml = ArquivoConsulta(Familias[Familia], NIs[CenarioNI], C.Tiquete)),
        'Download preserva XML integral com NI de 8 ou 14 digitos e zeros iniciais');
    end;

    Reiniciar('fiscal');
    R := Executar(Consultas[Familia].Create(@FabricaSimulada), ContextoTeste);
    Conferir((Length(Chamadas) = 1) and (R.HttpStatusCode = 403) and (R.Tiquete = '') and
      (Pos('NEGADO-SINTETICO', R.Xml) > 0), 'Erro fiscal chega inteiro sem tiquete ou retentativa');
  end;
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

procedure TestarValidacaoPagamentosRecolhimentos;
const
  Consultas: array[0..1] of TClasseConsultaAACBS =
    (TAACBSConsultarPagamentos, TAACBSConsultarRecolhimentos);
  BasesInvalidas: array[0..3] of WideString = ('', '0000001', '0000000A', NIRetorno14);
var
  C: TContextoAACBS;
  Consulta: TClasseConsultaAACBS;
  BaseInvalida: WideString;
begin
  for Consulta in Consultas do
  begin
    C := ContextoTeste;
    for BaseInvalida in BasesInvalidas do
    begin
      C.Cnpj := BaseInvalida;
      RejeitarAntesCOM(Consulta.Create(@FabricaSimulada), C,
        'Abertura exige exatamente oito digitos de CNPJ base antes de COM');
    end;
    C.Cnpj := BaseSintetica;
    C.ClientID := '';
    RejeitarAntesCOM(Consulta.Create(@FabricaSimulada), C,
      'Abertura exige Client ID antes de COM');
    C := ContextoTeste;
    C.ClientSecret := '';
    RejeitarAntesCOM(Consulta.Create(@FabricaSimulada), C,
      'Abertura exige Client Secret antes de COM');
  end;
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
    if Familia in [1..6] then Continue;
    C.TipoConsulta := Familia;
    Reiniciar;
    Capturada := False;
    try R := Executar(TAACBSBaixarArquivo.Create(@FabricaSimulada), C);
    except on E: Exception do Capturada := True; end;
    Conferir(Capturada and (Criacoes = 0), 'Familia fora de 1 a 6 rejeitada antes de COM');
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
    TestarPagamentosRecolhimentos;
    TestarDarfAdquirente;
    TestarDarfContribuinte;
    TestarDownload;
    TestarAutenticacao;
    TestarReferenciaCOMNula;
    TestarValidacaoDarf;
    TestarValidacaoPagamentosRecolhimentos;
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
