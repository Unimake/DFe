program AACBSInterfaceOffline;

{$mode objfpc}{$H+}
{$codepage utf8}
{$R Treinamento.res}

uses
  Interfaces, Forms, Classes, SysUtils, Controls, Main, AACBSFrame, AACBSComum,
  AACBSObjetosSimulados;

type
  TControleTeste = class(TControl);

  TBotoesConsultas = record
    Aberturas: array[0..1] of TNotifyEvent;
    Situacao, Link, Baixar: TNotifyEvent;
  end;

procedure DesconectarCliques(Controle: TControl);
var
  I: Integer;
begin
  // Nenhum botao, inclusive os exemplos anteriores, pode executar um servico.
  TControleTeste(Controle).OnClick := nil;
  if Controle is TWinControl then
    for I := 0 to TWinControl(Controle).ControlCount - 1 do
      DesconectarCliques(TWinControl(Controle).Controls[I]);
end;

function CliquesConectados(Controle: TControl): Integer;
var
  I: Integer;
begin
  Result := Ord(Assigned(TControleTeste(Controle).OnClick));
  if Controle is TWinControl then
    for I := 0 to TWinControl(Controle).ControlCount - 1 do
      Inc(Result, CliquesConectados(TWinControl(Controle).Controls[I]));
end;

procedure ValidarControleVisivel(Controle: TControl; const Etapa: string);
var
  Visivel: Boolean;
begin
  Conferir((Controle.Width > 0) and (Controle.Height > 0),
    Etapa + ': ' + Controle.Name + ' possui area positiva');
  Conferir((Controle.Left >= 0) and (Controle.Top >= 0) and
    (Controle.Left + Controle.Width <= Controle.Parent.ClientWidth) and
    (Controle.Top + Controle.Height <= Controle.Parent.ClientHeight),
    Etapa + ': ' + Controle.Name + ' cabe em seu painel');
  Visivel := Controle.IsVisible and Controle.Parent.Showing;
  if Controle is TWinControl then
    Visivel := Visivel and TWinControl(Controle).Showing;
  Conferir(Visivel, Etapa + ': ' + Controle.Name + ' visivel no painel ativo');
end;

procedure ValidarGeometria(Frame: TAACBSFrame; const Etapa: string);
begin
  WriteLn(Etapa, ': PPI=', Screen.PixelsPerInch, ' Frame=', Frame.ClientWidth,
    'x', Frame.ClientHeight, ' Memo=', Frame.MemoRetorno.Top, '/',
    Frame.MemoRetorno.Height, ' SalvarBottom=',
    Frame.BtnSalvar.Top + Frame.BtnSalvar.Height);
  Conferir(Frame.MemoRetorno.Height > 0, Etapa + ': retorno possui altura positiva');
  Conferir((Frame.MemoRetorno.Top >= 0) and
    (Frame.MemoRetorno.Top + Frame.MemoRetorno.Height <= Frame.ClientHeight),
    Etapa + ': retorno cabe verticalmente na aba');
  Conferir((Frame.MemoRetorno.Left >= 0) and
    (Frame.MemoRetorno.Left + Frame.MemoRetorno.Width <= Frame.ClientWidth),
    Etapa + ': retorno cabe horizontalmente na aba');
  Conferir((Frame.BtnSalvar.Top >= 0) and
    (Frame.BtnSalvar.Top + Frame.BtnSalvar.Height <= Frame.ClientHeight),
    Etapa + ': botao salvar cabe verticalmente na aba');
  Conferir((Frame.BtnSalvar.Left >= 0) and
    (Frame.BtnSalvar.Left + Frame.BtnSalvar.Width <= Frame.ClientWidth),
    Etapa + ': botao salvar cabe horizontalmente na aba');
  Conferir(Frame.IsVisible and Frame.Showing and
    Frame.MemoRetorno.IsVisible and Frame.MemoRetorno.Showing and
    Frame.BtnSalvar.IsVisible and Frame.BtnSalvar.Showing,
    Etapa + ': retorno e botao salvar visiveis com seus pais e handles');
end;

procedure ValidarAbas(Frame: TAACBSFrame; const Etapa: string);
begin
  ValidarControleVisivel(Frame.PgAbertura, Etapa);
  ValidarControleVisivel(Frame.CmbTipoConsulta, Etapa);
  ValidarControleVisivel(Frame.CmbAmbiente, Etapa);
  Conferir(Frame.PgAbertura.PageCount = 4, 'Consultas, RAD, PCONT e continuacao possuem abas proprias');

  Frame.PgAbertura.ActivePage := Frame.TabConsultas;
  Application.ProcessMessages;
  ValidarControleVisivel(Frame.BtnDebitos, Etapa);
  ValidarControleVisivel(Frame.BtnCreditos, Etapa);
  ValidarControleVisivel(Frame.BtnPagamentos, Etapa);
  ValidarControleVisivel(Frame.BtnRecolhimentos, Etapa);
  ValidarControleVisivel(Frame.LblConsultas, Etapa);

  Frame.PgAbertura.ActivePage := Frame.TabDarfAdquirente;
  Application.ProcessMessages;
  ValidarControleVisivel(Frame.CmbOpcaoPagamento, Etapa);
  ValidarControleVisivel(Frame.MemoChavesDFE, Etapa);
  ValidarControleVisivel(Frame.MemoValoresParciais, Etapa);
  ValidarControleVisivel(Frame.LblChavesDFE, Etapa);
  ValidarControleVisivel(Frame.LblValoresParciais, Etapa);
  ValidarControleVisivel(Frame.BtnDarfAdquirente, Etapa);
  Conferir(Frame.MemoChavesDFE.Left + Frame.MemoChavesDFE.Width <=
    Frame.MemoValoresParciais.Left, Etapa + ': listas RAD nao se sobrepoem');

  Frame.PgAbertura.ActivePage := Frame.TabDarfContribuinte;
  Application.ProcessMessages;
  ValidarControleVisivel(Frame.CmbOpcaoPagamentoContribuinte, Etapa);
  ValidarControleVisivel(Frame.EdtPa, Etapa);
  ValidarControleVisivel(Frame.EdtValorParcial, Etapa);
  ValidarControleVisivel(Frame.LblDarfContribuinte, Etapa);
  ValidarControleVisivel(Frame.BtnDarfContribuinte, Etapa);

  Frame.PgAbertura.ActivePage := Frame.TabContinuacao;
  Application.ProcessMessages;
  ValidarControleVisivel(Frame.EdtTiquete, Etapa);
  ValidarControleVisivel(Frame.EdtUrl, Etapa);
  ValidarControleVisivel(Frame.EdtExpiracao, Etapa);
  ValidarControleVisivel(Frame.BtnSituacao, Etapa);
  ValidarControleVisivel(Frame.BtnLink, Etapa);
  ValidarControleVisivel(Frame.BtnBaixar, Etapa);
  ValidarControleVisivel(Frame.LblDownload, Etapa);
  ValidarGeometria(Frame, Etapa + ' com continuacao');

  Frame.PgAbertura.ActivePage := Frame.TabConsultas;
  Application.ProcessMessages;
end;

procedure TestarEntradasLocais(Frame: TAACBSFrame);
var
  UrlLonga: string;
begin
  Conferir((Frame.CmbTipoConsulta.Items.Count = 6) and
    (Frame.CmbTipoConsulta.Items[2] = 'Pagamentos') and
    (Frame.CmbTipoConsulta.Items[3] = 'Recolhimentos') and
    (Pos('RAD', Frame.CmbTipoConsulta.Items[4]) > 0) and
    (Pos('PCONT', Frame.CmbTipoConsulta.Items[5]) > 0),
    'Familias incluem pagamentos e recolhimentos alem de DARF RAD e PCONT');
  Conferir((Frame.CmbOpcaoPagamento.Items.Count = 2) and
    (Frame.CmbOpcaoPagamentoContribuinte.Items.Count = 2),
    'RAD e PCONT permitem total e parcial independentemente');
  Conferir((Frame.CmbOpcaoPagamento.ItemIndex = 0) and
    (Frame.CmbOpcaoPagamentoContribuinte.ItemIndex = 0),
    'Ambas as aberturas iniciam em pagamento total');
  Conferir(not Frame.MemoValoresParciais.Enabled and
    not Frame.EdtValorParcial.Enabled, 'Total desabilita entradas de valores parciais');
  Conferir(not Frame.MemoChavesDFE.WordWrap and
    not Frame.MemoValoresParciais.WordWrap,
    'Listas RAD mantem uma entrada por linha');

  // Apenas o handler local de habilitacao e chamado; todos os OnClick permanecem nil.
  Frame.CmbOpcaoPagamento.ItemIndex := 1;
  Frame.OpcaoPagamentoAlterada(Frame.CmbOpcaoPagamento);
  Conferir(Frame.MemoValoresParciais.Enabled and not Frame.EdtValorParcial.Enabled,
    'RAD parcial habilita sua lista sem alterar a escolha PCONT');
  Frame.MemoChavesDFE.Lines.Text := 'CHAVE-SINTETICA-UM' + LineEnding +
    LineEnding + 'CHAVE-SINTETICA-DOIS';
  Frame.MemoValoresParciais.Lines.Text := '9999999999999999.99' + LineEnding +
    LineEnding + '0.00';
  Conferir((Frame.MemoChavesDFE.Lines.Count = 3) and
    (Frame.MemoChavesDFE.Lines[1] = '') and
    (Frame.MemoValoresParciais.Lines.Count = 3) and
    (Frame.MemoValoresParciais.Lines[1] = ''),
    'Interface preserva linhas vazias internas para a validacao posicional');

  Frame.CmbOpcaoPagamentoContribuinte.ItemIndex := 1;
  Frame.OpcaoPagamentoAlterada(Frame.CmbOpcaoPagamentoContribuinte);
  Conferir(Frame.EdtValorParcial.Enabled and Frame.MemoValoresParciais.Enabled,
    'PCONT parcial habilita seu campo sem alterar a escolha RAD');
  Frame.EdtPa.Text := '11/2026';
  Frame.EdtValorParcial.Text := '9999999999999999.99';
  Conferir((Frame.EdtPa.Text = '11/2026') and
    (Frame.EdtValorParcial.Text = '9999999999999999.99'),
    'PCONT permite PA e decimal 18,2 textuais sem truncar');
  Frame.EdtValorParcial.Text := '0.00';
  Conferir(Frame.EdtValorParcial.Text = '0.00', 'PCONT parcial preserva zero textual');
  Frame.CmbOpcaoPagamentoContribuinte.ItemIndex := 0;
  Frame.OpcaoPagamentoAlterada(Frame.CmbOpcaoPagamentoContribuinte);
  Conferir(not Frame.EdtValorParcial.Enabled and
    (Frame.EdtValorParcial.Text = '0.00'),
    'PCONT total desabilita valor sem apagar o texto remanescente');
  Frame.CmbOpcaoPagamento.ItemIndex := 0;
  Frame.OpcaoPagamentoAlterada(Frame.CmbOpcaoPagamento);
  Conferir(not Frame.MemoValoresParciais.Enabled,
    'RAD total desabilita lista de valores');

  UrlLonga := 'https://storage.example.test/a%2Fb?sig=' +
    StringOfChar('a', 600) + '&z=%2B&z=%20&raw=+&tail=%3D';
  Frame.EdtUrl.Text := UrlLonga;
  Frame.EdtExpiracao.Text := '2099-12-01T10:11:12.123456789-03:00';
  Conferir((Frame.EdtUrl.MaxLength = 0) and (Frame.EdtUrl.Text = UrlLonga),
    'Campo de download preserva URL longa, escapes e parametros repetidos');
  Conferir(Frame.EdtExpiracao.Text = '2099-12-01T10:11:12.123456789-03:00',
    'Campo de expiracao preserva fracao e fuso');
  Frame.CmbTipoConsulta.ItemIndex := 2;
  Frame.CmbTipoConsulta.OnChange(Frame.CmbTipoConsulta);
  Conferir((Frame.EdtUrl.Text = '') and (Frame.EdtExpiracao.Text = ''),
    'Troca de familia descarta link e expiracao anteriores');
  Frame.EdtUrl.Text := UrlLonga;
  Frame.EdtExpiracao.Text := '2099-12-01T10:11:12.123456789-03:00';
  Frame.EdtCnpj.Text := BaseSintetica;
  Conferir((Frame.EdtUrl.Text = '') and (Frame.EdtExpiracao.Text = ''),
    'Troca de base descarta link e expiracao anteriores');
  Frame.EdtUrl.Text := UrlLonga;
  Frame.EdtExpiracao.Text := '2099-12-01T10:11:12.123456789-03:00';
  Frame.EdtTiquete.Text := TiqueteSintetico;
  Conferir((Frame.EdtUrl.Text = '') and (Frame.EdtExpiracao.Text = ''),
    'Troca de tiquete descarta link e expiracao anteriores');
  Conferir(not Frame.BtnSalvar.Enabled and (Frame.MemoRetorno.Text = ''),
    'Edicao local nao cria XML fiscal ou habilita salvar');
end;

function ResumoInformaSituacao(const Linhas: TStrings; const Esperada: string): Boolean;
var
  Prefixo: string;
begin
  if Linhas.Count < 2 then Exit(False);
  Prefixo := UTF8Encode(UnicodeString('Situação: ')) + Esperada + '.';
  // A primeira linha informa o HTTP; somente a segunda representa a situacao.
  Result := Pos(Prefixo, Linhas[1]) = 1;
end;

procedure TestarRegressaoSituacaoResumo;
const
  Dica = '. Consulte o link quando CONCLUIDA.';
  XmlConcluido = '<retConsultarSituacaoSolicitacao><situacao>CONCLUIDA</situacao></retConsultarSituacaoSolicitacao>';
var
  Linhas: TStringList;
  Prefixo: string;
begin
  Linhas := TStringList.Create;
  try
    Prefixo := UTF8Encode(UnicodeString('Situação: '));
    Linhas.Add('HTTP fiscal/download: 200');
    Linhas.Add(Prefixo + 'CONCLUIDA' + Dica);
    Linhas.Add(XmlConcluido);
    Conferir(ResumoInformaSituacao(Linhas, 'CONCLUIDA'),
      'Resumo reconhece CONCLUIDA na linha de situacao em UTF-8');

    Linhas[1] := Prefixo + 'EM_PROCESSAMENTO' + Dica;
    Conferir((Pos('CONCLUIDA', Linhas.Text) > 0) and
      not ResumoInformaSituacao(Linhas, 'CONCLUIDA'),
      'Regressao: dica e XML com CONCLUIDA nao aprovam resumo EM_PROCESSAMENTO');
    Conferir(ResumoInformaSituacao(Linhas, 'EM_PROCESSAMENTO'),
      'Resumo identifica o estado efetivamente apresentado');

    Linhas[1] := XmlConcluido;
    Conferir(not ResumoInformaSituacao(Linhas, 'CONCLUIDA'),
      'Palavra CONCLUIDA somente no XML nao representa a linha de situacao');
    Linhas[1] := 'Outra mensagem: ' + Prefixo + 'CONCLUIDA' + Dica;
    Conferir(not ResumoInformaSituacao(Linhas, 'CONCLUIDA'),
      'Situacao esperada deve iniciar a linha de resumo');
    Linhas[1] := Prefixo + 'CONCLUIDAX' + Dica;
    Conferir(not ResumoInformaSituacao(Linhas, 'CONCLUIDA'),
      'Nome de estado com sufixo indevido nao corresponde a CONCLUIDA');
    Linhas.Clear;
    Conferir(not ResumoInformaSituacao(Linhas, 'CONCLUIDA'),
      'Resumo ausente nao confirma situacao concluida');
    Linhas.Add(Prefixo + 'CONCLUIDA' + Dica);
    Conferir(not ResumoInformaSituacao(Linhas, 'CONCLUIDA'),
      'Resumo incompleto sem a linha HTTP nao confirma situacao concluida');
  finally
    Linhas.Free;
  end;
end;

procedure TestarFluxoConsultas(Frame: TAACBSFrame; const Botoes: TBotoesConsultas);
const
  Familias: array[0..1] of WideString = ('Pagamentos', 'Recolhimentos');
  Tipos: array[0..1] of Integer = (AACBSTipoPagamentos, AACBSTipoRecolhimentos);
  Cenarios: array[0..1] of string = ('ni8', 'ni14');
  NIs: array[0..1] of WideString = (NIRetorno8, NIRetorno14);
var
  Familia: Integer;
  C: TContextoAACBS;
  XmlEsperado: WideString;
begin
  C := ContextoTeste;
  Frame.CmbAmbiente.ItemIndex := 1;
  Frame.AmbienteAlterado(Frame.CmbAmbiente);
  Frame.FabricaObjetos := @FabricaSimulada;
  Frame.EdtClientID.Text := UTF8Encode(C.ClientID);
  Frame.EdtClientSecret.Text := UTF8Encode(C.ClientSecret);
  Frame.EdtCnpj.Text := BaseSintetica;

  for Familia := Low(Familias) to High(Familias) do
  begin
    Frame.PgAbertura.ActivePage := Frame.TabConsultas;
    Frame.EdtTiquete.Text := 'TIQUETE-ANTERIOR';
    Frame.EdtUrl.Text := 'https://storage.example.test/anterior';
    Frame.EdtExpiracao.Text := '2099-12-01T10:00:00-03:00';
    Reiniciar(Cenarios[Familia]);

    Botoes.Aberturas[Familia](Frame);
    Conferir((Length(Chamadas) = 1) and (Criacoes = 3),
      'Botao de abertura faz uma unica chamada simulada');
    Conferir(Chamadas[0].Configuracao.TipoAmbiente = 2, 'Abertura usa Piloto');
    Conferir(Chamadas[0].ProgID = 'Unimake.Business.DFe.Servicos.AACBS.Consultar' +
      Familias[Familia], 'Botao de abertura aponta para o servico da familia');
    Conferir((Frame.EdtTiquete.Text = TiqueteSintetico) and
      (Frame.EdtCnpj.Text = BaseSintetica) and
      (Frame.CmbTipoConsulta.Items[Frame.CmbTipoConsulta.ItemIndex] = UTF8Encode(Familias[Familia])),
      'Abertura guarda novo tiquete, base e familia na interface');
    Conferir((Frame.PgAbertura.ActivePage = Frame.TabContinuacao) and
      (Frame.EdtUrl.Text = '') and (Frame.EdtExpiracao.Text = ''),
      'Abertura leva a continuacao com URL e expiracao anteriores limpas');

    Botoes.Situacao(Frame.BtnSituacao);
    Conferir((Length(Chamadas) = 2) and ResumoInformaSituacao(Frame.MemoRetorno.Lines, 'CONCLUIDA') and
      (Frame.EdtUrl.Text = ''), 'Situacao concluida aguarda acao explicita para obter link');
    Conferir(Chamadas[1].Configuracao.TipoAmbiente = 2, 'Situacao usa Piloto');
    Botoes.Link(Frame.BtnLink);
    Conferir((Length(Chamadas) = 3) and (Frame.EdtUrl.Text = UTF8Encode(C.UrlAssinada)) and
      (Frame.EdtExpiracao.Text = UTF8Encode(C.UrlAssinadaExpiraEm)),
      'Botao de link preserva URL e expiracao e aguarda download manual');
    Conferir(Chamadas[2].Configuracao.TipoAmbiente = 2, 'Link usa Piloto');
    Botoes.Baixar(Frame.BtnBaixar);
    Conferir(Chamadas[3].Configuracao.TipoAmbiente = 2, 'Download usa Piloto');
    Conferir((Length(Chamadas) = 4) and (Criacoes = 12),
      'Interface chama somente as quatro etapas manuais');
    Conferir((Integer(Chamadas[3].Envio.TipoConsulta) = Tipos[Familia]) and
      (Texto(Chamadas[3].Envio.TiqueteSolicitacao) = TiqueteSintetico) and
      (Texto(Chamadas[3].Envio.Cnpj) = BaseSintetica),
      'Download usa familia COM, tiquete e base da abertura');
    XmlEsperado := ArquivoConsulta(Familias[Familia], NIs[Familia], TiqueteSintetico);
    Conferir(Frame.BtnSalvar.Enabled and (Pos(UTF8Encode(XmlEsperado), Frame.MemoRetorno.Text) > 0),
      'Interface exibe XML integral com NI textual e habilita salvar');
  end;

  Frame.CmbAmbiente.ItemIndex := 0;
  Frame.AmbienteAlterado(Frame.CmbAmbiente);
  Conferir((Frame.EdtTiquete.Text = '') and (Frame.EdtUrl.Text = '') and
    (Frame.EdtExpiracao.Text = '') and (Frame.MemoRetorno.Text = '') and not Frame.BtnSalvar.Enabled,
    'Troca de ambiente limpa tiquete, link, expiracao e ultimo retorno');

  // Uma nova abertura tecnica malsucedida nao pode reutilizar a solicitacao anterior.
  Reiniciar('falha');
  Frame.PgAbertura.ActivePage := Frame.TabConsultas;
  Botoes.Aberturas[0](Frame.BtnPagamentos);
  Conferir((Length(Chamadas) = 1) and (Frame.EdtTiquete.Text = '') and
    (Frame.EdtUrl.Text = '') and (Frame.EdtExpiracao.Text = '') and not Frame.BtnSalvar.Enabled,
    'Falha na nova abertura limpa tiquete, link e XML antigos sem repetir');
  Conferir(Pos('SENTINELA-EXCECAO', Frame.MemoRetorno.Text) = 0,
    'Interface preserva mensagem fixa para falha tecnica');

  Reiniciar;
  Frame.EdtCnpj.Text := NIRetorno14;
  Botoes.Aberturas[1](Frame.BtnRecolhimentos);
  Conferir((Criacoes = 0) and (Length(Chamadas) = 0) and
    (Frame.EdtCnpj.Text = NIRetorno14) and (Pos('oito digitos', Frame.MemoRetorno.Text) > 0),
    'Interface rejeita base de 14 digitos sem truncamento antes de criar COM');
end;

procedure TestarInterface;
var
  Frame: TAACBSFrame;
  Botoes: TBotoesConsultas;
begin
  // Mesma inicializacao de Treinamento.lpr e o mesmo recurso/manifesto do projeto.
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.CreateForm(TfrmPrincipal, frmPrincipal);
  try
    Frame := frmPrincipal.TabAACBS.Controls[0] as TAACBSFrame;
    Botoes.Aberturas[0] := Frame.BtnPagamentos.OnClick;
    Botoes.Aberturas[1] := Frame.BtnRecolhimentos.OnClick;
    Botoes.Situacao := Frame.BtnSituacao.OnClick;
    Botoes.Link := Frame.BtnLink.OnClick;
    Botoes.Baixar := Frame.BtnBaixar.OnClick;
    DesconectarCliques(frmPrincipal);
    frmPrincipal.PgDocumentos.ActivePage := frmPrincipal.TabAACBS;
    frmPrincipal.Show;
    Application.ProcessMessages;

    // Nao redefinir largura/altura antes desta verificacao: esse era o ponto da regressao.
    WriteLn('Janela inicial=', frmPrincipal.ClientWidth, 'x', frmPrincipal.ClientHeight);
    ValidarGeometria(Frame, 'Abertura normal');
    Conferir(Frame.PgAbertura.ActivePage = Frame.TabConsultas, 'Abertura inicial mostra consultas');
    ValidarAbas(Frame, 'Abertura normal');
    Conferir(Frame.MemoRetorno.ReadOnly, 'Retorno somente leitura');
    Conferir(not Frame.BtnSalvar.Enabled, 'Salvar desabilitado sem XML fiscal');
    Conferir((Frame.EdtClientSecret.PasswordChar <> #0) and
      (Frame.EdtClientSecret.Text = ''), 'Segredo inicial vazio e mascarado');
    // Somente apos conferir a abertura real, testar tambem o menor tamanho permitido.
    frmPrincipal.Width := frmPrincipal.Constraints.MinWidth;
    frmPrincipal.Height := frmPrincipal.Constraints.MinHeight;
    Application.ProcessMessages;
    ValidarGeometria(Frame, 'Tamanho minimo');
    ValidarAbas(Frame, 'Tamanho minimo');
    TestarEntradasLocais(Frame);
    Conferir(CliquesConectados(frmPrincipal) = 0,
      'Todos os cliques fiscais e de salvar permanecem desconectados no teste');
    // Invocar os handlers capturados de forma explicita com a fabrica simulada.
    TestarFluxoConsultas(Frame, Botoes);
  finally
    frmPrincipal.Free;
    frmPrincipal := nil;
  end;
end;

begin
  try
    TestarRegressaoSituacaoResumo;
    TestarInterface;
  except
    on E: Exception do
    begin
      Inc(Falhas);
      WriteLn('FALHOU: excecao local no teste de interface (', E.ClassName, ').');
    end;
  end;
  WriteLn('AACBS Lazarus interface offline: ', Verificacoes,
    ' verificacoes; ', Falhas, ' falhas.');
  if Falhas <> 0 then Halt(1);
end.
