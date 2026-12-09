program AACBSInterfaceOffline;

{$mode objfpc}{$H+}
{$R Treinamento.res}

uses
  Interfaces, Forms, Classes, SysUtils, Controls, Main, AACBSFrame;

type
  TControleTeste = class(TControl);

var
  Verificacoes, Falhas: Integer;

procedure Conferir(Condicao: Boolean; const Descricao: string);
begin
  Inc(Verificacoes);
  if not Condicao then
  begin
    Inc(Falhas);
    WriteLn('FALHOU: ', Descricao);
  end;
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
  Conferir(Frame.PgAbertura.PageCount = 4, 'Consultas, RAD, PCONT e continuacao possuem abas proprias');

  Frame.PgAbertura.ActivePage := Frame.TabConsultas;
  Application.ProcessMessages;
  ValidarControleVisivel(Frame.BtnDebitos, Etapa);
  ValidarControleVisivel(Frame.BtnCreditos, Etapa);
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
  Conferir((Frame.CmbTipoConsulta.Items.Count = 4) and
    (Pos('RAD', Frame.CmbTipoConsulta.Items[2]) > 0) and
    (Pos('PCONT', Frame.CmbTipoConsulta.Items[3]) > 0),
    'Familias da interface incluem DARF RAD e PCONT sem pagamentos/recolhimentos');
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
  Frame.ContextoAlterado(Frame.CmbTipoConsulta);
  Conferir((Frame.EdtUrl.Text = '') and (Frame.EdtExpiracao.Text = ''),
    'Troca de familia descarta link e expiracao anteriores');
  Conferir(not Frame.BtnSalvar.Enabled and (Frame.MemoRetorno.Text = ''),
    'Edicao local nao cria XML fiscal ou habilita salvar');
end;

procedure TestarInterface;
var
  Frame: TAACBSFrame;
begin
  // Mesma inicializacao de Treinamento.lpr e o mesmo recurso/manifesto do projeto.
  RequireDerivedFormResource := True;
  Application.Scaled := True;
  Application.Initialize;
  Application.CreateForm(TfrmPrincipal, frmPrincipal);
  try
    DesconectarCliques(frmPrincipal);
    frmPrincipal.PgDocumentos.ActivePage := frmPrincipal.TabAACBS;
    Frame := frmPrincipal.TabAACBS.Controls[0] as TAACBSFrame;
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
  finally
    frmPrincipal.Free;
    frmPrincipal := nil;
  end;
end;

begin
  try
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
