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
    Conferir(Frame.MemoRetorno.ReadOnly, 'Retorno somente leitura');
    Conferir(not Frame.BtnSalvar.Enabled, 'Salvar desabilitado sem XML fiscal');
    Conferir((Frame.EdtClientSecret.PasswordChar <> #0) and
      (Frame.EdtClientSecret.Text = ''), 'Segredo inicial vazio e mascarado');
    // Somente apos conferir a abertura real, testar tambem o menor tamanho permitido.
    frmPrincipal.Width := frmPrincipal.Constraints.MinWidth;
    frmPrincipal.Height := frmPrincipal.Constraints.MinHeight;
    Application.ProcessMessages;
    ValidarGeometria(Frame, 'Tamanho minimo');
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
