unit AACBSFrame;

{$mode ObjFPC}{$H+}
{$codepage utf8}

interface

uses
  Classes, SysUtils, Forms, Controls, Dialogs, StdCtrls, AACBSComum;

type
  TOperacaoExemploAACBS = (aoAutenticar, aoDebitos, aoCreditos, aoSituacao,
    aoLink, aoBaixar);

  { TAACBSFrame }

  TAACBSFrame = class(TFrame)
    BtnAutenticar: TButton;
    BtnDebitos: TButton;
    BtnCreditos: TButton;
    BtnSituacao: TButton;
    BtnLink: TButton;
    BtnBaixar: TButton;
    BtnSalvar: TButton;
    CmbTipoConsulta: TComboBox;
    EdtClientID: TEdit;
    EdtClientSecret: TEdit;
    EdtCnpj: TEdit;
    EdtTiquete: TEdit;
    EdtUrl: TEdit;
    EdtExpiracao: TEdit;
    GrpCredenciais: TGroupBox;
    GrpConsulta: TGroupBox;
    LblAmbiente: TLabel;
    LblClientID: TLabel;
    LblClientSecret: TLabel;
    LblCredenciais: TLabel;
    LblCnpj: TLabel;
    LblTipoConsulta: TLabel;
    LblTiquete: TLabel;
    LblUrl: TLabel;
    LblExpiracao: TLabel;
    LblDownload: TLabel;
    LblRetorno: TLabel;
    MemoRetorno: TMemo;
    SalvarXML: TSaveDialog;
    procedure BtnAutenticarClick(Sender: TObject);
    procedure BtnDebitosClick(Sender: TObject);
    procedure BtnCreditosClick(Sender: TObject);
    procedure BtnSituacaoClick(Sender: TObject);
    procedure BtnLinkClick(Sender: TObject);
    procedure BtnBaixarClick(Sender: TObject);
    procedure BtnSalvarClick(Sender: TObject);
    procedure ContextoAlterado(Sender: TObject);
  private
    FUltimoXML: WideString;
    FExecutando: Boolean;
    function LerContexto: TContextoAACBS;
    procedure ExecutarOperacao(Servico: TAACBSExemploBase;
      Operacao: TOperacaoExemploAACBS);
    procedure MostrarResultado(const Retorno: TResultadoAACBS;
      Operacao: TOperacaoExemploAACBS);
    procedure HabilitarControles(Habilitar: Boolean);
  end;

implementation

uses
  AACBSAutenticar, AACBSConsultarDebitos, AACBSConsultarCreditos,
  AACBSConsultarSituacao, AACBSConsultarLink, AACBSBaixarArquivo;

{$R *.lfm}

function TAACBSFrame.LerContexto: TContextoAACBS;
begin
  // A LCL usa UTF-8. BSTR/COM usa texto Unicode, sem aparar a URL ou credenciais.
  Result.ClientID := UTF8Decode(EdtClientID.Text);
  Result.ClientSecret := UTF8Decode(EdtClientSecret.Text);
  Result.Cnpj := UTF8Decode(EdtCnpj.Text);
  Result.Tiquete := UTF8Decode(EdtTiquete.Text);
  Result.UrlAssinada := UTF8Decode(EdtUrl.Text);
  Result.UrlAssinadaExpiraEm := UTF8Decode(EdtExpiracao.Text);
  Result.TipoConsulta := CmbTipoConsulta.ItemIndex + 1;
end;

procedure TAACBSFrame.HabilitarControles(Habilitar: Boolean);
begin
  GrpCredenciais.Enabled := Habilitar;
  GrpConsulta.Enabled := Habilitar;
  BtnSalvar.Enabled := Habilitar and (FUltimoXML <> '');
end;

procedure TAACBSFrame.ExecutarOperacao(Servico: TAACBSExemploBase;
  Operacao: TOperacaoExemploAACBS);
var
  Contexto: TContextoAACBS;
  Retorno: TResultadoAACBS;
  CursorAnterior: TCursor;
begin
  try
    if FExecutando then Exit;
    FExecutando := True;
    CursorAnterior := Screen.Cursor;
    try
      FUltimoXML := '';
      HabilitarControles(False);
      Screen.Cursor := crHourGlass;
      MemoRetorno.Text := 'Executando somente a operação solicitada...';
      Update;
      try
        Contexto := LerContexto;
        if Operacao = aoLink then
        begin
          EdtUrl.Clear;
          EdtExpiracao.Clear;
        end;
        // Uma execução por clique. A DLL autentica as chamadas fiscais quando necessário.
        Retorno := Servico.Executar(Contexto);
        MostrarResultado(Retorno, Operacao);
      except
        on E: Exception do
          // Não imprimir E.Message, ThrowHelper ou detalhes remotos que possam conter segredo/URL.
          MemoRetorno.Text := 'Não foi possível concluir a operação. Confira os campos, a instalação COM, ' +
            'o ambiente e o acesso à rede. Nenhuma repetição automática foi realizada. ' +
            'Uma falha técnica não confirma credencial inválida. Confira o tíquete existente antes de abrir outra solicitação.';
      end;
    finally
      Screen.Cursor := CursorAnterior;
      FExecutando := False;
      HabilitarControles(True);
    end;
  finally
    Servico.Free;
  end;
end;

procedure TAACBSFrame.MostrarResultado(const Retorno: TResultadoAACBS;
  Operacao: TOperacaoExemploAACBS);
var
  TextoHTTP, Codigo, Situacao, Resumo, Token, NL: UnicodeString;
begin
  NL := UnicodeString(LineEnding);
  if Operacao = aoAutenticar then
  begin
    if Retorno.HttpStatusCode = 0 then
      TextoHTTP := 'Token reutilizado do cache; nenhuma chamada HTTP.'
    else
      TextoHTTP := 'Autenticação: HTTP ' + UnicodeString(IntToStr(Retorno.HttpStatusCode));
    Codigo := UnicodeString(Retorno.CodigoOAuth);
    if Codigo = '' then Codigo := 'não informado/reconhecido';
    if Retorno.TokenDisponivel then Token := 'sim' else Token := 'não';
    Resumo := TextoHTTP + NL + 'Código OAuth: ' + Codigo +
      NL + 'Token utilizável: ' + Token +
      NL + 'O token e o XML de autenticação não são exibidos nem salvos.';
    // Compor em Unicode e converter uma unica vez na fronteira com a LCL (UTF-8).
    MemoRetorno.Text := UTF8Encode(Resumo);
    Exit;
  end;

  if (Operacao in [aoDebitos, aoCreditos]) and (Retorno.Tiquete <> '') then
  begin
    EdtTiquete.Text := UTF8Encode(Retorno.Tiquete);
    if Operacao = aoDebitos then CmbTipoConsulta.ItemIndex := 0
    else CmbTipoConsulta.ItemIndex := 1;
    EdtUrl.Clear;
    EdtExpiracao.Clear;
  end;
  if Operacao = aoLink then
  begin
    EdtUrl.Text := UTF8Encode(Retorno.UrlAssinada);
    EdtExpiracao.Text := UTF8Encode(Retorno.UrlAssinadaExpiraEm);
  end;
  Situacao := '';
  if Operacao = aoSituacao then
  begin
    case Retorno.Situacao of
      1: Situacao := 'PENDENTE';
      2: Situacao := 'EM_PROCESSAMENTO';
      3: Situacao := 'CONCLUIDA';
      4: Situacao := 'ERRO';
      5: Situacao := 'EXPIRADA';
    else
      Situacao := 'não informada; confira o XML';
    end;
    Situacao := 'Situação: ' + Situacao + '. Consulte o link quando CONCLUIDA.' + NL;
  end;
  FUltimoXML := Retorno.Xml;
  Resumo := 'HTTP fiscal/download: ' + UnicodeString(IntToStr(Retorno.HttpStatusCode)) + NL +
    Situacao + 'Confira os erros de negócio no XML. Uma lista de apuração vazia pode ser válida.' +
    NL + NL + UnicodeString(Retorno.Xml);
  MemoRetorno.Text := UTF8Encode(Resumo);
end;

procedure TAACBSFrame.ContextoAlterado(Sender: TObject);
begin
  // O link pertence à base, à família e ao tíquete originais.
  EdtUrl.Clear;
  EdtExpiracao.Clear;
end;

procedure TAACBSFrame.BtnAutenticarClick(Sender: TObject);
begin
  ExecutarOperacao(TAACBSAutenticar.Create, aoAutenticar);
end;

procedure TAACBSFrame.BtnDebitosClick(Sender: TObject);
begin
  ExecutarOperacao(TAACBSConsultarDebitos.Create, aoDebitos);
end;

procedure TAACBSFrame.BtnCreditosClick(Sender: TObject);
begin
  ExecutarOperacao(TAACBSConsultarCreditos.Create, aoCreditos);
end;

procedure TAACBSFrame.BtnSituacaoClick(Sender: TObject);
begin
  ExecutarOperacao(TAACBSConsultarSituacao.Create, aoSituacao);
end;

procedure TAACBSFrame.BtnLinkClick(Sender: TObject);
begin
  ExecutarOperacao(TAACBSConsultarLink.Create, aoLink);
end;

procedure TAACBSFrame.BtnBaixarClick(Sender: TObject);
begin
  ExecutarOperacao(TAACBSBaixarArquivo.Create, aoBaixar);
end;

procedure TAACBSFrame.BtnSalvarClick(Sender: TObject);
var
  Arquivo: TFileStream;
  ConteudoUTF8: UTF8String;
begin
  if (FUltimoXML = '') or not SalvarXML.Execute then Exit;
  try
    ConteudoUTF8 := UTF8Encode(FUltimoXML);
    Arquivo := TFileStream.Create(SalvarXML.FileName, fmCreate);
    try
      if Length(ConteudoUTF8) > 0 then
        Arquivo.WriteBuffer(ConteudoUTF8[1], Length(ConteudoUTF8));
    finally
      Arquivo.Free;
    end;
  except
    on E: Exception do
      ShowMessage('Não foi possível gravar o XML no local escolhido.');
  end;
end;

end.
