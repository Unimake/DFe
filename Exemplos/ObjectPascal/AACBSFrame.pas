unit AACBSFrame;

{$mode ObjFPC}{$H+}
{$codepage utf8}

interface

uses
  Classes, SysUtils, Forms, Controls, Dialogs, StdCtrls, ComCtrls, AACBSComum;

type
  TOperacaoExemploAACBS = (aoAutenticar, aoDebitos, aoCreditos, aoPagamentos, aoRecolhimentos,
    aoDarfAdquirente, aoDarfContribuinte, aoSituacao, aoLink, aoBaixar);

  { TAACBSFrame }

  TAACBSFrame = class(TFrame)
    BtnAutenticar: TButton;
    BtnDebitos: TButton;
    BtnCreditos: TButton;
    BtnPagamentos: TButton;
    BtnRecolhimentos: TButton;
    BtnDarfAdquirente: TButton;
    BtnDarfContribuinte: TButton;
    BtnSituacao: TButton;
    BtnLink: TButton;
    BtnBaixar: TButton;
    BtnSalvar: TButton;
    CmbAmbiente: TComboBox;
    CmbTipoConsulta: TComboBox;
    CmbOpcaoPagamento: TComboBox;
    CmbOpcaoPagamentoContribuinte: TComboBox;
    EdtClientID: TEdit;
    EdtClientSecret: TEdit;
    EdtCnpj: TEdit;
    EdtTiquete: TEdit;
    EdtUrl: TEdit;
    EdtExpiracao: TEdit;
    EdtPa: TEdit;
    EdtValorParcial: TEdit;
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
    LblConsultas: TLabel;
    LblOpcaoPagamento: TLabel;
    LblOpcaoPagamentoContribuinte: TLabel;
    LblChavesDFE: TLabel;
    LblValoresParciais: TLabel;
    LblPa: TLabel;
    LblValorParcial: TLabel;
    LblDarfContribuinte: TLabel;
    MemoChavesDFE: TMemo;
    MemoValoresParciais: TMemo;
    MemoRetorno: TMemo;
    PgAbertura: TPageControl;
    TabConsultas: TTabSheet;
    TabDarfAdquirente: TTabSheet;
    TabDarfContribuinte: TTabSheet;
    TabContinuacao: TTabSheet;
    SalvarXML: TSaveDialog;
    procedure BtnAutenticarClick(Sender: TObject);
    procedure BtnDebitosClick(Sender: TObject);
    procedure BtnCreditosClick(Sender: TObject);
    procedure BtnPagamentosClick(Sender: TObject);
    procedure BtnRecolhimentosClick(Sender: TObject);
    procedure BtnDarfAdquirenteClick(Sender: TObject);
    procedure BtnDarfContribuinteClick(Sender: TObject);
    procedure BtnSituacaoClick(Sender: TObject);
    procedure BtnLinkClick(Sender: TObject);
    procedure BtnBaixarClick(Sender: TObject);
    procedure BtnSalvarClick(Sender: TObject);
    procedure ContextoAlterado(Sender: TObject);
    procedure AmbienteAlterado(Sender: TObject);
    procedure OpcaoPagamentoAlterada(Sender: TObject);
  private
    FUltimoXML: WideString;
    FExecutando: Boolean;
    FFabricaObjetos: TCriarObjetoAACBS;
    function LerContexto(Operacao: TOperacaoExemploAACBS): TContextoAACBS;
    procedure ExecutarOperacao(Servico: TAACBSExemploBase;
      Operacao: TOperacaoExemploAACBS);
    procedure MostrarResultado(const Retorno: TResultadoAACBS;
      Operacao: TOperacaoExemploAACBS);
    procedure HabilitarControles(Habilitar: Boolean);
  public
    // Permite testar os mesmos handlers com objetos simulados.
    property FabricaObjetos: TCriarObjetoAACBS read FFabricaObjetos write FFabricaObjetos;
  end;

implementation

uses
  AACBSAutenticar, AACBSConsultarDebitos, AACBSConsultarCreditos,
  AACBSConsultarPagamentos, AACBSConsultarRecolhimentos,
  AACBSGerarDarfAdquirente, AACBSGerarDarfContribuinte,
  AACBSConsultarSituacao, AACBSConsultarLink, AACBSBaixarArquivo;

{$R *.lfm}

const
  AberturasAACBS = [aoDebitos, aoCreditos, aoPagamentos, aoRecolhimentos,
    aoDarfAdquirente, aoDarfContribuinte];

function TAACBSFrame.LerContexto(Operacao: TOperacaoExemploAACBS): TContextoAACBS;
var
  I, Opcao: Integer;
begin
  Result := Default(TContextoAACBS);
  Result.TipoAmbiente := CmbAmbiente.ItemIndex + 1;
  // A LCL usa UTF-8. BSTR/COM usa texto Unicode, sem aparar a URL ou credenciais.
  Result.ClientID := UTF8Decode(EdtClientID.Text);
  Result.ClientSecret := UTF8Decode(EdtClientSecret.Text);
  Result.Cnpj := UTF8Decode(EdtCnpj.Text);
  Result.Tiquete := UTF8Decode(EdtTiquete.Text);
  Result.UrlAssinada := UTF8Decode(EdtUrl.Text);
  Result.UrlAssinadaExpiraEm := UTF8Decode(EdtExpiracao.Text);
  case CmbTipoConsulta.ItemIndex of
    0: Result.TipoConsulta := AACBSTipoDebitos;
    1: Result.TipoConsulta := AACBSTipoCreditos;
    2: Result.TipoConsulta := AACBSTipoPagamentos;
    3: Result.TipoConsulta := AACBSTipoRecolhimentos;
    4: Result.TipoConsulta := AACBSTipoDarfAdquirente;
    5: Result.TipoConsulta := AACBSTipoDarfContribuinte;
  end;
  if Operacao = aoDarfContribuinte then
    Opcao := CmbOpcaoPagamentoContribuinte.ItemIndex
  else
    Opcao := CmbOpcaoPagamento.ItemIndex;
  case Opcao of
    0: Result.OpcaoPagamento := 'PAGAMENTO_TOTAL';
    1: Result.OpcaoPagamento := 'PAGAMENTO_PARCIAL';
  end;
  // Preservar a posicao de cada linha, inclusive vazias, para validar os pares RAD.
  SetLength(Result.ChavesDFE, MemoChavesDFE.Lines.Count);
  for I := 0 to MemoChavesDFE.Lines.Count - 1 do
    Result.ChavesDFE[I] := UTF8Decode(MemoChavesDFE.Lines[I]);
  SetLength(Result.ValoresParciais, MemoValoresParciais.Lines.Count);
  for I := 0 to MemoValoresParciais.Lines.Count - 1 do
    Result.ValoresParciais[I] := UTF8Decode(MemoValoresParciais.Lines[I]);
  Result.Pa := UTF8Decode(EdtPa.Text);
  Result.ValorParcial := UTF8Decode(EdtValorParcial.Text);
end;

procedure TAACBSFrame.HabilitarControles(Habilitar: Boolean);
begin
  CmbAmbiente.Enabled := Habilitar;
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
    if (Operacao in [aoDarfAdquirente, aoDarfContribuinte]) and
      (MessageDlg('Abrir solicitação de DARF',
        'Esta ação abre uma nova solicitação de DARF em ' + CmbAmbiente.Text + '. ' +
        'Guarde o tíquete atual para retomá-lo sem repetir a abertura. Confirma a solicitação?',
        mtConfirmation, [mbYes, mbNo], 0, mbNo) <> mrYes) then Exit;
    FExecutando := True;
    CursorAnterior := Screen.Cursor;
    try
      FUltimoXML := '';
      HabilitarControles(False);
      Screen.Cursor := crHourGlass;
      MemoRetorno.Text := 'Executando somente a operação solicitada...';
      Update;
      try
        if Operacao in AberturasAACBS then
        begin
          // Uma falha na nova abertura nao pode deixar o contexto da anterior disponivel.
          EdtTiquete.Clear;
          EdtUrl.Clear;
          EdtExpiracao.Clear;
        end;
        Contexto := LerContexto(Operacao);
        if Operacao = aoLink then
        begin
          EdtUrl.Clear;
          EdtExpiracao.Clear;
        end;
        // Uma execução por clique. A DLL autentica as chamadas fiscais quando necessário.
        Retorno := Servico.Executar(Contexto);
        MostrarResultado(Retorno, Operacao);
      except
        on E: EAACBSEntrada do
          // Somente esta excecao local possui mensagem controlada pelo exemplo.
          MemoRetorno.Text := E.Message;
        on E: Exception do
          // Não imprimir E.Message, ThrowHelper ou detalhes remotos que possam conter segredo/URL.
          MemoRetorno.Text := 'Não foi possível concluir a operação. Confira os campos, a instalação COM, ' +
            'o ambiente e o acesso à rede. Nenhuma repetição automática foi realizada. ' +
            'Uma falha técnica não confirma credencial inválida. Se a falha ocorreu na abertura, ' +
            'o resultado pode ser indeterminado: concilie essa tentativa antes de reenviar. ' +
            'O tíquete de outra solicitação não comprova o resultado dessa abertura.';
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

  if (Operacao in AberturasAACBS) and (Retorno.Tiquete <> '') then
  begin
    EdtTiquete.Text := UTF8Encode(Retorno.Tiquete);
    case Operacao of
      aoDebitos: CmbTipoConsulta.ItemIndex := 0;
      aoCreditos: CmbTipoConsulta.ItemIndex := 1;
      aoPagamentos: CmbTipoConsulta.ItemIndex := 2;
      aoRecolhimentos: CmbTipoConsulta.ItemIndex := 3;
      aoDarfAdquirente: CmbTipoConsulta.ItemIndex := 4;
      aoDarfContribuinte: CmbTipoConsulta.ItemIndex := 5;
    end;
    EdtUrl.Clear;
    EdtExpiracao.Clear;
    PgAbertura.ActivePage := TabContinuacao;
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

procedure TAACBSFrame.AmbienteAlterado(Sender: TObject);
begin
  // OnChange tambem pode ocorrer durante a leitura do LFM.
  if not Assigned(EdtTiquete) then Exit;
  EdtTiquete.Clear;
  ContextoAlterado(Sender);
  FUltimoXML := '';
  MemoRetorno.Clear;
  BtnSalvar.Enabled := False;
end;

procedure TAACBSFrame.ContextoAlterado(Sender: TObject);
begin
  // O link pertence à base, à família e ao tíquete originais.
  EdtUrl.Clear;
  EdtExpiracao.Clear;
end;

procedure TAACBSFrame.OpcaoPagamentoAlterada(Sender: TObject);
begin
  // OnChange pode ocorrer durante a leitura do LFM, antes dos controles seguintes.
  if Assigned(CmbOpcaoPagamento) and Assigned(MemoValoresParciais) then
    MemoValoresParciais.Enabled := CmbOpcaoPagamento.ItemIndex = 1;
  if Assigned(CmbOpcaoPagamentoContribuinte) and Assigned(EdtValorParcial) then
    EdtValorParcial.Enabled := CmbOpcaoPagamentoContribuinte.ItemIndex = 1;
  // Alternar para total preserva o texto anterior; o servico ignora os valores nesse modo.
end;

procedure TAACBSFrame.BtnAutenticarClick(Sender: TObject);
begin
  ExecutarOperacao(TAACBSAutenticar.Create(FFabricaObjetos), aoAutenticar);
end;

procedure TAACBSFrame.BtnDebitosClick(Sender: TObject);
begin
  ExecutarOperacao(TAACBSConsultarDebitos.Create(FFabricaObjetos), aoDebitos);
end;

procedure TAACBSFrame.BtnCreditosClick(Sender: TObject);
begin
  ExecutarOperacao(TAACBSConsultarCreditos.Create(FFabricaObjetos), aoCreditos);
end;

procedure TAACBSFrame.BtnPagamentosClick(Sender: TObject);
begin
  ExecutarOperacao(TAACBSConsultarPagamentos.Create(FFabricaObjetos), aoPagamentos);
end;

procedure TAACBSFrame.BtnRecolhimentosClick(Sender: TObject);
begin
  ExecutarOperacao(TAACBSConsultarRecolhimentos.Create(FFabricaObjetos), aoRecolhimentos);
end;

procedure TAACBSFrame.BtnDarfAdquirenteClick(Sender: TObject);
begin
  ExecutarOperacao(TAACBSGerarDarfAdquirente.Create(FFabricaObjetos), aoDarfAdquirente);
end;

procedure TAACBSFrame.BtnDarfContribuinteClick(Sender: TObject);
begin
  ExecutarOperacao(TAACBSGerarDarfContribuinte.Create(FFabricaObjetos), aoDarfContribuinte);
end;

procedure TAACBSFrame.BtnSituacaoClick(Sender: TObject);
begin
  ExecutarOperacao(TAACBSConsultarSituacao.Create(FFabricaObjetos), aoSituacao);
end;

procedure TAACBSFrame.BtnLinkClick(Sender: TObject);
begin
  ExecutarOperacao(TAACBSConsultarLink.Create(FFabricaObjetos), aoLink);
end;

procedure TAACBSFrame.BtnBaixarClick(Sender: TObject);
begin
  ExecutarOperacao(TAACBSBaixarArquivo.Create(FFabricaObjetos), aoBaixar);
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
