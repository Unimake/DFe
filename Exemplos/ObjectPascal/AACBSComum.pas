unit AACBSComum;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Variants, ComObj;

type
  TVetorTextoAACBS = array of WideString;
  EAACBSEntrada = class(Exception);

  // A aplicacao guarda o contexto de cada solicitacao; credenciais somente em memoria.
  TContextoAACBS = record
    ClientID, ClientSecret, Cnpj, Tiquete: WideString;
    UrlAssinada, UrlAssinadaExpiraEm: WideString;
    TipoAmbiente: Integer; // 1=Producao; 2=Producao Restrita (Piloto).
    TipoConsulta: Integer; // AACBSTipo* (valores COM de TipoConsultaAACBS).
    ChavesDFE, ValoresParciais: TVetorTextoAACBS;
    OpcaoPagamento, Pa, ValorParcial: WideString;
  end;

  TResultadoAACBS = record
    HttpStatusCode: Integer;
    Xml, Tiquete, UrlAssinada, UrlAssinadaExpiraEm: WideString;
    Situacao: Integer;
    CodigoOAuth: WideString;
    TokenDisponivel: Boolean;
  end;

  // Permite exercitar os mesmos exemplos com objetos simulados nos testes offline.
  TCriarObjetoAACBS = function(const ProgID: WideString): OleVariant;

  TAACBSExemploBase = class
  private
    FCriarObjeto: TCriarObjetoAACBS;
  protected
    function CriarObjeto(const ProgID: WideString): OleVariant;
    function CriarConfiguracao(const Contexto: TContextoAACBS;
      ExigirCredenciais: Boolean): OleVariant;
    function RetornoFiscal(const Servico: OleVariant): TResultadoAACBS;
    class procedure ValidarBase(const Cnpj: WideString); static;
    class procedure ValidarTiquete(const Tiquete: WideString); static;
    class procedure ValidarOpcaoPagamento(const Opcao: WideString); static;
    class procedure ValidarValorParcial(const Valor: WideString); static;
    class function CodigoOAuthSeguro(const Codigo: WideString): WideString; static;
    class function Texto(const Valor: OleVariant): WideString; static;
  public
    constructor Create(AFactory: TCriarObjetoAACBS = nil);
    function Executar(const Contexto: TContextoAACBS): TResultadoAACBS; virtual; abstract;
  end;

const
  AACBSTipoDebitos = 1;
  AACBSTipoCreditos = 2;
  AACBSTipoPagamentos = 3;
  AACBSTipoRecolhimentos = 4;
  AACBSTipoDarfAdquirente = 5;
  AACBSTipoDarfContribuinte = 6;

implementation

constructor TAACBSExemploBase.Create(AFactory: TCriarObjetoAACBS);
begin
  inherited Create;
  FCriarObjeto := AFactory;
end;

function TAACBSExemploBase.CriarObjeto(const ProgID: WideString): OleVariant;
begin
  if Assigned(FCriarObjeto) then
    Result := FCriarObjeto(ProgID)
  else
    Result := CreateOleObject(UTF8Encode(ProgID)); // ProgIDs destes exemplos usam somente ASCII.
end;

function TAACBSExemploBase.CriarConfiguracao(const Contexto: TContextoAACBS;
  ExigirCredenciais: Boolean): OleVariant;
begin
  if ExigirCredenciais and ((Trim(Contexto.ClientID) = '') or
    (Trim(Contexto.ClientSecret) = '')) then
    raise EAACBSEntrada.Create('Informe o Client ID e o Client Secret do AACBS.');

  if not (Contexto.TipoAmbiente in [1, 2]) then
    raise EAACBSEntrada.Create('Escolha Producao (1) ou Producao Restrita (Piloto) (2).');
  Result := CriarObjeto('Unimake.Business.DFe.Servicos.Configuracao');
  Result.TipoDFe := 24; // AACBS
  Result.TipoAmbiente := Contexto.TipoAmbiente;
  Result.HasProxy := False; // Conexao direta; use as propriedades da DLL se precisar de proxy.
  if ExigirCredenciais then
  begin
    // Preservar os valores originais, sem aparar ou alterar as credenciais.
    Result.ClientID := Contexto.ClientID;
    Result.ClientSecret := Contexto.ClientSecret;
  end;
end;

function TAACBSExemploBase.RetornoFiscal(const Servico: OleVariant): TResultadoAACBS;
begin
  Result := Default(TResultadoAACBS);
  Result.HttpStatusCode := Servico.HttpStatusCode;
  Result.Xml := Texto(Servico.RetornoWSString);
end;

class procedure TAACBSExemploBase.ValidarBase(const Cnpj: WideString);
var
  I: Integer;
begin
  if Length(Cnpj) <> 8 then
    raise EAACBSEntrada.Create('Informe o CNPJ base da matriz com exatamente oito digitos.');
  for I := 1 to Length(Cnpj) do
    if (Cnpj[I] < '0') or (Cnpj[I] > '9') then
      raise EAACBSEntrada.Create('O CNPJ base deve conter somente oito digitos.');
end;

class procedure TAACBSExemploBase.ValidarTiquete(const Tiquete: WideString);
begin
  if Trim(Tiquete) = '' then
    raise EAACBSEntrada.Create('Informe o tiquete da solicitacao original.');
end;

class procedure TAACBSExemploBase.ValidarOpcaoPagamento(const Opcao: WideString);
begin
  if (Opcao <> 'PAGAMENTO_TOTAL') and (Opcao <> 'PAGAMENTO_PARCIAL') then
    raise EAACBSEntrada.Create('Escolha PAGAMENTO_TOTAL ou PAGAMENTO_PARCIAL.');
end;

class procedure TAACBSExemploBase.ValidarValorParcial(const Valor: WideString);
var
  I, Ponto, InicioInteiro, FimInteiro: Integer;
begin
  // Validar texto sem converter para Double/Currency ou arredondar antes de enviar ao COM.
  if Valor = '' then
    raise EAACBSEntrada.Create('Informe o valor parcial com ponto decimal, sem linhas vazias.');
  Ponto := 0;
  for I := 1 to Length(Valor) do
    if Valor[I] = '.' then
    begin
      if Ponto <> 0 then
        raise EAACBSEntrada.Create('Use somente um ponto decimal no valor parcial.');
      Ponto := I;
    end
    else if (Valor[I] < '0') or (Valor[I] > '9') then
      raise EAACBSEntrada.Create('Use digitos e ponto decimal, sem virgula, sinal, milhar ou expoente.');
  if (Ponto = 1) or ((Ponto > 0) and
    ((Ponto = Length(Valor)) or (Length(Valor) - Ponto > 2))) then
    raise EAACBSEntrada.Create('Informe o valor parcial com ate duas casas decimais.');
  if Ponto = 0 then FimInteiro := Length(Valor)
  else FimInteiro := Ponto - 1;
  InicioInteiro := 1;
  while (InicioInteiro < FimInteiro) and (Valor[InicioInteiro] = '0') do
    Inc(InicioInteiro);
  if FimInteiro - InicioInteiro + 1 > 16 then
    raise EAACBSEntrada.Create('O valor parcial admite ate 16 digitos inteiros e duas casas decimais.');
end;

class function TAACBSExemploBase.CodigoOAuthSeguro(const Codigo: WideString): WideString;
begin
  Result := '';
  if (Codigo = 'invalid_request') or (Codigo = 'invalid_client') or
    (Codigo = 'invalid_grant') or (Codigo = 'unauthorized_client') or
    (Codigo = 'unsupported_grant_type') or (Codigo = 'invalid_scope') then
    Result := Codigo;
end;

class function TAACBSExemploBase.Texto(const Valor: OleVariant): WideString;
begin
  if VarIsNull(Valor) or VarIsEmpty(Valor) then
    Result := ''
  else
    Result := WideString(Valor);
end;

end.
