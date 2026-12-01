unit AACBSComum;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Variants, ComObj;

type
  // A aplicacao guarda o contexto de cada solicitacao; credenciais somente em memoria.
  TContextoAACBS = record
    ClientID, ClientSecret, Cnpj, Tiquete: WideString;
    UrlAssinada, UrlAssinadaExpiraEm: WideString;
    TipoConsulta: Integer; // 1 = Debitos; 2 = Creditos.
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
    class function CodigoOAuthSeguro(const Codigo: WideString): WideString; static;
    class function Texto(const Valor: OleVariant): WideString; static;
  public
    constructor Create(AFactory: TCriarObjetoAACBS = nil);
    function Executar(const Contexto: TContextoAACBS): TResultadoAACBS; virtual; abstract;
  end;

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
    raise Exception.Create('Informe o Client ID e o Client Secret do AACBS.');

  Result := CriarObjeto('Unimake.Business.DFe.Servicos.Configuracao');
  Result.TipoDFe := 24; // AACBS
  Result.TipoAmbiente := 1; // Producao Beta; sem rota Restrita qualificada neste exemplo.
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
    raise Exception.Create('Informe o CNPJ base da matriz com exatamente oito digitos.');
  for I := 1 to Length(Cnpj) do
    if (Cnpj[I] < '0') or (Cnpj[I] > '9') then
      raise Exception.Create('O CNPJ base deve conter somente oito digitos.');
end;

class procedure TAACBSExemploBase.ValidarTiquete(const Tiquete: WideString);
begin
  if Trim(Tiquete) = '' then
    raise Exception.Create('Informe o tiquete da solicitacao original.');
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
