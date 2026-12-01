unit AACBSAutenticar;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Variants, AACBSComum;

type
  { Diagnostico opcional. As operacoes fiscais ja autenticam na DLL. }
  TAACBSAutenticar = class(TAACBSExemploBase)
  public
    function Executar(const Contexto: TContextoAACBS): TResultadoAACBS; override;
  end;

implementation

function TAACBSAutenticar.Executar(const Contexto: TContextoAACBS): TResultadoAACBS;
var
  oConfiguracao, oXml, oServico, oRetorno: OleVariant;
  cErro: WideString;
begin
  Result := Default(TResultadoAACBS);
  try
    oConfiguracao := CriarConfiguracao(Contexto, True);
    oXml := CriarObjeto('Unimake.Business.DFe.Xml.AACBS.Autenticar');
    oXml.Versao := '1.00';
    oServico := CriarObjeto('Unimake.Business.DFe.Servicos.AACBS.Autenticar');
    oServico.Executar(IUnknown(oXml), IUnknown(oConfiguracao));
    oRetorno := oServico.Result;

    // Nao ler RetornoWSString, ErrorDescription ou ErrorUri desta operacao.
    // O token e usado apenas nesta verificacao local; nao integra o resultado.
    cErro := Texto(oRetorno.Error);
    Result.HttpStatusCode := Integer(oServico.HttpStatusCode);
    Result.CodigoOAuth := CodigoOAuthSeguro(cErro);
    Result.TokenDisponivel := (cErro = '') and
      (Trim(Texto(oRetorno.AccessToken)) <> '') and
      (UpperCase(Texto(oRetorno.TokenType)) = 'BEARER');
    // HttpStatusCode = 0 pode indicar reutilizacao do cache, sem request HTTP.
  finally
    oRetorno := Unassigned;
    oServico := Unassigned;
    oXml := Unassigned;
    oConfiguracao := Unassigned;
  end;
end;

end.
