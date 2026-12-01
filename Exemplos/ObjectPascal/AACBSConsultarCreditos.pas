unit AACBSConsultarCreditos;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Variants, AACBSComum;

type
  TAACBSConsultarCreditos = class(TAACBSExemploBase)
  public
    function Executar(const Contexto: TContextoAACBS): TResultadoAACBS; override;
  end;

implementation

function TAACBSConsultarCreditos.Executar(const Contexto: TContextoAACBS): TResultadoAACBS;
var
  oConfiguracao, oXml, oServico, oRetorno: OleVariant;
begin
  Result := Default(TResultadoAACBS);
  ValidarBase(Contexto.Cnpj);
  try
    oConfiguracao := CriarConfiguracao(Contexto, True);
    oXml := CriarObjeto('Unimake.Business.DFe.Xml.AACBS.ConsultarCreditos');
    oXml.Versao := '1.00';
    oXml.Cnpj := Contexto.Cnpj;
    oXml.UrlRetorno := '';
    oServico := CriarObjeto('Unimake.Business.DFe.Servicos.AACBS.ConsultarCreditos');
    oServico.Executar(IUnknown(oXml), IUnknown(oConfiguracao));
    Result := RetornoFiscal(oServico);
    oRetorno := oServico.Result;
    Result.Tiquete := Texto(oRetorno.TiqueteSolicitacao);
    // Guarde o tiquete, a base e a familia para retomar o processamento.
  finally
    oRetorno := Unassigned;
    oServico := Unassigned;
    oXml := Unassigned;
    oConfiguracao := Unassigned;
  end;
end;

end.
