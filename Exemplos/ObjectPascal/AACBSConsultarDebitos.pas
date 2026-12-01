unit AACBSConsultarDebitos;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Variants, AACBSComum;

type
  TAACBSConsultarDebitos = class(TAACBSExemploBase)
  public
    function Executar(const Contexto: TContextoAACBS): TResultadoAACBS; override;
  end;

implementation

function TAACBSConsultarDebitos.Executar(const Contexto: TContextoAACBS): TResultadoAACBS;
var
  oConfiguracao, oXml, oServico, oRetorno: OleVariant;
begin
  Result := Default(TResultadoAACBS);
  ValidarBase(Contexto.Cnpj);
  try
    oConfiguracao := CriarConfiguracao(Contexto, True);
    oXml := CriarObjeto('Unimake.Business.DFe.Xml.AACBS.ConsultarDebitos');
    oXml.Versao := '1.00';
    oXml.Cnpj := Contexto.Cnpj;
    oXml.UrlRetorno := ''; // Sem webhook neste exemplo.
    oServico := CriarObjeto('Unimake.Business.DFe.Servicos.AACBS.ConsultarDebitos');
    oServico.Executar(IUnknown(oXml), IUnknown(oConfiguracao));
    Result := RetornoFiscal(oServico);
    oRetorno := oServico.Result;
    Result.Tiquete := Texto(oRetorno.TiqueteSolicitacao);
    // Esta chamada abre a solicitacao. O arquivo e obtido em outra etapa.
  finally
    oRetorno := Unassigned;
    oServico := Unassigned;
    oXml := Unassigned;
    oConfiguracao := Unassigned;
  end;
end;

end.
