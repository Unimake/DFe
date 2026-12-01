unit AACBSConsultarLink;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Variants, AACBSComum;

type
  TAACBSConsultarLink = class(TAACBSExemploBase)
  public
    function Executar(const Contexto: TContextoAACBS): TResultadoAACBS; override;
  end;

implementation

function TAACBSConsultarLink.Executar(const Contexto: TContextoAACBS): TResultadoAACBS;
var
  oConfiguracao, oXml, oServico, oRetorno: OleVariant;
begin
  Result := Default(TResultadoAACBS);
  ValidarTiquete(Contexto.Tiquete);
  try
    oConfiguracao := CriarConfiguracao(Contexto, True);
    oXml := CriarObjeto('Unimake.Business.DFe.Xml.AACBS.ConsultarLinkDownload');
    oXml.Versao := '1.00';
    oXml.TiqueteSolicitacao := Contexto.Tiquete;
    oServico := CriarObjeto('Unimake.Business.DFe.Servicos.AACBS.ConsultarLinkDownload');
    oServico.Executar(IUnknown(oXml), IUnknown(oConfiguracao));
    Result := RetornoFiscal(oServico);
    oRetorno := oServico.Result;
    // Preserve o texto original, incluindo query assinada, fracao e fuso.
    Result.UrlAssinada := Texto(oRetorno.UrlAssinada);
    Result.UrlAssinadaExpiraEm := Texto(oRetorno.UrlAssinadaExpiraEmField);
  finally
    oRetorno := Unassigned;
    oServico := Unassigned;
    oXml := Unassigned;
    oConfiguracao := Unassigned;
  end;
end;

end.
