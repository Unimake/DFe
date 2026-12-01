unit AACBSConsultarSituacao;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Variants, AACBSComum;

type
  TAACBSConsultarSituacao = class(TAACBSExemploBase)
  public
    function Executar(const Contexto: TContextoAACBS): TResultadoAACBS; override;
  end;

implementation

function TAACBSConsultarSituacao.Executar(const Contexto: TContextoAACBS): TResultadoAACBS;
var
  oConfiguracao, oXml, oServico, oRetorno: OleVariant;
begin
  Result := Default(TResultadoAACBS);
  ValidarTiquete(Contexto.Tiquete);
  try
    oConfiguracao := CriarConfiguracao(Contexto, True);
    oXml := CriarObjeto('Unimake.Business.DFe.Xml.AACBS.ConsultarSituacaoSolicitacao');
    oXml.Versao := '1.00';
    oXml.TiqueteSolicitacao := Contexto.Tiquete;
    oServico := CriarObjeto('Unimake.Business.DFe.Servicos.AACBS.ConsultarSituacaoSolicitacao');
    oServico.Executar(IUnknown(oXml), IUnknown(oConfiguracao));
    Result := RetornoFiscal(oServico);
    oRetorno := oServico.Result;
    Result.Situacao := Integer(oRetorno.Situacao);
    // A aplicacao decide quando consultar novamente. Nao ha polling aqui.
  finally
    oRetorno := Unassigned;
    oServico := Unassigned;
    oXml := Unassigned;
    oConfiguracao := Unassigned;
  end;
end;

end.
