unit AACBSGerarDarfContribuinte;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Variants, AACBSComum;

type
  TAACBSGerarDarfContribuinte = class(TAACBSExemploBase)
  public
    function Executar(const Contexto: TContextoAACBS): TResultadoAACBS; override;
  end;

implementation

function TAACBSGerarDarfContribuinte.Executar(
  const Contexto: TContextoAACBS): TResultadoAACBS;
var
  oConfiguracao, oXml, oServico, oRetorno: OleVariant;
begin
  Result := Default(TResultadoAACBS);
  ValidarBase(Contexto.Cnpj);
  ValidarOpcaoPagamento(Contexto.OpcaoPagamento);
  if Contexto.OpcaoPagamento = 'PAGAMENTO_PARCIAL' then
    ValidarValorParcial(Contexto.ValorParcial);
  try
    oConfiguracao := CriarConfiguracao(Contexto, True);
    oXml := CriarObjeto('Unimake.Business.DFe.Xml.AACBS.GerarDarfContribuinte');
    oXml.Versao := '1.00';
    oXml.Cnpj := Contexto.Cnpj;
    oXml.UrlRetorno := '';
    oXml.Pa := Contexto.Pa; // MM/yyyy; a DLL valida o periodo.
    oXml.OpcaoPagamento := Contexto.OpcaoPagamento;
    if Contexto.OpcaoPagamento = 'PAGAMENTO_PARCIAL' then
      oXml.ValorDarfParcialField := Contexto.ValorParcial; // Texto para preservar precisao e zero.
    oServico := CriarObjeto('Unimake.Business.DFe.Servicos.AACBS.GerarDarfContribuinte');
    oServico.Executar(IUnknown(oXml), IUnknown(oConfiguracao));
    Result := RetornoFiscal(oServico);
    oRetorno := oServico.Result;
    Result.Tiquete := Texto(oRetorno.TiqueteSolicitacao);
    // A guia, quando gerada, sera lida por BaixarArquivo; nao encadear as outras chamadas aqui.
  finally
    oRetorno := Unassigned;
    oServico := Unassigned;
    oXml := Unassigned;
    oConfiguracao := Unassigned;
  end;
end;

end.
