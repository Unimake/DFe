unit AACBSGerarDarfAdquirente;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Variants, AACBSComum;

type
  TAACBSGerarDarfAdquirente = class(TAACBSExemploBase)
  public
    function Executar(const Contexto: TContextoAACBS): TResultadoAACBS; override;
  end;

implementation

function TAACBSGerarDarfAdquirente.Executar(
  const Contexto: TContextoAACBS): TResultadoAACBS;
var
  I: Integer;
  oConfiguracao, oXml, oServico, oRetorno: OleVariant;
begin
  Result := Default(TResultadoAACBS);
  ValidarBase(Contexto.Cnpj);
  ValidarOpcaoPagamento(Contexto.OpcaoPagamento);
  if (Length(Contexto.ChavesDFE) < 1) or (Length(Contexto.ChavesDFE) > 99) then
    raise EAACBSEntrada.Create('Informe de 1 a 99 chaves DF-e no RAD.');
  if Contexto.OpcaoPagamento = 'PAGAMENTO_PARCIAL' then
  begin
    if Length(Contexto.ValoresParciais) <> Length(Contexto.ChavesDFE) then
      raise EAACBSEntrada.Create('Informe um valor parcial para cada chave, na mesma ordem.');
    for I := 0 to High(Contexto.ValoresParciais) do
      ValidarValorParcial(Contexto.ValoresParciais[I]);
  end;
  try
    oConfiguracao := CriarConfiguracao(Contexto, True);
    oXml := CriarObjeto('Unimake.Business.DFe.Xml.AACBS.GerarDarfAdquirente');
    oXml.Versao := '1.00';
    oXml.Cnpj := Contexto.Cnpj;
    oXml.UrlRetorno := '';
    oXml.OpcaoPagamento := Contexto.OpcaoPagamento;
    // A DLL valida tamanho Unicode/duplicidade das chaves e os demais campos do XML.
    for I := 0 to High(Contexto.ChavesDFE) do
      oXml.AddChaveDFE(Contexto.ChavesDFE[I]);
    if Contexto.OpcaoPagamento = 'PAGAMENTO_PARCIAL' then
      for I := 0 to High(Contexto.ValoresParciais) do
        oXml.AddValorDarfParcial(Contexto.ValoresParciais[I]); // String XML, sem ponto flutuante.
    oServico := CriarObjeto('Unimake.Business.DFe.Servicos.AACBS.GerarDarfAdquirente');
    oServico.Executar(IUnknown(oXml), IUnknown(oConfiguracao));
    Result := RetornoFiscal(oServico);
    oRetorno := oServico.Result;
    Result.Tiquete := Texto(oRetorno.TiqueteSolicitacao);
    // HTTP 201: somente recibo de abertura. A aplicacao guarda o tiquete e decide quando acompanhar.
  finally
    oRetorno := Unassigned;
    oServico := Unassigned;
    oXml := Unassigned;
    oConfiguracao := Unassigned;
  end;
end;

end.
