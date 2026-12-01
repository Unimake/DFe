unit AACBSBaixarArquivo;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Variants, AACBSComum;

type
  TAACBSBaixarArquivo = class(TAACBSExemploBase)
  public
    function Executar(const Contexto: TContextoAACBS): TResultadoAACBS; override;
  end;

implementation

function TAACBSBaixarArquivo.Executar(const Contexto: TContextoAACBS): TResultadoAACBS;
var
  oConfiguracao, oXml, oServico: OleVariant;
begin
  Result := Default(TResultadoAACBS);
  ValidarBase(Contexto.Cnpj);
  ValidarTiquete(Contexto.Tiquete);
  if (Contexto.TipoConsulta <> 1) and (Contexto.TipoConsulta <> 2) then
    raise Exception.Create('Este exemplo contempla arquivos de debitos ou creditos.');
  if Trim(Contexto.UrlAssinada) = '' then
    raise Exception.Create('Informe a URL assinada da solicitacao.');
  try
    // A URL assinada e suficiente: nao enviar credenciais OAuth ao armazenamento.
    oConfiguracao := CriarConfiguracao(Contexto, False);
    oXml := CriarObjeto('Unimake.Business.DFe.Xml.AACBS.BaixarArquivoRetorno');
    oXml.Versao := '1.00';
    oXml.TipoConsulta := Contexto.TipoConsulta; // 1 = Debitos; 2 = Creditos.
    oXml.Cnpj := Contexto.Cnpj;
    oXml.TiqueteSolicitacao := Contexto.Tiquete;
    oXml.UrlAssinada := Contexto.UrlAssinada;
    // Opcional. Se o link informou a expiracao, copie-a sem inventar uma data.
    if Contexto.UrlAssinadaExpiraEm <> '' then
      oXml.UrlAssinadaExpiraEmField := Contexto.UrlAssinadaExpiraEm;
    oServico := CriarObjeto('Unimake.Business.DFe.Servicos.AACBS.BaixarArquivoRetorno');
    oServico.Executar(IUnknown(oXml), IUnknown(oConfiguracao));
    Result := RetornoFiscal(oServico);
  finally
    oServico := Unassigned;
    oXml := Unassigned;
    oConfiguracao := Unassigned;
  end;
end;

end.
