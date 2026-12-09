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
  if (Contexto.TipoConsulta <> AACBSTipoDebitos) and
    (Contexto.TipoConsulta <> AACBSTipoCreditos) and
    (Contexto.TipoConsulta <> AACBSTipoDarfAdquirente) and
    (Contexto.TipoConsulta <> AACBSTipoDarfContribuinte) then
    raise EAACBSEntrada.Create('Escolha debitos, creditos, DARF RAD ou DARF PCONT.');
  if Trim(Contexto.UrlAssinada) = '' then
    raise EAACBSEntrada.Create('Informe a URL assinada da solicitacao.');
  try
    // A URL assinada e suficiente: nao enviar credenciais OAuth ao armazenamento.
    oConfiguracao := CriarConfiguracao(Contexto, False);
    oXml := CriarObjeto('Unimake.Business.DFe.Xml.AACBS.BaixarArquivoRetorno');
    oXml.Versao := '1.00';
    oXml.TipoConsulta := Contexto.TipoConsulta; // Valores COM 1, 2, 5 e 6.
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
