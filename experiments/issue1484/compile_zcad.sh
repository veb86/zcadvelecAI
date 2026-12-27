# Общие параметры сборки тестов PDF с настоящими модулями ZCAD.
ARGS=(-Fu"$OUT" -FU"$OUT" -FE"$OUT" -Fucad_source/other)
while IFS= read -r DIR; do ARGS+=("-Fu$DIR"); done < <(
  find cad_source/zengine cad_source/zcad cad_source/components/z* \
    cad_source/components/fphunspell cad_source/components/lape -type d)
while IFS= read -r DIR; do ARGS+=("-Fi$DIR"); done < <(
  find cad_source -name '*.inc' -printf '%h\n' | sort -u)
for DIR in components/lazutils components/buildintf components/codetools \
  components/freetype components/lazcontrols components/anchordocking \
  ide/packages/ideconfig lcl lcl/widgetset lcl/forms lcl/interfaces/gtk2; do
  ARGS+=("-Fu$L/$DIR" "-Fi$L/$DIR")
done
ARGS+=("-Fi$L/lcl/include" "-Fi$L/ide/packages/ideconfig/include/linux"
  "-Fi$L/ide/packages/ideconfig/include/unix")
compile() {
  fpc "${ARGS[@]}" -dLCLgtk2 "$@" > "$OUT/$(basename "${!#}").log" 2>&1 ||
    { tail -12 "$OUT/$(basename "${!#}").log"; exit 1; }
}
# Для создания штатного менеджера команд нужен виджетсет GTK2.
compile -Mobjfpc -Sh "$L/lcl/interfaces/gtk2/interfaces.pas"
compile -Mobjfpc -Sh "$L/components/freetype/easylazfreetype.pas"
compile -Mobjfpc cad_source/other/fpexprpars.pp
compile -Mdelphi cad_source/zengine/core/entities/uzeenttext.pas
compile -Mdelphi cad_source/components/zcontainers/src/uzctnrtree.pas
compile -Mobjfpc -Sh cad_source/components/zscriptbase/src/uzsbvarmandef.pas
compile -Mobjfpc -Sh cad_source/components/zscript/src/varman.pas
