// Writes the image on the clipboard into the file that the argument names.
ObjC.import('AppKit');
function run(argv) {
  const board = $.NSPasteboard.generalPasteboard;
  let data = board.dataForType('public.png');
  if (data.isNil()) {
    const tiff = board.dataForType('public.tiff');
    if (tiff.isNil()) return;
    data = $.NSBitmapImageRep.imageRepWithData(tiff).representationUsingTypeProperties($.NSBitmapImageFileTypePNG, $());
  }
  data.writeToFileAtomically(argv[0], true);
}
