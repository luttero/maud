package ij.imagej2;

import ij.AreaImage;
import ij.ImagePlus;
import ij.WindowManager;
import ij.plugin.filter.MaudImageFilter;
import net.imagej.display.ImageDisplay;
import net.imagej.display.ImageDisplayService;
import net.imagej.legacy.LegacyService;
import org.scijava.command.ContextCommand;
import org.scijava.plugin.Parameter;

abstract class MaudFilterCommand extends ContextCommand {

  @Parameter(required = false, persist = false)
  private ImageDisplay display;

  @Parameter
  private ImageDisplayService displays;

  @Parameter
  private LegacyService legacy;

  @Override
  public final void run() {
    ImageDisplay target = display == null ? displays.getActiveImageDisplay() : display;
    ImagePlus image = target == null ? WindowManager.getCurrentImage()
        : legacy.getImageMap().registerDisplay(target);
    if (image == null || image.getProcessor() == null) {
      cancel("Open or select a detector image first.");
      return;
    }
    if (AreaImage.getData() == null) {
      cancel("Open the image-analysis window from a MAUD dataset to supply its detector calibration.");
      return;
    }

    MaudImageFilter filter = createFilter();
    int flags = filter.setup("", image);
    if ((flags & MaudImageFilter.DONE) != 0) return;
    if ((flags & MaudImageFilter.ROI_REQUIRED) != 0 && image.getRoi() == null) {
      cancel("Select a region on the detector image first.");
      return;
    }
    if ((flags & typeFlag(image)) == 0) {
      cancel("This filter does not support the selected image type.");
      return;
    }

    // MAUD's interactive ROIs need an ImageJ1 canvas even for a mapped ImageJ2 image.
    if (image.getWindow() == null) image.show();
    WindowManager.setCurrentWindow(image.getWindow());
    filter.runForCommand(image.getProcessor());
  }

  protected abstract MaudImageFilter createFilter();

  private static int typeFlag(ImagePlus image) {
    switch (image.getType()) {
      case ImagePlus.GRAY8: return MaudImageFilter.DOES_8G;
      case ImagePlus.COLOR_256: return MaudImageFilter.DOES_8C;
      case ImagePlus.GRAY16: return MaudImageFilter.DOES_16;
      case ImagePlus.GRAY32: return MaudImageFilter.DOES_32;
      case ImagePlus.COLOR_RGB: return MaudImageFilter.DOES_RGB;
      default: return 0;
    }
  }
}
