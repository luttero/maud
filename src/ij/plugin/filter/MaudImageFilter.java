package ij.plugin.filter;

import ij.process.ImageProcessor;

/** Runs an interactive MAUD filter on the caller's command thread. */
public interface MaudImageFilter extends PlugInFilter {
  default void runForCommand(ImageProcessor processor) {
    run(processor);
  }
}
