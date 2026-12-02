
import java.awt.{Color, Graphics2D, Point, geom}
import java.awt.Dimension
import java.awt.Image
import java.awt.Color
import Math._
import scala.swing.MainFrame
import javax.swing.SwingUtilities
import scala.swing.{Frame, MainFrame, Panel, SimpleSwingApplication}
import scala.swing.BorderPanel
import java.awt.Rectangle
import java.awt.image.BufferedImage
import java.awt.RenderingHints
import scala.swing.event.Key
import scala.swing.event._
import scala.swing.Component
import javax.swing.Timer
import java.awt.{event => jae}
import scala.collection.parallel.CollectionConverters.*

import utils._


object MandelbrotDemo {
  private val defaultSize = 1000
  private val titleMsg = "Mandelbrot"
  private val zoomFactor = 2.0
  private val pixSize = 1
  private val defaultScale = 250.0
  private val defaultXloc = -2.25
  private val defaultYloc = -1.5
  private val defaultDepth = 50
  private val defaultColourOffsetSpeed = 2
  
  private val delayMs = 100.0

  // event and draw from awt so actually safe mutability here
  private var xScale = defaultScale
  private var yScale = defaultScale
  private var xLoc = defaultXloc
  private var yLoc = defaultYloc
  private var depth = defaultDepth
  private var showStats = false
  private var showDragRect = false

  private var mouseLoc = new Point(0, 0)
  private var mouseDownPoint = new Point(0, 0)
  private var draggedToPoint = new Point(0, 0)

  private var colourOffset = 0
  private var colourOffsetSpeed = defaultColourOffsetSpeed

  def rescale(upPoint: Point, size: Dimension) = {
    xLoc = xLoc + mouseDownPoint.x / xScale
    yLoc = yLoc + mouseDownPoint.y / yScale
    xScale  = xScale * size.width / abs(upPoint.x - mouseDownPoint.x)
    yScale  = yScale * size.height / abs(upPoint.y - mouseDownPoint.y)
  }

  def reset() = {
    xScale = defaultScale
    yScale = defaultScale
    xLoc = defaultXloc
    yLoc = defaultYloc
    depth = defaultDepth
    colourOffset = 0
  }

  def mkUi(frame: Frame): Panel = new Panel {
    val panelSize = defaultSize
    preferredSize = Dimension(panelSize, panelSize)
    focusable = true

    val timer = new Timer(delayMs.toInt, new jae.ActionListener() {
      def actionPerformed(e: jae.ActionEvent): Unit = {
        colourOffset += colourOffsetSpeed
        repaint()
      }
    })

    listenTo(keys)
    listenTo(mouse.clicks, mouse.moves)
    reactions += {
      case MousePressed(ource: Component, point: Point, modifiers: Key.Modifiers,
                        clicks: Int, triggersPopup: Boolean) =>
        mouseDownPoint = point
      case MouseMoved(source: Component, point: Point, modifiers: Key.Modifiers) =>
        mouseLoc = point
        repaint()
      case  MouseDragged(source: Component, point: Point, modifiers: Key.Modifiers) =>
        showDragRect = true
        draggedToPoint = point
        repaint()
      case MouseReleased(source: Component, point: Point, modifiers: Key.Modifiers,
                         clicks: Int, triggersPopup: Boolean) =>
        showDragRect = false
        rescale(point, size) // apply the zoom and new location rescaling on end drag rect
        repaint()
      case KeyPressed(_, key, modifiers, _) => key match {
        case Key.Plus | Key.I =>
          xScale = xScale * zoomFactor
          yScale = yScale * zoomFactor.toInt
        case Key.Minus =>
          xScale = xScale / zoomFactor
          yScale = yScale / zoomFactor
        case Key.Up => if (modifiers == Key.Modifier.Shift)
          yLoc *= 1.01
        else
          yLoc *= 1.1
        case Key.Down => if (modifiers == Key.Modifier.Shift)
          yLoc *= 0.99
        else
          yLoc *= 0.9
        case Key.Left => if (modifiers == Key.Modifier.Shift)
          xLoc *= 1.01
        else
          xLoc *= 1.1
        case Key.Right => if (modifiers == Key.Modifier.Shift)
          xLoc *= 0.99
        else
          xLoc *= 0.9
        case Key.D =>
          depth = min(depth * 1.2 + 1, Mandelbrot.maxDepth.toDouble).toInt
        case Key.E =>
          depth = max(depth / 1.2, 3).toInt - 1
        case Key.R =>
          reset()
        case Key.S =>
          showStats = !showStats
        case Key.C =>
          if (timer.isRunning) timer.stop else timer.start
        case Key.OpenBracket =>
          mamdelbrot.cyclePalette(-1)
        case Key.CloseBracket =>
          mamdelbrot.cyclePalette(1)
        case Key.X | Key.Q | Key.Escape =>
          System.exit(0)
        case _ =>
      }
      case KeyReleased(_, _, _, _) =>
      repaint()
    }

    private val mamdelbrot = Mandelbrot(pixSize)

    override def paintComponent(g: Graphics2D): Unit = {
      super.paintComponent(g)

      mamdelbrot.draw(
        g,
        size,
        xLoc, yLoc,
        xScale, yScale,
        depth,
        colourOffset
      )

      if (showDragRect) {
        g.setColor(Color.white)
        g.drawRect(
          min(mouseDownPoint.x, draggedToPoint.x),
          min(mouseDownPoint.y, draggedToPoint.y),
          abs(mouseDownPoint.x - draggedToPoint.x),
          abs(mouseDownPoint.y - draggedToPoint.y)
        )
      }

      if (showStats) {
        g.setColor(Color.white)
        g.drawString(
          s"xScale: $xScale, yScale: $yScale, depth: $depth",
          10, 20
        )
        g.drawString(s"Location: x: $xLoc, y: $yLoc", 10, 40)
        g.drawString(s"Mouse: ${mouseLoc.x}, ${mouseLoc.y}", 10, 60)
        g.drawString(s"Colour offset: $colourOffset", 10, 80)
        g.drawString(s"Palette: ${mamdelbrot.paletteName}", 10, 100)
      }
    }
  }

  def main(args: Array[String]): Unit = {
    println(s"Starting: $titleMsg")
    val winCloser = new WindowCloser()
    def createAndOpen(): Unit = {
      println(s"Creating GUI for: $titleMsg")
      val topFrame = new MainFrame()
      topFrame.peer.setUndecorated(false)
      topFrame.peer.setDefaultCloseOperation(javax.swing.WindowConstants.DISPOSE_ON_CLOSE)
      winCloser.addClosingHandler(topFrame)
      topFrame.bounds = new Rectangle(0, 0, defaultSize, defaultSize)
      topFrame.title = titleMsg
      topFrame.contents = new BorderPanel { add(mkUi(topFrame), BorderPanel.Position.Center) }
      topFrame.pack().centerOnScreen()
      topFrame.open()
      println("Open completed")
    }
    SwingUtilities.invokeAndWait { new Runnable {
      override def run(): Unit = createAndOpen()
    }}
    winCloser.waitOnClose()
    println("Ended")
  }
}


case class Mandelbrot(pixSize: Int) {
  import Mandelbrot._
  import Palettes._
  import Complex._

  import java.awt.image.DataBufferInt

  private val palettes = Array(
    "Stepped" -> steppedPalette,
    "Mandelbrot" -> mbrotPalette,
    "Rainbow" -> rainbowPalette,
    "Original" -> ogPalette,
    "Retro" -> retroPalette,
    "Electric" -> electricPalette
  )
  private var paletteIndex = 0
  private var cachedPaletteIndex = -1
  private def palette = palettes(paletteIndex)._2
  def paletteName: String = palettes(paletteIndex)._1

  // Cached geometry - safe because rendering is single treaded
  private var iterBuffer: Array[Int] = Array.empty[Int]
  private var cachedWidth = 0
  private var cachedHeight = 0
  private var cachedXLoc = Double.NaN
  private var cachedYLoc = Double.NaN
  private var cachedXScale = Double.NaN
  private var cachedYScale = Double.NaN
  private var cachedDepth = -1
  private var cachedColourOffset = Int.MinValue
  private val colourLookup = new Array[Int](maxDepth + 1)
  private var lastRenderTime = 0L

  // Persistent image and direct pixel access
  private var image: BufferedImage = null
  private var imagePixels: Array[Int] = Array.empty[Int]

  private val black = Color.black.getRGB

  def cyclePalette(direction: Int): Unit =
    paletteIndex = Math.floorMod(paletteIndex + direction, palettes.length)

  private def needsRecalculation(
    width: Int,
    height: Int,
    xLoc: Double,
    yLoc: Double,
    xScale: Double,
    yScale: Double,
    depth: Int
  ): Boolean =
    width != cachedWidth ||
    height != cachedHeight ||
    xLoc != cachedXLoc ||
    yLoc != cachedYLoc ||
    xScale != cachedXScale ||
    yScale != cachedYScale ||
    depth != cachedDepth

  private def calculateIterations(
    width: Int,
    height: Int,
    xLoc: Double,
    yLoc: Double,
    xScale: Double,
    yScale: Double,
    depth: Int
  ): Unit = {

    iterBuffer = new Array[Int](width * height)

    val xBlockCount = (width + pixSize - 1) / pixSize
    val yBlockCount = (height + pixSize - 1) / pixSize
    val cxValues = new Array[Double](xBlockCount)
    val cyValues = new Array[Double](yBlockCount)

    var bx = 0
    while (bx < xBlockCount) {
      val x = bx * pixSize
      cxValues(bx) = x / xScale + xLoc
      bx += 1
    }
    var by = 0
    while (by < yBlockCount) {
      val y = by * pixSize
      cyValues(by) = y / yScale + yLoc
      by += 1
    }

    def calculateRow(by: Int): Unit = {
      val y = by * pixSize
      val cy = cyValues(by)
      val blockHeight = math.min(pixSize, height - y)
      var blockX = 0

      while (blockX < xBlockCount) {
        val x = blockX * pixSize
        val cx = cxValues(blockX)
        val iter = computeMandelbrot(cx, cy, depth)
        val blockWidth = math.min(pixSize, width - x)

        if (blockWidth == 1 && blockHeight == 1) {
          iterBuffer(y * width + x) = iter
        } else {
          var dy = 0
          while (dy < blockHeight) {
            val rowOffset = (y + dy) * width + x
            var dx = 0
            while (dx < blockWidth) {
              iterBuffer(rowOffset + dx) = iter
              dx += 1
            }
            dy += 1
          }
        }
        blockX += 1
      }
    }

    if (xBlockCount.toLong * yBlockCount >= 4096L) {
      (0 until yBlockCount).par.foreach(calculateRow)
    } else {
      by = 0
      while (by < yBlockCount) {
        calculateRow(by)
        by += 1
      }
    }

    cachedWidth = width
    cachedHeight = height
    cachedXLoc = xLoc
    cachedYLoc = yLoc
    cachedXScale = xScale
    cachedYScale = yScale
    cachedDepth = depth
  }

  private def ensureImage(width: Int, height: Int): Unit = {
    if (image == null ||
        image.getWidth != width ||
        image.getHeight != height) {

      image = new BufferedImage(
        width,
        height,
        BufferedImage.TYPE_INT_RGB
      )

      imagePixels =
        image.getRaster.getDataBuffer
          .asInstanceOf[DataBufferInt]
          .getData
    }
  }

  def draw(
    g: Graphics2D,
    size: Dimension,
    xLoc: Double,
    yLoc: Double,
    xScale: Double,
    yScale: Double,
    depth: Int = maxDepth,
    colourOffset: Int = 0
  ): Unit = {

    val startTime = System.nanoTime()

    val width = size.width
    val height = size.height

    if (width <= 0 || height <= 0) return

    // Check geometry BEFORE recalculating (important!)
    val geometryChanged = needsRecalculation(
      width, height,
      xLoc, yLoc,
      xScale, yScale,
      depth
    )

    // Recalculate iterations only when geometry changes
    if (geometryChanged) {
      calculateIterations(
        width, height,
        xLoc, yLoc,
        xScale, yScale,
        depth
      )
    }

    // Create image only when dimensions change
    ensureImage(width, height)

    // Normalise colour offset
    val offset = Math.floorMod(colourOffset, paletteSize)
    val paletteChanged = paletteIndex != cachedPaletteIndex

    // Recolour only when geometry or colour changes
    if (geometryChanged || paletteChanged || offset != cachedColourOffset) {

      // Build palette lookup table
      var i = 0
      while (i < depth) {
        colourLookup(i) =
          palette((i + offset) % paletteSize)
        i += 1
      }

      colourLookup(depth) = black

      // Apply colours using lookup table
      i = 0
      while (i < iterBuffer.length) {
        imagePixels(i) = colourLookup(iterBuffer(i))
        i += 1
      }

      cachedColourOffset = offset
      cachedPaletteIndex = paletteIndex
    }

    // Draw cached image
    g.drawImage(image, 0, 0, null)

    // Store timing without expensive console output
    lastRenderTime =
      (System.nanoTime() - startTime) / 1_000_000
  }

  // Calculate how many iterations a point takes to escape the Mandelbrot set.
  // Returns maxIter for points that haven't escaped within the iteration limit.
  // Optimized Mandelbrot iteration (no allocations)
  private def computeMandelbrot(
    zx: Double,
    zy: Double,
    maxIter: Int
  ): Int = {

    // Test whether the point lies inside the main cardioid.
    // Points here are guaranteed to remain bounded, so no iteration is needed.
    val qx = zx - 0.25
    val q = qx * qx + zy * zy

    if (q * (q + qx) <= 0.25 * zy * zy)
      return maxIter

    // Test whether the point lies inside the period-2 bulb,
    // the circular region centred at (-1, 0) with radius 0.25.
    // These points are also guaranteed to remain bounded.
    val bulbX = zx + 1.0
    if (bulbX * bulbX + zy * zy <= 0.0625)
      return maxIter

    // Start at z = 0. The Mandelbrot recurrence is:
    // z(n+1) = z(n)^2 + c
    // where c = zx + zy*i.
    var re = 0.0
    var im = 0.0
    var iter = 0

    // Continue while we haven't reached the iteration limit
    // and the magnitude of z is less than 2.
    // Once |z| exceeds 2, the point is guaranteed to escape.
    // Squared magnitude avoids the more expensive square root.
    var magnitudeSquared = 0.0
    while (iter < maxIter && magnitudeSquared < 4.0) {

      // Expand (re + im*i)^2 + c:
      // Real part: re² - im² + zx
      // Imaginary part: 2*re*im + zy
      //
      // Calculate the real component first so both calculations
      // use the OLD real and imaginary values.
      val re2 = re * re - im * im
      val im2 = 2.0 * re * im + zy
      re = re2 + zx
      im = im2
      magnitudeSquared = re * re + im * im

      iter += 1
    }

    // A lower count means the point escaped quickly.
    // maxIter means it did not escape within the iteration limit.
    iter
  }

  // older stuff
  def drawSlow(g: Graphics2D, size: Dimension, xLoc: Double, yLoc: Double, xScale: Double, yScale: Double, depth: Int, colourOffset: Int = 0): Unit = {
    for (i <- 0 until size.width by pixSize) {
      for (j <- 0 until size.height by pixSize) {
        val x = i / xScale + xLoc
        val y = j / yScale + yLoc
        val iterations = computeMandelbrot(x, y, depth)
        val colour = if (iterations == depth)
          Color.black
        else
          Color(palette(Math.floorMod(iterations + colourOffset, paletteSize)) % (maxDepth + 1))

        g.setColor(colour)
        g.drawRect(i, j, pixSize, pixSize)
      }
    }
    print(".")
  }

  def nearlyZero(x: Double, tol: Double = 0.001) = abs(x) < tol
}

object Mandelbrot {
  val maxDepth = 5000
}

// Precompute palettes
object Palettes {
  import Mandelbrot._
  val paletteSize = maxDepth + 1

  val mbrotPalette: Array[Int] =
    Array.tabulate(paletteSize) { iter =>
      val hue = (iter * 256.0 / maxDepth).toInt % 256
      Color.getHSBColor(hue / 255.0f, 0.8f, 1.0f).getRGB
    }

  val rainbowPalette: Array[Int] =
    Array.tabulate(paletteSize) { iter =>
      val t = iter.toDouble / maxDepth

      val hue = (t * 360.0).toFloat
      val saturation = 0.95f
      val brightness =
        (0.65 + 0.35 * math.pow(math.sin(t * math.Pi * 8), 2)).toFloat

      Color.getHSBColor(
        hue / 360.0f,
        saturation,
        brightness
      ).getRGB
    }

  val ogPalette: Array[Int] =
    Array.tabulate(paletteSize) { iter =>
      val r = (pow(iter, 3).toInt % 256) << 16
      val g = (pow(iter, 7).toInt % 256) << 8
      val b = pow(iter, 5).toInt % 256
      (r | g | b)
  }

  val retroPalette: Array[Int] = {
    val stops = Array(
      Color(0, 0, 128),       // Deep blue
      Color(0, 40, 255),      // Electric blue
      Color(0, 255, 255),     // Cyan
      Color(255, 0, 255),     // Magenta
      Color(255, 0, 64),      // Hot pink/red
      Color(255, 128, 0),     // Orange
      Color(255, 255, 0),     // Acid yellow
      Color(128, 255, 0),     // Neon green
      Color(0, 255, 128),     // Turquoise
      Color(0, 0, 128)        // Deep blue
    )

    Array.tabulate(paletteSize) { iter =>
      val t = iter.toDouble / maxDepth * (stops.length - 1)
      val index = t.toInt.min(stops.length - 2)
      val fraction = t - index

      def blend(a: Int, b: Int): Int =
        (a + (b - a) * fraction).toInt

      val a = stops(index)
      val b = stops(index + 1)

      val r = blend(a.getRed, b.getRed)
      val g = blend(a.getGreen, b.getGreen)
      val blue = blend(a.getBlue, b.getBlue)

      new Color(r, g, blue).getRGB
    }
  }

  val electricPalette: Array[Int] = {
    val stops = Array(
      Color(0, 0, 40),       // Almost black navy
      Color(0, 0, 255),      // Electric blue
      Color(0, 220, 255),    // Bright cyan
      Color(0, 255, 120),    // Neon green
      Color(255, 255, 0),    // Acid yellow
      Color(255, 100, 0),    // Orange
      Color(255, 0, 0),      // Bright red
      Color(255, 0, 180),    // Hot pink
      Color(180, 0, 255),    // Purple
      Color(0, 0, 255)       // Back to blue
    )

    Array.tabulate(paletteSize) { iter =>
      val t = iter.toDouble / maxDepth * (stops.length - 1)
      val index = t.toInt.min(stops.length - 2)
      val fraction = t - index

      def blend(a: Int, b: Int): Int =
        (a + (b - a) * fraction).toInt

      val a = stops(index)
      val b = stops(index + 1)

      new Color(
        blend(a.getRed, b.getRed),
        blend(a.getGreen, b.getGreen),
        blend(a.getBlue, b.getBlue)
      ).getRGB
    }
  }

  val steppedPalette: Array[Int] = {
    val stops = Array(
      Color(255, 0, 0),       // Red
      Color(0, 255, 255),     // Cyan
      Color(255, 255, 0),     // Yellow
      Color(180, 0, 255),     // Purple
      Color(0, 255, 0),       // Green
      Color(255, 0, 180),     // Magenta
      Color(0, 100, 255),     // Blue
      Color(255, 140, 0),     // Orange
      Color(255, 255, 255),   // White
      Color(0, 0, 0)          // Black
    )

    Array.tabulate(paletteSize) { iter =>
      stops((iter / 3) % stops.length).getRGB
    }
  }
}

case class Complex(val re: Double, val im: Double) {
  def r =
    sqrt(re * re + im * im)
  infix def plus(other: Complex) =
    Complex(re + other.re, im + other.im)
  infix def minus(other: Complex) =
    Complex(re - other.re, im - other.im)
  infix def minus(otherRe: Double) =
    Complex(re - otherRe, im)
  // ((a+ib)(c+id)=(ac-bd)+i(ad+bc)\)
  infix def mult(other: Complex) =
    Complex(re * other.re - this.im * other.im, re * other.im + im * other.re)
  infix def mult(scalar: Double) =
    Complex(re *  scalar, im * scalar)
  infix def divide(other: Complex) = {
    val d = pow(other.re, 2.0) + pow(other.im, 2.0)
    Complex(
      (re * other.re + im * other.im) / d,
      (im * other.re - re * other.im) / d
    )
  }

  def toPolar = Polar(r, atan(im/re))
}
case object Complex {
  def square(c: Complex) =
    Complex(c.re * c.re - c.im * c.im, 2.0 * c.re * c.im)

  // sin(𝑎 + 𝑏𝑖) = sin 𝑎 cosh 𝑏 + 𝑖cos𝑎 sinh 𝑏
  def sin(c: Complex) =
    Complex(Math.sin(c.re) * cosh(c.im), cos(c.re) * sinh(c.im))
}

case class Polar(r : Double, theta: Double) {
  def pow(n: Double) = Polar(Math.pow(r, n), n * theta)
  def toCartesian = Complex(r * cos(theta), r * Math.sin(theta))
}
