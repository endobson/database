(require xml)
(require racket/list)
;(require math/statistics)

(define (mean vs)
  (/ (for/sum ([v vs]) v) (length vs)))

(define vertex-shader "
  attribute vec4 aVertexPosition;
  attribute vec4 aVertexColor;
  uniform mat4 uModelViewMatrix;
  uniform mat4 uProjectionMatrix;

  varying lowp vec4 vColor;


  void main() {
    gl_Position = uProjectionMatrix * uModelViewMatrix * aVertexPosition;
    vColor = aVertexColor;
  }
  ")
(define fragment-shader "
  varying lowp vec4 vColor;

  void main() {
    gl_FragColor = vColor;
  }
  ")

(define (cube)
  (define p1 (list -1.0 -1.0 -1.0))
  (define p2 (list -1.0 -1.0  1.0))
  (define p3 (list -1.0  1.0 -1.0))
  (define p4 (list -1.0  1.0  1.0))
  (define p5 (list  1.0 -1.0 -1.0))
  (define p6 (list  1.0 -1.0  1.0))
  (define p7 (list  1.0  1.0 -1.0))
  (define p8 (list  1.0  1.0  1.0))

  (define p9  (list -1.0  0.0  0.0))
  (define p10 (list  1.0  0.0  0.0))
  (define p11 (list  0.0 -1.0  0.0))
  (define p12 (list  0.0  1.0  0.0))
  (define p13 (list  0.0  0.0 -1.0))
  (define p14 (list  0.0  0.0  1.0))


  (define red   (list 1.0 0.0 0.0 1.0))
  (define blue  (list 0.0 1.0 0.0 1.0))
  (define green (list 0.0 0.0 1.0 1.0))

  (define (mean-color . args)
    (apply map (lambda args (mean args)) args))

  (define rrbg (mean-color red red blue green))

  (define c1 red)
  (define c2 blue)
  (define c3 green)
  (define c4 red)
  (define c5 blue)
  (define c6 green)
  (define c7 red)
  (define c8 blue)

  (define cp1 (list p1 red))
  (define cp2 (list p2 blue))
  (define cp3 (list p3 green))
  (define cp4 (list p4 red))
  (define cp5 (list p5 blue))
  (define cp6 (list p6 green))
  (define cp7 (list p7 red))
  (define cp8 (list p8 blue))

  (define c9 (mean-color c1 c2 c3 c4))
  (define c10 (mean-color c5 c6 c7 c8))
  (define c11 (mean-color c1 c2 c5 c6))
  (define c12 (mean-color c3 c4 c7 c8))
  (define c13 (mean-color c1 c3 c5 c7))
  (define c14 (mean-color c2 c4 c6 c8))

  (define cp9 (list p9 c9))
  (define cp10 (list p10 c10))
  (define cp11 (list p11 c11))
  (define cp12 (list p12 c12))
  (define cp13 (list p13 c13))
  (define cp14 (list p14 c14))


  (list
    cp1 cp2 cp9
    cp2 cp4 cp9
    cp4 cp3 cp9
    cp3 cp1 cp9

    cp6 cp5 cp10
    cp8 cp6 cp10
    cp7 cp8 cp10
    cp5 cp7 cp10

    cp2 cp1 cp11
    cp1 cp5 cp11
    cp5 cp6 cp11
    cp6 cp2 cp11

    cp3 cp4 cp12
    cp4 cp8 cp12
    cp8 cp7 cp12
    cp7 cp3 cp12

    cp1 cp3 cp13
    cp3 cp7 cp13
    cp7 cp5 cp13
    cp5 cp1 cp13

    cp4 cp2 cp14
    cp2 cp6 cp14
    cp6 cp8 cp14
    cp8 cp4 cp14

    ))

(define colored-triangles
  (cube)
  #;
  (list
    (list 
      (list  1.0 0.0  0.0)
      (list 0.0 0.0 1.0 1.0)) ; blue
    (list 
      (list  0.0 0.0  0.0)
      (list 1.0 0.0 0.0 1.0)) ; red
    (list 
      (list -1.0 1.0 -1.0)
      (list 0.0 1.0 0.0 1.0)) ; green

    (list 
      (list -0.6 -1.0 -1.0)
      (list 0.0 0.0 1.0 1.0)) ; blue
    (list 
      (list -1.5 -1.0 1.0)
      (list 0.0 1.0 1.0 1.0)) ; teal
    (list 
      (list -1.2 -1.2 1.0)
      (list 1.0 0.0 1.0 1.0)) ; purple

    (list 
      (list -0.6 -1.0 -1.0)
      (list 0.0 0.0 1.0 1.0)) ; blue
    (list 
      (list -1.5 -1.0 1.0)
      (list 0.0 1.0 1.0 1.0)) ; teal
    (list 
      (list 1.2 -1.2 1.0)
      (list 1.0 0.0 1.0 1.0)) ; purple

    (list 
      (list 0.6 1.0 1.0)
      (list 0.0 0.0 1.0 1.0)) ; blue
    (list 
      (list -1.5 -1.0 1.0)
      (list 0.0 1.0 1.0 1.0)) ; teal
    (list 
      (list 1.2 -1.2 1.0)
      (list 1.0 0.0 1.0 1.0)) ; purple
    ))


(define triangles
  (map first colored-triangles))
(define colors
  (map second colored-triangles))


(define triangles-string
  (apply string-append (map 
    (lambda (x) (format "~e ," x)) (apply append triangles))))

(define colors-string
  (apply string-append (map 
    (lambda (x) (format "~e ," x)) (apply append colors))))

(define script-body 
  (apply string-append `("
  (function () {
    \"use strict\"

    let squareRotation = 0;

    function loadShader(gl, type, source) {
      const shader = gl.createShader(type);
    
      // Send the source to the shader object
      gl.shaderSource(shader, source);
    
      // Compile the shader program
      gl.compileShader(shader);
    
      // See if it compiled successfully
      if (!gl.getShaderParameter(shader, gl.COMPILE_STATUS)) {
        console.log(`Shader didn't compile: ${gl.getShaderInfoLog(shader)}`)
        gl.deleteShader(shader);
        return null
      }
    
      return shader;
    }

    function initPositionBuffer(gl) {
      // Create a buffer for the square's positions.
      const positionBuffer = gl.createBuffer();
    
      // Select the positionBuffer as the one to apply buffer
      // operations to from here out.
      gl.bindBuffer(gl.ARRAY_BUFFER, positionBuffer);
    
      // Now create an array of positions for the square.
      const positions = new Float32Array([
      "
      ,triangles-string
      "
         ]);
    
      // Now pass the list of positions into WebGL to build the
      // shape. 
      gl.bufferData(gl.ARRAY_BUFFER, positions, gl.STATIC_DRAW);
    
      return positionBuffer;
    }

    function initColorBuffer(gl) {
      const colors = [" ,colors-string "];
    
      const colorBuffer = gl.createBuffer();
      gl.bindBuffer(gl.ARRAY_BUFFER, colorBuffer);
      gl.bufferData(gl.ARRAY_BUFFER, new Float32Array(colors), gl.STATIC_DRAW);
    
      return colorBuffer;
    }

    function initBuffers(gl) {
      const positionBuffer = initPositionBuffer(gl);
      const colorBuffer = initColorBuffer(gl);
    
      return {
        position: positionBuffer,
        color: colorBuffer,
      };
    }

    function drawScene(gl, programInfo, buffers) {
      gl.clearColor(0.0, 0.0, 0.0, 1.0); // Clear to black, fully opaque
      gl.clearDepth(1.0); // Clear everything
      gl.enable(gl.DEPTH_TEST); // Enable depth testing
      gl.enable(gl.CULL_FACE);
      gl.depthFunc(gl.LEQUAL); // Near things obscure far things
    
      // Clear the canvas before we start drawing on it.
      gl.clear(gl.COLOR_BUFFER_BIT | gl.DEPTH_BUFFER_BIT);
    
      // Create a perspective matrix, a special matrix that is
      // used to simulate the distortion of perspective in a camera.
      // Our field of view is 45 degrees, with a width/height
      // ratio that matches the display size of the canvas
      // and we only want to see objects between 0.1 units
      // and 100 units away from the camera.
    
      const fieldOfView = (45 * Math.PI) / 180; // in radians
      const aspect = gl.canvas.clientWidth / gl.canvas.clientHeight;
      const zNear = 0.1;
      const zFar = 100.0;
      const projectionMatrix = mat4.create();
    
      // note: glMatrix always has the first argument
      // as the destination to receive the result.
      mat4.perspective(projectionMatrix, fieldOfView, aspect, zNear, zFar);
    
      // Set the drawing position to the 'identity' point, which is
      // the center of the scene.
      const modelViewMatrix = mat4.create();
    
      // Now move the drawing position a bit to where we want to
      // start drawing the square.
      mat4.translate(
        modelViewMatrix, // destination matrix
        modelViewMatrix, // matrix to translate
        [-0.0, 0.0, -6.0],
      ); // amount to translate

      mat4.scale(
        modelViewMatrix, // destination matrix
        modelViewMatrix, // matrix to scale
        [0.5 , 0.5 , 0.5],
      );

      mat4.rotate(
        modelViewMatrix, // destination matrix
        modelViewMatrix, // matrix to rotate
        squareRotation, // amount to rotate in radians
        [ -.8 , 1, 0],
      );
    
      // Tell WebGL how to pull out the positions from the position
      // buffer into the vertexPosition attribute.
      setPositionAttribute(gl, buffers, programInfo);
      setColorAttribute(gl, buffers, programInfo);
    
      // Tell WebGL to use our program when drawing
      gl.useProgram(programInfo.program);
    
      // Set the shader uniforms
      gl.uniformMatrix4fv(
        programInfo.uniformLocations.projectionMatrix,
        false,
        projectionMatrix,
      );
      gl.uniformMatrix4fv(
        programInfo.uniformLocations.modelViewMatrix,
        false,
        modelViewMatrix,
      );
    
      {
        const offset = 0;
        const vertexCount = " ,(format "~a" (length triangles)) ";
        gl.drawArrays(gl.TRIANGLES, offset, vertexCount);
      }
    }
    
    // Tell WebGL how to pull out the positions from the position
    // buffer into the vertexPosition attribute.
    function setPositionAttribute(gl, buffers, programInfo) {
      const numComponents = 3; // pull out 2 values per iteration
      const type = gl.FLOAT; // the data in the buffer is 32bit floats
      const normalize = false; // don't normalize
      const stride = 0; // how many bytes to get from one set of values to the next
      // 0 = use type and numComponents above
      const offset = 0; // how many bytes inside the buffer to start from
      gl.bindBuffer(gl.ARRAY_BUFFER, buffers.position);
      gl.vertexAttribPointer(
        programInfo.attribLocations.vertexPosition,
        numComponents,
        type,
        normalize,
        stride,
        offset,
      );
      gl.enableVertexAttribArray(programInfo.attribLocations.vertexPosition);
    }

    function setColorAttribute(gl, buffers, programInfo) {
      const numComponents = 4;
      const type = gl.FLOAT;
      const normalize = false;
      const stride = 0;
      const offset = 0;
      gl.bindBuffer(gl.ARRAY_BUFFER, buffers.color);
      gl.vertexAttribPointer(
        programInfo.attribLocations.vertexColor,
        numComponents,
        type,
        normalize,
        stride,
        offset,
      );
      gl.enableVertexAttribArray(programInfo.attribLocations.vertexColor);
    }

    function initShaderProgram(gl) {
      const vertexShader = loadShader(gl, gl.VERTEX_SHADER,
                                          document.getElementById(\"vertex-shader\").textContent);
      const fragmentShader = loadShader(gl, gl.FRAGMENT_SHADER, 
                                            document.getElementById(\"fragment-shader\").textContent);
    
      // Create the shader program
    
      const shaderProgram = gl.createProgram();
      gl.attachShader(shaderProgram, vertexShader);
      gl.attachShader(shaderProgram, fragmentShader);
      gl.linkProgram(shaderProgram);
    
      // If creating the shader program failed, alert
    
      if (!gl.getProgramParameter(shaderProgram, gl.LINK_STATUS)) {
        console.log(
          `Unable to initialize the shader program: ${gl.getProgramInfoLog(shaderProgram)}`,
        );
        return null;
      }
    
      return shaderProgram;
    }


    const canvas = document.getElementById(\"canvas\")
    const gl = canvas.getContext(\"webgl\")

    const shaderProgram = initShaderProgram(gl)

    const programInfo = {
      program: shaderProgram,
      attribLocations: {
        vertexPosition: gl.getAttribLocation(shaderProgram, \"aVertexPosition\"),
        vertexColor: gl.getAttribLocation(shaderProgram, \"aVertexColor\"),
      },
      uniformLocations: {
        projectionMatrix: gl.getUniformLocation(shaderProgram, \"uProjectionMatrix\"),
        modelViewMatrix: gl.getUniformLocation(shaderProgram, \"uModelViewMatrix\"),
      },
    };

    const buffers = initBuffers(gl);

    let lastTime = null;
    function render(nowTime) {
      if (lastTime == null) {
        lastTime = nowTime;
        squareRotation = 0;
      } else {
        const deltaTime = nowTime - lastTime;
        lastTime = nowTime;
        squareRotation += deltaTime * .0005;
      }

      drawScene(gl, programInfo, buffers);
      if (canvas.isConnected) {
        requestAnimationFrame(render)
      }
    }

    render()


  })()
  ")))


(define script-section
  `(
    (script ((id "vertex-shader") (type "x-shader/x-vertex")) ,vertex-shader)
    (script ((id "fragment-shader") (type "x-shader/x-fragment")) ,fragment-shader)
    (script ,script-body)))

(displayln
  (xexpr->string
    `(div
       (canvas ((id "canvas") (height "500") (width "500")))
       ,@script-section
       )))
