(module prog racket/base
  (require xml)
  (require racket/list racket/match racket/port)
  (require endobson-utils/hex-bytes)
  (require base64)
  (require openssl/sha1)
  (require "../examples/mesh.rkt")

  (define (mean vs)
    (/ (for/sum ([v vs]) v) (length vs)))

  (define vertex-shader "
    attribute vec4 aVertexPosition;
    attribute vec4 aVertexColor;
    attribute vec3 aVertexNormal;
    uniform mat4 uModelViewMatrix;
    uniform mat4 uProjectionMatrix;

    varying lowp vec4 vColor;

    void main() {
      gl_Position = uProjectionMatrix * uModelViewMatrix * aVertexPosition;
      vec4 vNormal = vec4(aVertexNormal , 0.0);
      vec4 vNormalWorld = uModelViewMatrix * vNormal;
      vec3 lightDirection = normalize(vec3(-1.0, 1.0 , 1.0));
      float lightAmount = max(dot(lightDirection, vNormalWorld.xyz) , 0.0);
      vColor = vec4(aVertexColor.xyz * lightAmount * .8 + aVertexColor.xyz * .2 , 1.0);
    }
    ")
  (define fragment-shader "
    varying lowp vec4 vColor;
    // varying lowp vec4 vNormal;

    void main() {
      gl_FragColor = vColor;
    }
    ")


  (define (mean-point . args)
    (apply point (apply map (lambda args (mean args))
                            (map point-components args))))

  (define (mean-displacement . args)
    (apply displacement (apply map (lambda args (mean args))
                                   (map displacement-components args))))

  (define (mean-color . args)
    (apply color (apply map (lambda args (mean args))
                        (map color-components args))))

  (define (shift-point p d)
    (match-define (point px py pz) p)
    (match-define (displacement dx dy dz) d)
    (point (+ px dx) (+ py dy) (+ pz dz)))

  (define (displacement-scale d s)
    (match-define (displacement dx dy dz) d)
    (displacement (* dx s) (* dy s) (* dz s)))


  (define (quad->four-tris q)
    (match-define (quad (and t1 (triangle-point p1 n1 c1))
                        (and t2 (triangle-point p2 n2 c2))
                        (and t3 (triangle-point p3 n3 c3))
                        (and t4 (triangle-point p4 n4 c4))) q)
    (define p5 (mean-point p1 p2 p3 p4))
    (define n5 (mean-displacement n1 n2 n3 n4))
    (define c5 (mean-color c1 c2 c3 c4))
    (define t5 (triangle-point p5 n5 c5))
    (list
      (triangle t1 t2 t5)
      (triangle t2 t3 t5)
      (triangle t3 t4 t5)
      (triangle t4 t1 t5)))

  (define cube
    (let ()
      (lambda (size center fill-color)
        (match-define (point x y z) center)

        (define corner-directions
          (build-vector 8
            (lambda (i)
              (displacement
                (if (bitwise-bit-set? i 2) 1.0 -1.0)
                (if (bitwise-bit-set? i 1) 1.0 -1.0)
                (if (bitwise-bit-set? i 0) 1.0 -1.0)))))

        (define face-directions
          (vector
            (displacement -1.0  0.0  0.0)
            (displacement  1.0  0.0  0.0)
            (displacement  0.0 -1.0  0.0)
            (displacement  0.0  1.0  0.0)
            (displacement  0.0  0.0 -1.0)
            (displacement  0.0  0.0  1.0)))

        (define corners
          (for/vector ([d corner-directions])
            (shift-point center (displacement-scale d size))))

        (define colors (vector fill-color fill-color fill-color fill-color
                               fill-color fill-color fill-color fill-color))

        (define ((mk-pt n) i)
          (triangle-point (vector-ref corners i) n (vector-ref colors i)))

        (define (make-face norm i1 i2 i3 i4)
          (define (make-pt i)
            (triangle-point (vector-ref corners i) norm (vector-ref colors i)))
          (quad (make-pt i1) (make-pt i2) (make-pt i3) (make-pt i4)))

        (define faces
          (list
            (make-face (displacement -1.0   0.0  0.0) 0 1 3 2)
            (make-face (displacement  1.0   0.0  0.0) 4 6 7 5)
            (make-face (displacement  0.0  -1.0  0.0) 1 0 4 5)
            (make-face (displacement  0.0   1.0  0.0) 3 7 6 2)
            (make-face (displacement  0.0   0.0 -1.0) 0 2 6 4)
            (make-face (displacement  0.0   0.0  1.0) 3 1 5 7)
            ))

        (flatten-scene (map (lambda (q) (tri-mesh (quad->four-tris q))) faces)))))

  (define marched-corner
    (let ()
      (define inner-facing-corner1
        (triangle
          (triangle-point (point -5  5 0) (displacement 1.0 0 0) (color 1.0 1.0 1.0 1.0))
          (triangle-point (point -5 10 5)  (displacement 1.0 0 0) (color 1.0 1.0 1.0 1.0))
          (triangle-point (point  0  5 5)  (displacement 1.0 0 0) (color 1.0 1.0 1.0 1.0))
          ))
    
      (define outer-facing-corner1
        (triangle
          (triangle-p2 inner-facing-corner1)
          (triangle-p1 inner-facing-corner1)
          (triangle-p3 inner-facing-corner1)))

      (flatten-scene
        (list
          (tri-mesh (list inner-facing-corner1 outer-facing-corner1))
          (cube .2 (point -5  5 -5) (color 1.0 0.0 0.0 1.0))
          (cube .2 (point -5  5  5) (color 0.0 1.0 0.0 1.0))
          (cube .2 (point -5 15 -5) (color 1.0 0.0 0.0 1.0))
          (cube .2 (point -5 15  5) (color 1.0 0.0 0.0 1.0))
          (cube .2 (point  5  5 -5) (color 1.0 0.0 0.0 1.0))
          (cube .2 (point  5  5  5) (color 1.0 0.0 0.0 1.0))
          (cube .2 (point  5 15 -5) (color 1.0 0.0 0.0 1.0))
          (cube .2 (point  5 15  5) (color 1.0 0.0 0.0 1.0))))))

  (define marched-edge
    (let ()
      (define inner-facing1
        (triangle
          (triangle-point (point -5  5 0) (displacement 1.0 0 0) (color 1.0 1.0 1.0 1.0))
          (triangle-point (point -5 15 0) (displacement 1.0 0 0) (color 1.0 1.0 1.0 1.0))
          (triangle-point (point  0  5 5) (displacement 1.0 0 0) (color 1.0 1.0 1.0 1.0))
          ))
      (define inner-facing2
        (triangle
          (triangle-point (point -5 15 0) (displacement 1.0 0 0) (color 1.0 1.0 1.0 1.0))
          (triangle-point (point  0 15 5)  (displacement 1.0 0 0) (color 1.0 1.0 1.0 1.0))
          (triangle-point (point  0 5  5)  (displacement 1.0 0 0) (color 1.0 1.0 1.0 1.0))
          ))

    
      (define outer-facing1
        (triangle
          (triangle-p2 inner-facing1)
          (triangle-p1 inner-facing1)
          (triangle-p3 inner-facing1)))

      (define outer-facing2
        (triangle
          (triangle-p2 inner-facing2)
          (triangle-p1 inner-facing2)
          (triangle-p3 inner-facing2)))

      (flatten-scene
        (list
          (tri-mesh (list inner-facing1 inner-facing2 outer-facing1 outer-facing2))
          (cube .2 (point -5  5 -5) (color 1.0 0.0 0.0 1.0))
          (cube .2 (point -5  5  5) (color 0.0 1.0 0.0 1.0))
          (cube .2 (point -5 15 -5) (color 1.0 0.0 0.0 1.0))
          (cube .2 (point -5 15  5) (color 0.0 1.0 0.0 1.0))
          (cube .2 (point  5  5 -5) (color 1.0 0.0 0.0 1.0))
          (cube .2 (point  5  5  5) (color 1.0 0.0 0.0 1.0))
          (cube .2 (point  5 15 -5) (color 1.0 0.0 0.0 1.0))
          (cube .2 (point  5 15  5) (color 1.0 0.0 0.0 1.0))))))

  (define marched-face-corners
    (let ()
      (define inner-facing-corner1
        (triangle
          (triangle-point (point -5  5 0) (displacement 1.0 0 0) (color 1.0 1.0 1.0 1.0))
          (triangle-point (point -5 10 5)  (displacement 1.0 0 0) (color 1.0 1.0 1.0 1.0))
          (triangle-point (point  0  5 5)  (displacement 1.0 0 0) (color 1.0 1.0 1.0 1.0))
          ))
    
      (define outer-facing-corner1
        (triangle
          (triangle-p2 inner-facing-corner1)
          (triangle-p1 inner-facing-corner1)
          (triangle-p3 inner-facing-corner1)))

      (define inner-facing-corner2
        (triangle
          (triangle-point (point -5  15 0) (displacement 1.0 0 0) (color 1.0 1.0 1.0 1.0))
          (triangle-point (point -5  10 -5)  (displacement 1.0 0 0) (color 1.0 1.0 1.0 1.0))
          (triangle-point (point  0  15 -5)  (displacement 1.0 0 0) (color 1.0 1.0 1.0 1.0))
          ))
    
      (define outer-facing-corner2
        (triangle
          (triangle-p2 inner-facing-corner2)
          (triangle-p1 inner-facing-corner2)
          (triangle-p3 inner-facing-corner2)))


      (flatten-scene
        (list
          (tri-mesh (list inner-facing-corner1 outer-facing-corner1
                          inner-facing-corner2 outer-facing-corner2))
          (cube .2 (point -5  5 -5) (color 1.0 0.0 0.0 1.0))
          (cube .2 (point -5  5  5) (color 0.0 1.0 0.0 1.0))
          (cube .2 (point -5 15 -5) (color 0.0 1.0 0.0 1.0))
          (cube .2 (point -5 15  5) (color 1.0 0.0 0.0 1.0))
          (cube .2 (point  5  5 -5) (color 1.0 0.0 0.0 1.0))
          (cube .2 (point  5  5  5) (color 1.0 0.0 0.0 1.0))
          (cube .2 (point  5 15 -5) (color 1.0 0.0 0.0 1.0))
          (cube .2 (point  5 15  5) (color 1.0 0.0 0.0 1.0))))))
    


  (define (in-volume? x y z)
    (define dy (- 10 y))
    (< (+ (* dy dy) (* x x) (* z z)) 64))

  (define (in-volume/torus? x y z)
    (define dy (- 10 y))
    (define origin-distance (sqrt (+ (* dy dy) (* x x) (* z z))))
    (define xy-distance (sqrt (+ (* dy dy) (* x x))))
    (define z-distance (sqrt (+ (* z z))))
    (define z-signed-distance (- z-distance 2.5))
    (define xy-signed-distance (- xy-distance 7.5))
    (< (+ (abs xy-signed-distance) z-signed-distance) 0))

  (define (torus-distance x y z)
    (define dy (- 10 y))
    (define origin-distance (sqrt (+ (* dy dy) (* x x) (* z z))))
    (define xy-distance (sqrt (+ (* dy dy) (* x x))))
    (define z-distance (sqrt (+ (* z z))))
    (define z-signed-distance (- z-distance 2.5))
    (define xy-signed-distance (- xy-distance 7.5))
    (+ (abs xy-signed-distance) z-signed-distance))


  (define last-time (current-inexact-monotonic-milliseconds))
  (define (split-time)
    (define start last-time)
    (define now (current-inexact-monotonic-milliseconds))
    (set! last-time now)
    (- now start))

  (eprintf "Making scene~n")

  (define x-min -10)
  (define x-max 10)
  (define y-min 0)
  (define y-max 20)
  (define z-min -10)
  (define z-max 10)

  (define stride 1)
  (define corner-grid
    (for/vector ([x (in-inclusive-range x-min x-max stride)])
      (for/vector ([y (in-inclusive-range y-min y-max stride)])
        (for/vector ([z (in-inclusive-range y-min y-max stride)])
          (torus-distance x y z)))))

  (define scene
    (flatten-scene
      (list
        #;
        (for*/list ([x (in-inclusive-range x-min x-max )]
                    [y (in-inclusive-range y-min y-max 5)]
                    [z (in-inclusive-range z-min z-max 5)]
                    ;#:when (in-volume? x y z)
                    #:when #t)
          (define xp (/ (- x x-min) (- x-max x-min)))
          (define yp (/ (- y y-min) (- y-max y-min)))
          (define zp (/ (- z z-min) (- z-max z-min)))
          (cube .20 (point x y z) (color (+ yp .3) (+ xp .3) (+ zp .3) 1.0))
          )
        #;
        (cube 20 (point 0 -20 0) (color 1.0 0.0 0.0 1.0))
        ;marched-corner
        ;marched-edge
        ;marched-face-corners
        (for*/list ([x (in-inclusive-range x-min x-max 1)]
                    [y (in-inclusive-range y-min y-max 1)]
                    [z (in-inclusive-range z-min z-max 1)]
                    #:when (in-volume/torus? x y z)
                    #:when #t)
          (define xp (/ (- x x-min) (- x-max x-min)))
          (define yp (/ (- y y-min) (- y-max y-min)))
          (define zp (/ (- z z-min) (- z-max z-min)))
          (define c 
            (if (in-volume/torus? x y z)
                (color 1.0 0.0 0.0 1.0)
                (color 1.0 0.0 0.0 1.0)))
          (cube .20 (point x y z) c))


        )))
  (eprintf "Done Making scene ~a ~n" (split-time))

  (define ordered-points
    (for*/list ([t (tri-mesh-triangles scene)]
                [p (triangle-points t)])
      p))

  (eprintf "Done Making points ~a ~a ~n" (length ordered-points) (split-time))


  (define triangles-bytestring
    (let ()
      (define bs (make-bytes (* 12 (length ordered-points))))
      (for ([pt ordered-points] [i (in-naturals)])
        (match-define (point x y z) (triangle-point-location pt))
        (real->floating-point-bytes x 4 #f bs (+ (* i 12) 0))
        (real->floating-point-bytes y 4 #f bs (+ (* i 12) 4))
        (real->floating-point-bytes z 4 #f bs (+ (* i 12) 8)))
      bs))

  (define colors-bytestring
    (let ()
      (define bs (make-bytes (* 16 (length ordered-points))))
      (for ([pt ordered-points] [i (in-naturals)])
        (match-define (color r g b a) (triangle-point-color pt))
        (real->floating-point-bytes r 4 #f bs (+ (* i 16) 0))
        (real->floating-point-bytes g 4 #f bs (+ (* i 16) 4))
        (real->floating-point-bytes b 4 #f bs (+ (* i 16) 8))
        (real->floating-point-bytes a 4 #f bs (+ (* i 16) 12)))
      bs))

  (define normals-bytestring
    (let ()
      (define bs (make-bytes (* 12 (length ordered-points))))
      (for ([pt ordered-points] [i (in-naturals)])
        (match-define (displacement x y z) (triangle-point-normal pt))
        (real->floating-point-bytes x 4 #f bs (+ (* i 12) 0))
        (real->floating-point-bytes y 4 #f bs (+ (* i 12) 4))
        (real->floating-point-bytes z 4 #f bs (+ (* i 12) 8)))
      bs))

  (eprintf "Done Making strings ~a ~n" (split-time))

  (define script-bodies
    `("
    (async function () {
      \"use strict\"

      await 0;

      const positions = new Float32Array(
        await (await fetch(document.getElementById(\"vertices\").src)).arrayBuffer());
      const colors = new Float32Array(
        await (await fetch(document.getElementById(\"colors\").src)).arrayBuffer());
      const normals2 = new Float32Array(
        await (await fetch(document.getElementById(\"normals\").src)).arrayBuffer());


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

        // Now pass the list of positions into WebGL to build the
        // shape.
        gl.bufferData(gl.ARRAY_BUFFER, positions, gl.STATIC_DRAW);

        return positionBuffer;
      }

      function initColorBuffer(gl) {
        const colorBuffer = gl.createBuffer();
        gl.bindBuffer(gl.ARRAY_BUFFER, colorBuffer);
        gl.bufferData(gl.ARRAY_BUFFER, colors, gl.STATIC_DRAW);
        return colorBuffer;
      }

      function initNormalBuffer(gl) {
        const normalBuffer = gl.createBuffer();
        gl.bindBuffer(gl.ARRAY_BUFFER, normalBuffer);
        gl.bufferData(gl.ARRAY_BUFFER, normals2, gl.STATIC_DRAW);
        return normalBuffer;
      }

      function initBuffers(gl) {
        const positionBuffer = initPositionBuffer(gl);
        const colorBuffer = initColorBuffer(gl);
        const normalBuffer = initNormalBuffer(gl);

        return {
          position: positionBuffer,
          color: colorBuffer,
          normal: normalBuffer,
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

        var view_width = gl.canvas.clientWidth/2;
        var view_height = gl.canvas.clientHeight;

        gl.viewport(0 , 0 , view_width , view_height)

        const fieldOfView = (45 * Math.PI) / 180; // in radians
        const aspect = view_width / view_height;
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
          [-0.0, -10.0, -50.0],
        ); // amount to translate

        mat4.rotate(
          modelViewMatrix, // destination matrix
          modelViewMatrix, // matrix to rotate
          squareRotation, // amount to rotate in radians
          [ -0.0 , 1, 0],
        );

        // Tell WebGL how to pull out the positions from the position
        // buffer into the vertexPosition attribute.
        setPositionAttribute(gl, buffers, programInfo);
        setColorAttribute(gl, buffers, programInfo);
        setNormalAttribute(gl, buffers, programInfo);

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

        gl.viewport(0 , 0 , view_width , view_height)
        {
          const offset = 0;
          const vertexCount = " ,(format "~a" (length ordered-points)) ";
          gl.drawArrays(gl.TRIANGLES, offset, vertexCount);
        }


        const projectionMatrix2 = mat4.create();
        mat4.perspective(projectionMatrix2, fieldOfView, aspect, zNear, zFar);
        mat4.rotate(
          projectionMatrix2, // destination matrix
          projectionMatrix2, // matrix to rotate
          0.5, // amount to rotate in radians
          [ 1.0 , 0.0, 0],
        );

        mat4.translate(
          projectionMatrix2, // destination matrix
          projectionMatrix2, // matrix to translate
          [0.0, -30.0, 0.0],
        ); // amount to translate


        gl.uniformMatrix4fv(
          programInfo.uniformLocations.projectionMatrix,
          false,
          projectionMatrix2,
        );

        gl.viewport(view_width , 0 , view_width , view_height)
        {
          const offset = 0;
          const vertexCount = " ,(format "~a" (length ordered-points)) ";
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

      function setNormalAttribute(gl, buffers, programInfo) {
        const numComponents = 3;
        const type = gl.FLOAT;
        const normalize = false;
        const stride = 0;
        const offset = 0;
        gl.bindBuffer(gl.ARRAY_BUFFER, buffers.normal);
        gl.vertexAttribPointer(
          programInfo.attribLocations.vertexNormal,
          numComponents,
          type,
          normalize,
          stride,
          offset,
        );
        gl.enableVertexAttribArray(programInfo.attribLocations.vertexNormal);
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
          vertexNormal: gl.getAttribLocation(shaderProgram, \"aVertexNormal\"),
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
          squareRotation = 0.0;
        } else {
          const deltaTime = nowTime - lastTime;
          lastTime = nowTime;
          squareRotation += deltaTime * .0002;
        }

        drawScene(gl, programInfo, buffers);
        if (canvas.isConnected) {
          requestAnimationFrame(render)
        }
      }

      render()


    })()
    "))


  (eprintf "Done Making body ~a~n" (split-time))


  (define script-section
    `(
      (script ((id "vertex-shader") (type "x-shader/x-vertex")) ,vertex-shader)
      (script ((id "fragment-shader") (type "x-shader/x-fragment")) ,fragment-shader)
      (script ((id "vertices") (type "x-data/floating-point")
               (src ,(string-append "data:;base64,"
                       (bytes->string/utf-8 (base64-encode triangles-bytestring))))))
      (script ((id "colors") (type "x-data/floating-point")
               (src ,(string-append "data:;base64,"
                       (bytes->string/utf-8 (base64-encode colors-bytestring))))))
      (script ((id "normals") (type "x-data/floating-point")
               (src ,(string-append "data:;base64,"
                       (bytes->string/utf-8 (base64-encode normals-bytestring))))))
      (script ,@script-bodies)))
  (eprintf "Done Making xexpr ~a~n" (split-time))

  (define output-xml
    (xexpr->xml
      `(div
         (canvas ((id "canvas") (height "700") (width "1700")))
         ,@script-section
         )))
  (eprintf "Done xmling xexpr ~a ~n" (split-time))
  (write-xml/content output-xml)
  (eprintf "Done displaying xexpr ~a~n" (split-time)))
(require 'prog)
