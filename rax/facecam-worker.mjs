// Classic worker for the MediaPipe WASM loader. Fetch only pinned, public
// runtime assets, before accepting any camera frames. No frame queue.
const vision = 'https://cdn.jsdelivr.net/npm/@mediapipe/tasks-vision@0.10.21/';
const task = 'https://storage.googleapis.com/mediapipe-models/face_landmarker/face_landmarker/float16/1/face_landmarker.task';
const shoulders = 'https://storage.googleapis.com/mediapipe-models/pose_landmarker/pose_landmarker_lite/float16/1/pose_landmarker_lite.task';
async function asset(url, hash, signal) {
  const response = await fetch(url, { integrity:'sha384-' + hash, credentials:'omit', referrerPolicy:'no-referrer', signal });
  if (!response.ok) throw new Error('Facecam asset unavailable');
  return response.blob();
}

async function start() {
  const [{puppetPose, shoulderPose}, lib, loader, wasm, model, bodyModel] = await Promise.all([
    import('./facecam-pose.mjs'),
    asset(vision+'vision_bundle.mjs', 'ab4SY/+FR9msCvHcCTSMNxTZGzrlfQPZBytYVX2byeIYBx6TOui9vvsLeq9cZJW4'),
    asset(vision+'wasm/vision_wasm_internal.js', 'MMmkTwRjsrcocMM4i/voctUk/2bgv860D1e8/H8lZlWQwII8hBPhO8nZRfVDWErY'),
    asset(vision+'wasm/vision_wasm_internal.wasm', '5CHiizcG3SmHE9yb31ynp58+HxhuoCVp7RUsTP9sjbx28ItTh3QvnzETYPbiCp5U'),
    asset(task, 'tYQh+yJE8llY+zO4RviZmWaSKs5W9tsB0ix5rjQVpF5/CLTqmwtP7bYtkUi2w65P'),
    asset(shoulders, '3Wk9dvRYo36b3Nc9xVjKamb4wCKt9FwiPjcHKfrvyJL/jXoGs+uRLnii6yjWLKul',
      AbortSignal.timeout?.(15000)).catch(()=>null),
  ]);
  const urls = [lib, loader, wasm].map(blob => URL.createObjectURL(blob));
  let tracker, body;
  try {
    const {FaceLandmarker, PoseLandmarker} = await import(urls[0]);
    const files = {wasmLoaderPath:urls[1], wasmBinaryPath:urls[2]};
    tracker = await FaceLandmarker.createFromOptions(files, {
      baseOptions:{modelAssetBuffer:new Uint8Array(await model.arrayBuffer()), delegate:'CPU'},
      runningMode:'VIDEO', numFaces:1, minFaceDetectionConfidence:.45, minTrackingConfidence:.55,
      outputFaceBlendshapes:true, outputFacialTransformationMatrixes:true,
    });
    // Shoulder tracking is optional. A missing model must not take the
    // eyes and mouth offline.
    if (bodyModel) try {
      body = await PoseLandmarker.createFromOptions(files, {
        baseOptions:{modelAssetBuffer:new Uint8Array(await bodyModel.arrayBuffer()), delegate:'CPU'},
        runningMode:'VIDEO', numPoses:1, minPoseDetectionConfidence:.45, minPosePresenceConfidence:.45,
      });
    } catch { body = null; }
  } finally {
    for (const url of urls) URL.revokeObjectURL(url);
  }
  let lastBody = -Infinity, joints;
  self.onmessage = ({data:{image, at}}) => {
    try {
      const face = tracker.detectForVideo(image, at);
      const pose = puppetPose(face);
      // Reuse the same bitmap. The shoulders can move at a slower rate
      // than a blink, so only run the second detector about 12 times/s.
      if (!pose) {
        joints = null;
        lastBody = -Infinity;
      } else if (body && at-lastBody >= 80) {
        lastBody = at;
        try {
          joints = shoulderPose(body.detectForVideo(image, at), image.width, image.height, face.faceLandmarks?.[0]?.[1]);
        } catch { body = joints = null; }
      }
      if (pose && joints) Object.assign(pose, joints);
      self.postMessage({pose});
    } catch {
      self.postMessage({error:true});
    } finally {
      image.close();
    }
  };
  self.postMessage({ready:true, shoulders:!!body});
}
start().catch(() => self.postMessage({error:true}));
