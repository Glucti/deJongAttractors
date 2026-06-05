let width = 1500
let height = 2000

let a = 1.641
let b = 1.902
let c = 0.316
let d = 1.525

(* the step function as defined by De Jong *)
let step a b c d (x, y) = 
  let x' = sin (a *. y) -. cos (b *. x) in
  let y' = sin (c *. x) -. cos (d *. y) in
  (x', y')

(* histogram, which is a grid of "counters", run the step funciton, and for the counter at (x,y) output, increment that point*)
let hist = Array.make ( width * height ) 0.0

(* we need to increment the histogram, note that sin and cos are functions bounded between -1 and 1 as we subtract them we get our output range as -2 to 2 *)
(* we need to map that to our pixel coordinates that are starting (0, 0) (top left) so we need to normalize from 0 to 1, and multiply by height/width, also need to invert the y axis to the pixel y axis that grows downwards *)

let increment hist x y = 
  let px = int_of_float ((y +. 2.0) /. 4.0  *. float_of_int width) in
  let py = int_of_float ((-.x +. 2.0) /. 4.0 *. float_of_int height) in
  if px >= 0 && px < width && py >= 0 && py < height then
    hist.(py * width + px) <- hist.(py * width + px) +. 1.0


let rec iter n (x, y) = 
  if n = 0 then ()
  else 
    let (x', y') = step a b c d (x, y) in
    increment hist x' y';
    iter (n - 1) (x', y')

let norm hist = 
  let logged = Array.map (fun v -> log (1.0 +. v)) hist in 
  let big_boe = Array.fold_left max 0.0 logged in
  Array.map (fun v -> v /. big_boe) logged

let lerp a b t = a +. (b -. a) *. t

let color_map v =
  let v' = v ** 0.6 in
  (* white → navy → cyan *)
  if v' < 0.5 then
    let t = v' *. 2.0 in
    let r = int_of_float (lerp 255.0 10.0 t) in
    let g = int_of_float (lerp 255.0 20.0 t) in
    let b = int_of_float (lerp 255.0 80.0 t) in
    (r, g, b)
  else
    let t = (v' -. 0.5) *. 2.0 in
    let r = int_of_float (lerp 10.0 0.0 t) in
    let g = int_of_float (lerp 20.0 220.0 t) in
    let b = int_of_float (lerp 80.0 255.0 t) in
    (r, g, b)
  
  
let () = 
  iter 100_000_000 (0.0, 0.0);
  let normalized = norm hist in
  let oc = open_out "output.ppm" in 
  Printf.fprintf oc "P6\n%d %d\n255\n" width height;
  Array.iter (fun v -> 
    let (r, g, b) = color_map v in
    output_byte oc r;
    output_byte oc g; 
    output_byte oc b;
  ) normalized;
  close_out oc

  














