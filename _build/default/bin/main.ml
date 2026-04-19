open Tsdl


let main () =
 (* 1. Initialize SDL2 Video subsystem *)
 match Sdl.init Sdl.Init.video with
 | Error (`Msg e) -> Sdl.log "Init error: %s" e; exit 1
 | Ok () ->
     (* 2. Create Window and Renderer *)
     (* w: width, h: height *)
     match Sdl.create_window_and_renderer ~w:800 ~h:600 Sdl.Window.windowed with
     | Error (`Msg e) -> Sdl.log "Window creation error: %s" e; exit 1
     | Ok (w, r) ->
         Sdl.set_window_title w "Anagrams Game";


         (* 3. The Main Loop *)
         let rec loop () =
           let event = Sdl.Event.create () in
           if Sdl.poll_event (Some event) then begin
             match Sdl.Event.(get event typ) with
             | e when e = Sdl.Event.quit -> () (* Stop looping if user closes window *)
             | _ -> loop ()          (* Continue for other events *)
           end else begin
             (* 4. Drawing code goes here *)
             Sdl.set_render_draw_color r 50 50 150 255 |> ignore; (* Dark Blue *)
             Sdl.render_clear r |> ignore;
             Sdl.render_present r;
            
             Sdl.delay 16l; (* Roughly 60 FPS to save CPU *)
             loop ()
           end
         in
         loop ();


         (* 5. Cleanup *)
         Sdl.destroy_renderer r;
         Sdl.destroy_window w;
         Sdl.quit ()


let () = main ()