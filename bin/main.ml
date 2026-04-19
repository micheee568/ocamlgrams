open Tsdl


let main () =
 match Sdl.init Sdl.Init.video with
 | Error (`Msg e) -> Sdl.log "Init error: %s" e; exit 1
 | Ok () ->
     match Sdl.create_window_and_renderer ~w:800 ~h:600 Sdl.Window.windowed with
     | Error (`Msg e) -> Sdl.log "Window creation error: %s" e; exit 1
     | Ok (w, r) ->
         Sdl.set_window_title w "Anagrams Game";

         let rec loop () =
           let event = Sdl.Event.create () in
           if Sdl.poll_event (Some event) then begin
             match Sdl.Event.(get event typ) with
             | e when e = Sdl.Event.quit -> ()
             | _ -> loop ()        
           end else begin
             Sdl.set_render_draw_color r 50 50 150 255 |> ignore;
             Sdl.render_clear r |> ignore;
             Sdl.render_present r;
            
             Sdl.delay 16l;
             loop ()
           end
         in
         loop ();


         (* 5. Cleanup *)
         Sdl.destroy_renderer r;
         Sdl.destroy_window w;
         Sdl.quit ()


let () = main ()