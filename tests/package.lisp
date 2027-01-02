(in-package :cl-user)

;;; The world exports nothing, so everything the tests need is listed here.

(defpackage :net.diesenbacher.the-world-tests
  (:use :cl)
  (:nicknames :the-world-tests)
  (:import-from :parachute
                #:define-test #:true #:false #:is #:isnt #:fail)
  (:import-from :the-world
                ;; features
                #:+features+ #:feature-p
                ;; network
                #:open-party #:join-party #:start-party #:leave-party #:advance-party
                #:attend #:participants #:problem #:notices #:guests #:connection
                #:waiting-for #:text-to-data #:data-to-text #:plain-text-p
                #:order-valid-p #:+shared-orders+ #:+rules+ #:rules-checksum
                #:search-games #:stop-search #:found-games #:split-address
                #:add-guest #:remove-guest #:human-p #:submit-pause #:paused-by
                ;; sounds and options
                #:+sounds+ #:+played-sounds+ #:sound-property #:due-p #:play-sound #:change-volume
                #:+volume+ #:+full-screen-p+ #:save-options #:read-options #:options-area
                #:options-buttons #:slider-value #:new-enemies
                ;; session
                #:session #:host-session #:guest-session #:submit-order
                #:advance-session #:receive-message #:messages #:different-p
                #:host-step #:step-number #:pending-seconds #:checksum #:world-checksum
                #:+guest-delay+ #:+check-seconds+ #:+guest-patience+
                ;; chance
                #:chance #:make-chance #:random-seed #:next-bits #:chance-below
                #:chance-part
                ;; resources
                #:+resources+ #:+hidden-resources+ #:resource #:resources
                #:affordable-p #:pay #:vary-resources
                ;; map
                #:+tiles+ #:+overlays+ #:kind-property #:playfield #:field #:size
                #:make-tile #:get-tile #:change-tile #:height-in-feet
                #:kind #:coords #:height #:overlay
                #:owner #:seconds-left #:finished-p #:queue
                ;; players and actors
                #:make-players #:color #:id #:hungry-p
                #:+actors+ #:actor #:status #:location #:previous-location #:way
                #:task #:task-seconds #:can-enter-p #:seconds-to-cross
                #:get-actors #:all-actors #:remove-actor #:place-actor #:standing-actors #:move-actor
                ;; world
                #:world #:players #:actors #:buildings #:moving-actors
                #:make-world #:step-world #:advance-world #:+seconds-per-step+
                #:reachable-coords #:clamp
                ;; movement
                #:+directions+ #:distance #:accessible-p #:legal-step-p
                #:find-way #:send-actors #:advance-actors
                ;; exploring
                #:known-p #:visible-p #:visible #:object-known-p #:watch #:visible-number
                #:think-of-exploring #:scouts #:unknown-place #:warrior-steps
                #:groups #:remember-group #:select-group #:group-numbers
                #:handle-number #:show-actors #:best-center #:in-view-p #:home-building #:show-home #:group-pace #:move-together
                #:move-mist #:mist #:shown-actors #:shown-building #:tile-owners
                #:owner-text #:player-list-text #:show-next-player #:shown-player
                #:+sight-distance+ #:sight #:explore #:explored-p
                #:explored-number
                ;; buildings and tasks
                #:+queue-max+ #:place-building #:trainable-kinds #:train-problem
                #:find-crew #:remove-dead
                #:trading-partner-p #:trade-problem #:trade-route #:caravans-of #:+trade-rate+ #:trade-factor #:trade-profit
                #:home-outpost #:oldest-building
                #:trade-routes #:route-way #:route-parts #:mixed-color #:building-activity
                #:+legend+ #:legend-places #:legend-rows #:legend-start #:scroll-legend #:scrollbar-thumb
                #:scrollbar-first #:legend-open-p
                #:+tasks+ #:buildable-kinds #:build-problem #:missing-needs #:harvested #:repair-problem #:repair-cost
                #:weight #:capacity #:carried-weight #:free-capacity #:boardable-p
                #:passengers #:carrier #:rider #:useful-in-p #:can-build-p #:with-mounts #:mounts-at #:+seats+ #:+constant-motions+ #:constant-motion #:anchored-p #:anchor-problem #:board
                #:landing-places #:load-text #:leave-text #:can-unload-p
                #:type-letter #:delete-letter #:change-name #:complete-name
                #:key-choice
                #:garbage-p #:clearing-problem #:leave-garbage #:think-of-clearing
                #:seen-by #:find-site
                #:+repair-rate+ #:known-resource
                #:searched-p #:searched #:area-coords #:searchable-coords
                ;; economy
                #:+gathering+ #:gatherable-kinds #:gather-problem #:think-of-gathering #:missing-by-hand
                #:harvest-rates #:product #:actor-product #:products-in-work #:product-problem #:current-product #:workers #:paused-p #:exhausted-p
                ;; attacks
                #:+attacks+ #:+alert-distance+ #:+healing-rate+ #:+shot-rest+
                #:attack-property #:attacks #:warrior-p #:life #:max-life
                #:alive-p #:hurt-p #:defeated-p #:target #:recharging #:slowness
                #:attack-reaches-p #:shots #:set-target
                ;; orders
                #:execute-order
                ;; computer
                #:+actors-per-farm+ #:actors-fed #:actors-number #:+computer-farms+ #:+computer-dragons+
                #:wanted-buildings #:wanted-stock #:leaves-place-p #:+computer-farmers+ #:+computer-plan+ #:+computer-searchers+
                #:add-computer #:think #:land #:player-actors #:player-buildings
                #:missing-buildings #:think-of-producing #:think-of-repairing #:saved-for-building #:leaves-savings-p #:warriors
                #:+computer-guards+ #:+computer-army+ #:think-of-attacking
                #:home #:closest-farmer
                ;; geography and ships of the computer
                #:world-geography #:coasts #:land-at #:land-size #:sea-at #:sea-size
                #:+island-size+ #:+computer-sea+ #:+computer-island+
                #:+computer-crew+ #:sea-needed-p #:find-harbour-site
                #:think-of-harbour #:find-destination
                #:islands-p #:switch-islands
                ;; sights
                #:+sights+ #:+sight-images+ #:chance-number #:current-sight
                #:+glimpses+ #:+glimpse-pause+ #:current-glimpse #:glimpse-parts
                #:shown-glimpse #:visible-sight #:shown-building-glimpse #:spot-color #:rotation #:upright #:upright-at-tile #:upright-place #:map-place #:screen-place
                #:tile-corner #:turn-map #:center-map-at #:actor-place #:popup-sides #:snapped-rotation #:tiles-currently-visible
                #:compass-center #:compass-direction #:compass-ground #:click-compass #:compass-click #:turning #:double-click-p
                #:edge-direction #:scroll-map #:+edge-speed+ #:+build-order+ #:build-actions #:moving-and-still-water #:turned #:span
                #:fading #:sight-poses #:white-area #:ground-pixels
                ;; game
                #:+player-colors+ #:+band-color+ #:allied-p #:faction #:enemy-p #:computers
                #:default-participants #:change-number #:change-color
                #:switch-faction #:opponents-p #:max-computers #:start-game
                ;; start screen
                #:start-buttons #:start-panel-area #:choose #:chosen-p #:faction-text
                #:possible-numbers #:take-name
                ;; lobby and the view of a network game
                #:join-buttons #:game-texts #:choose-in-lobby #:host-note #:own-index #:rename-player
                #:saved-participants #:saved-p #:take-place #:leave-place #:host-index
                #:guest-index #:offer-saved-game
                #:without-guests #:unique-name #:+name-length+ #:+port+
                #:make-party-view #:current-view #:pause-text #:give-order #:party
                ;; gui
                #:view #:selected-tile #:selected-actors #:selected-building
                #:popup-tile #:tile-entries #:popup-entries #:+popup-rows+
                #:click-tile #:click-popup #:select-area #:select-building #:entry-selected-p #:framed-p
                #:popup-actors
                #:click-action #:needs-text #:show-message #:message-texts #:show-news #:+message-rows+ #:+tile-frame+ #:+tile-frame-zoom+ #:tile-frame-opacity #:send-on #:send-to-tile
                #:news #:news-since #:add-news #:+news-size+ #:+building-glimpses+
                #:+message-seconds+ #:click-target #:current-action
                #:action-problem #:action-text
                #:jump #:jump-height #:+jump-seconds+ #:drawn-location
                #:actor-center
                #:dashes #:path-points #:path-parts #:path-targets
                #:tile-symbols #:+ripples+ #:+ripple-tiles+ #:+rippling-kinds+ #:ripple-source
                #:ripple-source-area #:seen-p #:clear-fog #:fog #:minimap-color #:minimap-position #:minimap-dots #:+minimap-size+
                #:+minimap-colors+ #:gold-found-p #:+gold-curl+ #:mirrored-curl
                #:order-search #:area-start #:target-texts
                #:actions #:build-actions #:submenu #:submenu-actions #:work-choice #:work-options #:button-rows #:active-action-p #:product-text #:attack-target #:send-to-tile #:forget-dead
                #:+chase-distance+ #:post #:returning-p
                #:strike-offset #:+attack-looks+ #:result-text #:shot-position
                #:+task-symbols+ #:+symbol-style+ #:+symbol-sheets+ #:+symbol-width+
                #:+symbol-pictures+ #:+symbol-frames+ #:symbol-row #:symbol-frame #:+activities+ #:kind-name #:height-text
                #:actor-text #:building-text #:entry-text #:health-text
                #:building-activity
                #:target-coords #:alertness #:living-actors-number #:too-many-actors-p #:training-waits-p
                #:actors-number-color #:trained-way #:+sails+ #:+building-motions+ #:+barrel+ #:+goods+
                #:mirrored-part #:attacker #:select-actors
                #:missing-for-building #:shown-missing #:missing-texts #:building-on-hold #:units-text
                #:+attack-hints+ #:attack-texts #:power-text #:reach-text #:button-height
                #:+fight-motions+ #:fight-motion #:+battle-cries+ #:battle-cry
                #:+impacts+ #:impact #:impact-parts #:impact-word #:+effect-colors+ #:word-size
                #:fights-visibly-p #:shown-fight-motion #:shot-passed #:shot-word
                ;; saving
                #:save-game #:load-game #:game-data #:restore-game #:write-data
                #:+save-version+ #:+unsaved-slots+ #:+map-letters+ #:find-actor
                #:view-state #:restore-view #:make-game-view
                ;; the menu for the game
                #:+game-menu+ #:game-menu-open-p #:dialog
                #:leaving-p #:choose-in-game-menu #:toggle-pause #:browse-games #:hamburger-area #:game-menu-area
                #:map-game-menu #:minimap-area
                #:+components+ #:+tools+ #:+confession+ #:about-rows #:about-area #:about-back-area
                #:+about-width+ #:+about-columns+
                ;; the delivered game
                #:+root+ #:root-path #:assets-file #:library-files #:log-error
                #:+log-size+ #:renew-chance #:run-program
                #:no-window #:software-drawing-file #:open-software-drawing
                #:program-directory #:+version+))
