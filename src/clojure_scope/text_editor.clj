(ns clojure-scope.text-editor
  "A single line text editor built on fungl.component.text-area. The text is
  shown as plain text until editing starts. While editing, the text area is
  focused so that the keyboard events are routed to it. Enter commits the text
  with on-change and escape cancels the editing."
  (:require
   [clojure.test :refer [deftest is testing]]
   [flow-gl.gui.keyboard :as keyboard]
   [flow-gl.gui.scene-graph :as scene-graph]
   [flow-gl.gui.visuals :as visuals]
   [fungl.callable :as callable]
   [fungl.component.text-area :as text-area]
   [fungl.dependable-atom :as dependable-atom]
   [fungl.layouts :as layouts]))

(def ^:private text-color [1.0 1.0 1.0])

(defn- plain-text
  [string font]
  (visuals/static-text string
                       text-color
                       font
                       Double/POSITIVE_INFINITY
                       Double/POSITIVE_INFINITY))

(defn- keyboard-handler-node
  "Returns the node inside the editor node that receives the keyboard events.
  The editor node itself has the keyboard event handler that commits and
  cancels the editing, so the first node with a keyboard event handler from
  the children is the text area."
  [editor-node]
  (or (some (fn [child]
              (scene-graph/find-first :keyboard-event-handler child))
            (:children editor-node))
      editor-node))

(deftest test-keyboard-handler-node
  (testing "returns the text area instead of the editor node"
    (let [text-area-node {:type :text-area
                          :keyboard-event-handler :text-area-handler}
          editor-node {:local-id [:editor]
                       :keyboard-event-handler :editor-handler
                       :children [{:type :wrap
                                   :children [text-area-node]}]}]
      (is (= text-area-node
             (keyboard-handler-node editor-node)))))
  (testing "returns the editor node when it has no children with a handler"
    (is (= {:keyboard-event-handler :editor-handler}
           (keyboard-handler-node {:keyboard-event-handler :editor-handler})))))

(defn- move-caret-to-the-end!
  "Moves the caret of the focused text area to the end of the text so that the
  typing continues the text instead of prepending to it."
  []
  (keyboard/call-focused-event-handler! {:type :key-pressed
                                         :key :e
                                         :control? true
                                         :source :keyboard}))

(defn focus!
  "Focuses the text editor with the given local id in the next scene graph so
  that the keyboard events are routed to it."
  [local-id]
  (keyboard/handle-next-scene-graph!
   (fn [next-scene-graph]
     (when-let [editor-node (scene-graph/find-first #(= local-id (:local-id %))
                                                    next-scene-graph)]
       (keyboard/set-focused-node! (keyboard-handler-node editor-node))
       (move-caret-to-the-end!)))))

(defn- initialize-state
  [text]
  {:text text
   :given-text text})

(defn- synchronize-given-text!
  "Takes the given text into use when it changes from outside and the editor is
  not editing it."
  [state-atom given-text editing?]
  (when (and (not editing?)
             (not= given-text (:given-text @state-atom)))
    (swap! state-atom assoc
           :text given-text
           :given-text given-text)))

(defn- commit!
  [state-atom on-change]
  (let [text (:text @state-atom)]
    (swap! state-atom assoc :given-text text)
    (on-change text)))

(defn- cancel!
  [state-atom on-cancel]
  (swap! state-atom assoc :text (:given-text @state-atom))
  (when on-cancel
    (on-cancel)))

(defn- editing-keyboard-event-handler
  "Handles the keys that end the editing. The handler is on the ancestor of the
  focused text area, so it sees the event during the descent before the text
  area."
  [state-atom on-change on-cancel _node event]
  (cond
    (and (= :key-pressed (:type event))
         (= :descent (:phase event))
         (= :enter (:key event)))
    (do
      (commit! state-atom on-change)
      :stop-propagation)

    (and (= :key-pressed (:type event))
         (= :descent (:phase event))
         (= :escape (:key event)))
    (do
      (cancel! state-atom on-cancel)
      :stop-propagation)

    :else
    event))

(deftest test-editing-keyboard-event-handler
  (let [state-atom (dependable-atom/atom {:text "new" :given-text "old"})
        committed (atom nil)
        cancelled (atom 0)
        on-change #(reset! committed %)
        on-cancel #(swap! cancelled inc)
        handler (fn [event]
                  (editing-keyboard-event-handler state-atom
                                                  on-change
                                                  on-cancel
                                                  nil
                                                  event))]
    (testing "ignores other keys"
      (is (= {:type :key-pressed :phase :descent :key :tab}
             (handler {:type :key-pressed :phase :descent :key :tab}))))
    (testing "commits on enter during the descent"
      (is (= :stop-propagation
             (handler {:type :key-pressed :phase :descent :key :enter})))
      (is (= "new" @committed))
      (is (= "new" (:given-text @state-atom))))
    (testing "cancels on escape during the descent"
      (reset! committed nil)
      (is (= :stop-propagation
             (handler {:type :key-pressed :phase :descent :key :escape})))
      (is (nil? @committed))
      (is (= 1 @cancelled))
      (is (= "new" (:text @state-atom))))
    (testing "does not commit on the ascent after the text area handled the key"
      (is (= {:type :key-pressed :phase :ascent :key :enter}
             (handler {:type :key-pressed :phase :ascent :key :enter}))))))

(defn text-editor
  "A single line text editor. The text is rendered as plain text until editing
  starts, and as a fungl.component.text-area text area while editing. on-change
  is called with the edited text when the user presses enter and on-cancel when
  the user presses escape. The editing ends when the caller stops passing
  :editing? true."
  [text on-change & [{:keys [font local-id editing? on-cancel]}]]
  (let [state-atom (dependable-atom/atom (initialize-state text))]
    (fn [text on-change & [{:keys [font local-id editing? on-cancel]}]]
      (synchronize-given-text! state-atom text editing?)
      (if editing?
        (assoc (layouts/wrap
                [text-area/text-area-3
                 {:style {:color text-color
                          :font (or font text-area/default-font)}
                  :text (:text @state-atom)
                  :on-text-change (fn [new-text]
                                    (swap! state-atom assoc :text new-text))}])
               :local-id local-id
               :keyboard-event-handler [editing-keyboard-event-handler
                                        state-atom
                                        on-change
                                        on-cancel])
        (plain-text text font)))))

(deftest test-text-editor-shows-plain-text-when-not-editing
  (let [view-function (text-editor "label" (fn [_]))
        node (view-function "label"
                            (fn [_])
                            {:editing? false
                             :font (visuals/default-font)})]
    (is (= :flow-gl.gui.visuals/text-area (:type node)))
    (is (nil? (:keyboard-event-handler node)))
    (is (nil? (:local-id node)))))

(deftest test-text-editor-renders-a-text-area-when-editing
  (let [view-function (text-editor "label" (fn [_]))
        node (view-function "label"
                            (fn [_])
                            {:editing? true
                             :font (visuals/default-font)
                             :local-id [:editor]})]
    (is (= [:editor] (:local-id node)))
    (is (callable/callable? (:keyboard-event-handler node)))
    (is (= text-area/text-area-3
           (first (first (:children node)))))
    (is (= "label"
           (:text (second (first (:children node))))))))

(deftest test-text-editor-commits-and-cancels-the-edited-text
  (testing "commits the edited text on enter"
    (let [committed (atom nil)
          on-change #(reset! committed %)
          options {:editing? true
                   :font (visuals/default-font)
                   :local-id [:editor]}
          view-function (text-editor "old" on-change)
          node (view-function "old" on-change options)
          text-area-options (second (first (:children node)))]
      ((:on-text-change text-area-options) "edited")
      (is (= :stop-propagation
             (callable/call (:keyboard-event-handler node)
                            node
                            {:type :key-pressed
                             :phase :descent
                             :key :enter})))
      (is (= "edited" @committed))))
  (testing "restores the given text when the editing is cancelled"
    (let [cancelled (atom 0)
          on-change (fn [_])
          on-cancel #(swap! cancelled inc)
          options {:editing? true
                   :font (visuals/default-font)
                   :local-id [:editor]
                   :on-cancel on-cancel}
          view-function (text-editor "old" on-change)
          node (view-function "old" on-change options)
          text-area-options (second (first (:children node)))]
      ((:on-text-change text-area-options) "edited")
      (is (= :stop-propagation
             (callable/call (:keyboard-event-handler node)
                            node
                            {:type :key-pressed
                             :phase :descent
                             :key :escape})))
      (is (= 1 @cancelled))
      (is (= "old"
             (:text (second (first (:children (view-function "old"
                                                             on-change
                                                             options))))))))))
