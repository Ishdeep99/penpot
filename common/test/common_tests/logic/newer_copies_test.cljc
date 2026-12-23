;; This Source Code Form is subject to the terms of the Mozilla Public
;; License, v. 2.0. If a copy of the MPL was not distributed with this
;; file, You can obtain one at http://mozilla.org/MPL/2.0/.
;;
;; Copyright (c) KALEIDOS SUBSIDIARY SL

(ns common-tests.logic.newer-copies-test
  "Copies whose overrides were written by a newer version are left untouched."
  (:require
   [app.common.files.changes-builder :as pcb]
   [app.common.files.validate :as cfv]
   [app.common.logic.libraries :as cll]
   [app.common.test-helpers.components :as thc]
   [app.common.test-helpers.compositions :as tho]
   [app.common.test-helpers.files :as thf]
   [app.common.test-helpers.ids-map :as thi]
   [app.common.test-helpers.shapes :as ths]
   [app.common.types.component :as ctk]
   [app.common.types.container :as ctn]
   [app.common.uuid :as uuid]
   [clojure.test :as t]))

(t/use-fixtures :each thi/test-fixture)

(def ^:private color-1 "#111111")
(def ^:private color-2 "#222222")

(defn- edit-shape
  "Updates the shape data directly, without going through changes."
  [file label f]
  (update-in file [:data :pages-index (:id (thf/current-page file)) :objects (thi/id label)] f))

(defn- change-fill
  [file label color]
  (edit-shape file label #(assoc % :fills (ths/sample-fills-color :fill-color color))))

(defn- fill-color
  [file label]
  (get-in (ths/get-shape file label) [:fills 0 :fill-color]))

(defn- setup-swapped
  "A card with two stars inside and two copies of it. In `:copy` a newer version
  swapped the first star for a heart."
  []
  (let [file (-> (thf/sample-file :file1)
                 (tho/add-simple-component :star :star-main :star-rect)
                 (tho/add-simple-component :heart :heart-main :heart-rect)
                 (tho/add-frame :card-main)
                 (thc/instantiate-component :star :card-star :parent-label :card-main)
                 (thc/instantiate-component :star :card-star-2 :parent-label :card-main)
                 (tho/add-group :card-group :parent-label :card-main)
                 (thc/make-component :card :card-main)
                 (thc/instantiate-component :card :copy :children-labels [:copy-star :copy-star-2])
                 (thc/instantiate-component :card :plain-copy :children-labels [:plain-star])
                 (tho/swap-component-in-shape :copy-star :heart :new-shape-label :copy-heart))]
    (edit-shape file :copy-heart
                #(-> (ctk/remove-swap-slot %)
                     (assoc :shape-ref (thi/id :card-star))
                     (update :touched conj :swap-group)))))

(defn- setup-text
  "A label with a text and a copy whose text has the override `group`."
  [group]
  (-> (thf/sample-file :file1)
      (tho/add-frame-with-text :label-main :main-text "hello")
      (thc/make-component :label :label-main)
      (thc/instantiate-component :label :copy :children-labels [:copy-text])
      (edit-shape :copy-text #(assoc % :touched #{:content-group group}))
      (change-fill :label-main color-1)))

(defn- objects
  [file]
  (:objects (thf/current-page file)))

(defn- error-codes
  [file]
  (into #{} (map :code) (cfv/validate-file file {})))

(t/deftest a-sync-leaves-a-copy-with-a-newer-swap-as-it-is
  (let [file  (-> (setup-swapped)
                  (change-fill :card-main color-1))
        file' (tho/propagate-component-changes file :card)]
    (t/is (= (ths/get-shape file :copy) (ths/get-shape file' :copy)))
    (t/is (= (ths/get-shape file :copy-heart) (ths/get-shape file' :copy-heart)))))

(t/deftest a-sync-updates-the-other-copies-of-the-component
  (let [file' (-> (setup-swapped)
                  (change-fill :card-main color-1)
                  (tho/propagate-component-changes :card))]
    (t/is (= color-1 (fill-color file' :plain-copy)))))

(t/deftest a-sync-leaves-a-copy-with-a-newer-text-override-as-it-is
  (let [file  (setup-text :text-content-size)
        file' (tho/propagate-component-changes file :label)]
    (t/is (= (objects file) (objects file')))))

(t/deftest a-sync-updates-a-copy-with-a-text-override-of-this-version
  (let [file' (-> (setup-text :text-content-attribute)
                  (tho/propagate-component-changes :label))]
    (t/is (= color-1 (fill-color file' :copy)))))

(t/deftest a-sync-leaves-a-flipped-copy-as-it-is
  (let [file  (-> (setup-text :text-content-text)
                  (edit-shape :copy #(assoc % :touched #{:flip-group})))
        file' (tho/propagate-component-changes file :label)]
    (t/is (= (objects file) (objects file')))))

(t/deftest a-reset-leaves-a-copy-with-a-newer-swap-as-it-is
  (let [file  (setup-swapped)
        file' (tho/reset-overrides file (ths/get-shape file :copy))]
    (t/is (= (objects file) (objects file')))))

(t/deftest updating-the-main-from-a-copy-with-a-newer-swap-does-nothing
  (let [file    (-> (setup-swapped)
                    (edit-shape :copy #(assoc %
                                              :fills (ths/sample-fills-color :fill-color color-2)
                                              :touched #{:fill-group})))
        page    (ctn/make-container (thf/current-page file) :page)
        changes (-> (pcb/empty-changes nil (:id page))
                    (pcb/with-container page)
                    (pcb/with-objects (:objects page))
                    (cll/generate-sync-shape-inverse (:data file)
                                                     {(:id file) file}
                                                     page
                                                     (thi/id :copy)))]
    (t/is (empty? (:redo-changes changes)))))

(t/deftest a-newer-swap-is-valid
  (t/is (= #{} (error-codes (setup-swapped)))))

(t/deftest an-unmarked-component-mismatch-is-still-reported
  (let [file (-> (setup-swapped)
                 (edit-shape :copy-heart #(assoc % :touched #{})))]
    (t/is (contains? (error-codes file) :component-id-mismatch))))

(defn- move-stars-into-group
  "Moves the two stars of the card's main into a group of the same main."
  [file]
  (-> file
      (edit-shape :card-main #(assoc % :shapes [(thi/id :card-group)]))
      (edit-shape :card-group #(assoc % :shapes [(thi/id :card-star) (thi/id :card-star-2)]))
      (edit-shape :card-star #(assoc % :parent-id (thi/id :card-group)))
      (edit-shape :card-star-2 #(assoc % :parent-id (thi/id :card-group)))))

(defn- missing-slot-ids
  [file]
  (into #{}
        (comp (filter #(= :missing-slot (:code %)))
              (map :shape-id))
        (cfv/validate-file file {})))

(t/deftest a-skipped-copy-needs-no-slots-when-its-main-changes
  (let [ids (missing-slot-ids (move-stars-into-group (setup-swapped)))]
    (t/is (not (contains? ids (thi/id :copy-heart))))
    (t/is (not (contains? ids (thi/id :copy-star-2))))))

(t/deftest another-copy-still-needs-slots-when-its-main-changes
  (let [ids (missing-slot-ids (move-stars-into-group (setup-swapped)))]
    (t/is (contains? ids (thi/id :plain-star)))))

(t/deftest newer-copies-are-found-by-library
  (let [file (setup-swapped)]
    (t/is (true? (cll/has-newer-copies? (:data file) (:id file))))
    (t/is (false? (cll/has-newer-copies? (:data file) (uuid/next))))))

(t/deftest a-file-of-this-version-has-no-newer-copies
  (let [file (setup-text :text-content-attribute)]
    (t/is (false? (cll/has-newer-copies? (:data file) (:id file))))))
