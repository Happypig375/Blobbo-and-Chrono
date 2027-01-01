// Nu Game Engine.
// Required Notice:
// Copyright (C) Bryan Edds.
// Nu Game Engine is licensed under the Nu Game Engine Noncommercial License.
// See https://github.com/bryanedds/Nu/blob/master/License.md.

namespace Nu.Tests
open System
open System.Collections.Generic
open NUnit.Framework
open Nu

module AssetTests =

    let [<Test>] ``A failed file time read returns the UTC minimum.`` () =

        // force a read failure rather than the missing-file timestamp
        let mutable logged = false
        let stamp = Asset.getLastWriteTime (fun _ -> logged <- true) "invalid\000path"

        // verify the fallback preserves both the instant and the offset
        Assert.IsTrue logged
        Assert.IsTrue (stamp.EqualsExact DateTimeOffset.MinValue)

    let [<Test>] ``User-defined assets are stored with the UTC minimum.`` () =

        // publish a generated asset without allocating graphics resources
        let tag = asset<Image> "Runtime" "Preview"
        let source = Asset.make tag "" [] (Set.singleton Constants.Associations.Render3d)
        let package = { Assets = Dictionary StringComparer.Ordinal; PackageState = () }
        let value = obj ()
        Package.addUserDefinedAsset source value package

        // verify the stored entry retains its timestamp, source and payload
        let (stamp, stored, payload) = package.Assets[tag.AssetName]
        Assert.IsTrue (stamp.EqualsExact DateTimeOffset.MinValue)
        Assert.AreSame (source, stored)
        Assert.AreSame (value, payload)