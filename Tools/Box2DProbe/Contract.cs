using System;
using System.Numerics;

namespace Box2DProbe;

// Each executable supplies a Simulation class. Only the adapter knows the backend's handle types.
internal interface ISimulation : IDisposable
{
    int AddBall (Vector2 position, float radius);
    void Spring (int first, int second, float length);
    void SetVelocity (int index, Vector2 velocity);
    Vector2 Position (int index);
    void Step ();
}
